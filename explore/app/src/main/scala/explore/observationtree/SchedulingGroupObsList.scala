// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.Order.given
import cats.effect.IO
import cats.syntax.all.*
import cats.syntax.all.given
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.common.TimingWindowsQueries
import explore.components.ActionButtons
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.DismissedWarnings
import explore.model.Focused
import explore.model.GroupList
import explore.model.ObsIdSet
import explore.model.ObsIdSetEditInfo
import explore.model.Observation
import explore.model.ObservationList
import explore.model.SchedulingConstraints
import explore.model.SchedulingGroupList
import explore.model.enums.AppTab
import explore.model.syntax.all.*
import explore.render.*
import explore.render.given
import explore.services.OdbObservationApi
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TimingWindowInclusion
import lucuma.core.model.Program
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.syntax.display.*
import lucuma.react.common.*
import lucuma.react.fa.FontAwesomeIcon
import lucuma.react.floatingui.syntax.*
import lucuma.react.pragmaticdnd.*
import lucuma.react.primereact.Message
import lucuma.ui.primereact.*
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.given
import lucuma.ui.syntax.render.*
import lucuma.ui.undo.UndoButtons
import lucuma.ui.undo.UndoSetter
import lucuma.ui.undo.Undoer
import lucuma.ui.utils.Render
import monocle.Iso
import mouse.boolean.*
import org.typelevel.log4cats.Logger

import scala.collection.immutable.SortedSet

case class SchedulingGroupObsList(
  programId:             Program.Id,
  observations:          UndoSetter[ObservationList],
  undoer:                Undoer,
  schedulingGroups:      SchedulingGroupList,
  groups:                GroupList,
  focusedObsSet:         Option[ObsIdSet],
  setSummaryPanel:       Callback,
  expandedIds:           View[SortedSet[ObsIdSet]],
  copyCallback:          Callback,
  pasteCallback:         Callback,
  clipboardObsContents:  Option[ObsIdSet],
  allocatedScienceBands: SortedSet[ScienceBand],
  dismissedWarnings:     DismissedWarnings,
  readonly:              Boolean
) extends ReactFnProps[SchedulingGroupObsList](SchedulingGroupObsList.component)
    with ViewCommon:
  private val copyDisabled: Boolean                                    = focusedObsSet.isEmpty
  private val pasteDisabled: Boolean                                   = clipboardObsContents.isEmpty
  private val (deleteDisabled: Boolean, deleteTooltip: Option[String]) =
    focusedObsSet.fold((true, none))(obsIds =>
      if (observations.get.executedOf(obsIds).nonEmpty)
        (true, "- Cannot delete executed observations.".some)
      else (false, none)
    )

  private def observationsText(observations: ObsIdSet): String =
    observations.idSet.size match
      case 1    => s"observation ${observations.idSet.head}"
      case more => s"$more observations"

  private val selectedText: Option[String]  = focusedObsSet.map(observationsText)
  private val clipboardText: Option[String] = clipboardObsContents.map(observationsText)
  private val pasteIntoText: Option[String] =
    focusedObsSet.as("active scheduling group")
  private val pasteText: Option[String]     =
    Option
      .unless(pasteDisabled)((clipboardText, pasteIntoText).mapN((c, s) => s"$c into $s"))
      .flatten

object SchedulingGroupObsList:
  private type Props = SchedulingGroupObsList

  private given Render[TimingWindowInclusion] = Render.by: twt =>
    <.span(twt match
      case TimingWindowInclusion.Include => ExploreStyles.TimingWindowInclude
      case TimingWindowInclusion.Exclude => ExploreStyles.TimingWindowExclude)(
      <.span(Icons.CircleSolid).withTooltip(tooltip = twt.shortName)
    )

  private given Render[Option[TimingWindowEnd]] = Render.by {
    case None                                             =>
      <.span(Icons.ArrowRight).withTooltip(tooltip = "forever")
    case Some(TimingWindowEnd.At(endUtc))                 =>
      <.span(Icons.ArrowRightToLine).withTooltip(tooltip = s"through ${endUtc.formatUtc}")
    case Some(after @ TimingWindowEnd.After(ts, None))    =>
      <.span(Icons.ArrowRightToLine).withTooltip(tooltip = after.renderVdom)
    case Some(after @ TimingWindowEnd.After(ts, Some(_))) =>
      <.span(Icons.ArrowsRepeat).withTooltip(tooltip = after.renderVdom)
  }

  private given Render[TimingWindow] = Render.by { case tw @ TimingWindow(inclusion, start, end) =>
    React.Fragment(
      inclusion.renderVdom,
      " ",
      start.formatUtc,
      " ",
      end.renderVdom
    )
  }

  private def toggleExpanded(obsIds: ObsIdSet, expandedIds: View[SortedSet[ObsIdSet]]): Callback =
    expandedIds.mod { expanded =>
      expanded.exists(_ === obsIds).fold(expanded - obsIds, expanded + obsIds)
    }

  private def onDrop(props: Props, obsId: Observation.Id, destIds: ObsIdSet)(using
    OdbObservationApi[IO],
    Logger[IO],
    ToastCtx[IO]
  ): Callback =
    val observations: UndoSetter[ObservationList] = props.observations
    val expandedIds: View[SortedSet[ObsIdSet]]    = props.expandedIds
    val draggedIds: ObsIdSet                      = props.draggedObsIds(obsId)

    (for
      newSc <- props.schedulingGroups.get(destIds).filterNot(_ => destIds.intersects(draggedIds))
      grp   <- props.schedulingGroups.findContainingObsIds(draggedIds)
    yield
      val obsEditInfo = ObsIdSetEditInfo.fromObservationList(draggedIds, observations.get)

      if (obsEditInfo.completed.nonEmpty)
        ToastCtx[IO]
          .showToast(
            "Cannot modify scheduling windows for completed observations.",
            Message.Severity.Error,
            true
          )
          .runAsync
      else
        val traversal = Iso
          .id[ObservationList]
          .filterIndex(draggedIds.contains)
          .andThen(Observation.schedulingConstraints)

        val twUndoCtx =
          observations.zoom(traversal.getAll.andThen(_.head), traversal.modify)

        expandedIds.mod(ids =>
          val base = ids - draggedIds - destIds + (destIds ++ draggedIds)
          (grp.obsIds -- draggedIds).fold(base)(base + _)
        ) >>
          TimingWindowsQueries
            .viewWithRemoteMod[IO](
              draggedIds,
              twUndoCtx.undoableView(Iso.id.asLens)
            )
            .set(newSc)
    ).orEmpty

  private val component = ScalaFnComponent[Props]: props =>
    for
      ctx         <- useContext(AppContext.ctx)
      // The drop handler is registered once on mount, the ref gives it the current props.
      propsRef    <- useShadowRef(props)
      preview     <- useDragPreview[Observation.Id, ObsIdSet]:
                       DragPreview.Offset.PreserveOffsetOnSource
      dndScope    <- useDragAndDropScope[Observation.Id, ObsIdSet](
                       onGenerateDragPreview = preview.onGenerateDragPreview,
                       onDrop = payload =>
                         import ctx.given
                         payload.location.current.dropTargets.headOption.foldMap: target =>
                           propsRef.get.flatMap:
                             onDrop(_, payload.source.data.value, target.data.value)
                       ,
                       dragOverUpdates = DragOverUpdates.OnDropTargetChange
                     )
      _           <- useEffectWithDeps(props.schedulingGroups): schedulingGroups =>
                       val expandedIds: View[SortedSet[ObsIdSet]] = props.expandedIds

                       val selectedGroupObsIds: Option[ObsIdSet] =
                         props.focusedObsSet
                           .flatMap(idSet => schedulingGroups.find { case (key, _) => idSet.subsetOf(key) })
                           .map(_._1)

                       // Unfocus the group with observations that doesn't exist
                       val unfocus: Callback =
                         if (props.focusedObsSet.nonEmpty && selectedGroupObsIds.isEmpty)
                           ctx.replacePage((AppTab.Scheduling, props.programId, Focused.None).some)
                         else Callback.empty

                       val expandSelected: Callback =
                         selectedGroupObsIds.foldMap(obsIds => expandedIds.mod(_ + obsIds))

                       val cleanupExpandedIds: Callback =
                         expandedIds.mod:
                           _.map: obsIdSet =>
                             schedulingGroups.keys.find(_.intersect(obsIdSet).nonEmpty)
                           .collect { case Some(obsIdSet) => obsIdSet }

                       unfocus >> expandSelected >> cleanupExpandedIds
      // The observation and its scheduling group, as they were when Duplicate was pressed, waiting
      // for a Sequence Copy choice
      duplicating <- useStateView(none[(Observation, ObsIdSet)])
    yield
      import ctx.given

      val schedulingGroups: List[(ObsIdSet, SchedulingConstraints)] =
        props.schedulingGroups.toList.sortBy(_._2.timingWindows)

      val dragPreview: VdomNode =
        preview.render: obsId =>
          val obsIds: ObsIdSet              = props.draggedObsIds(obsId)
          val obsEditInfo: ObsIdSetEditInfo =
            ObsIdSetEditInfo.fromObservationList(obsIds, props.observations.get)
          val content: Option[TagMod]       =
            if (obsEditInfo.completed.nonEmpty)
              (Message(
                text = "Contains completed observations",
                severity = Message.Severity.Error,
                icon = Icons.ErrorIcon
              ): TagMod).some
            else if (obsIds.size === 1)
              props.observations.get
                .get(obsIds.head)
                .map: obs =>
                  props.renderObsBadge(
                    obs,
                    ObsBadge.Layout.ConstraintsTab,
                    hasBlindOffset = obs.hasBlindOffset
                  )
            else
              <.div(obsIds.toList.toTagMod(using id => <.div(id.show))).some

          <.div(ExploreStyles.ObsDragPreview)(content.getOrElse(<.span("ERROR")))

      def isObsSelected(obsId: Observation.Id): Boolean =
        props.focusedObsSet.exists(_.contains(obsId))

      def setObsSet(obsIdSet: Option[ObsIdSet]): Callback =
        ctx.pushPage((AppTab.Scheduling, props.programId, Focused(obsIdSet)).some)

      def setObs(obsId: Observation.Id): Callback =
        setObsSet(ObsIdSet.one(obsId).some)

      // The clone shares the scheduling constraints, so it joins the group of the original
      // observation.
      def duplicate(obs: Observation, groupObsIds: ObsIdSet)(
        sequenceCopy: CloneSequenceMode
      ): Callback =
        duplicateObs(
          obs,
          sequenceCopy,
          props.observations,
          props.groups,
          focusClone =
            newObsId => props.expandedIds.mod(_ + groupObsIds.add(newObsId)) >> setObs(newObsId),
          onRemoved = props.expandedIds.mod(_ + groupObsIds) >> setObs(obs.id),
          ctx
        ).runAsync

      val sequenceCopyDialog: VdomNode =
        SequenceCopyDialog(
          duplicating.get.map(_._1),
          onChoose = choice =>
            duplicating.set(none) >>
              duplicating.get.foldMap((obs, groupObsIds) => duplicate(obs, groupObsIds)(choice)),
          onCancel = duplicating.set(none)
        )

      val deleteObs: ObsIdSet => Callback = obsIds =>
        props.schedulingGroups.keys
          .find(k => obsIds.subsetOf(k))
          .foldMap: groupObsIds =>
            props.undoableDeleteObs(
              obsIds,
              props.observations, {
                // After deletion expanded group
                val newObsIds = groupObsIds -- obsIds
                val expansion =
                  newObsIds.fold(Callback.empty)(a => props.expandedIds.mod(_ + a))
                expansion *> setObsSet(newObsIds)
              }
            )

      def handleCtrlClick(obsId: Observation.Id, groupIds: ObsIdSet) =
        props.focusedObsSet.fold(setObs(obsId)) { selectedIds =>
          if (selectedIds.forall(groupIds.contains)) {
            if (selectedIds.contains(obsId)) {
              setObsSet(selectedIds.removeOne(obsId))
            } else setObsSet(selectedIds.add(obsId).some)
          } else Callback.empty // Not in the same group
        }

      def renderGroup(obsIds: ObsIdSet, s: SchedulingConstraints): VdomNode = {
        val timingWindows = s.timingWindows
        val cgObs         = obsIds.toList.map(id => props.observations.get.get(id)).flatten
        // if this group or something in it is selected
        val groupSelected = props.focusedObsSet.exists(_.subsetOf(obsIds))

        val icon: FontAwesomeIcon = props.expandedIds.get
          .exists((ids: ObsIdSet) => ids === obsIds)
          .fold(Icons.ChevronDown, Icons.ChevronRight)(
            ^.cursor.pointer,
            ^.onClick ==> { (e: ReactEvent) =>
              e.stopPropagationCB >>
                toggleExpanded(obsIds, props.expandedIds).asEventDefault(e).void
            }
          )

        val csHeader = <.span(ExploreStyles.ObsTreeGroupHeader)(
          icon,
          <.ul(ExploreStyles.ObsGroupTitleWithList)(
            (schedulingModeBadge(s.schedulingMode)
              .map(badge => <.li(badge): VdomNode)
              .toList ++
              timingWindows.map(tw => <.li(tw.renderVdom))) match
              case Nil   => <.li(ExploreStyles.ObsGroupTitleEmpty, "No scheduling windows")
              case items => items.toTagMod
          ),
          <.span(ExploreStyles.ObsCount, s"${obsIds.size} Obs")
        )

        def badgeItem(obs: Observation): TagMod =
          props.renderObsBadgeItem(
            ObsBadge.Layout.ConstraintsTab,
            selectable = true,
            highlightSelected = true,
            forceHighlight = isObsSelected(obs.id),
            linkToObsTab = false,
            onSelect = setObs,
            onDelete = deleteObs(ObsIdSet.one(obs.id)),
            onClone = Option.unless(props.readonly)(
              requestDuplicate(obs, duplicating, (obs, obsIds))(duplicate(obs, obsIds))
            ),
            onCtrlClick = id => handleCtrlClick(id, obsIds),
            hasBlindOffset = obs.hasBlindOffset,
            ctx = ctx
          )(obs)

        // Drop handlers are registered once on mount, so the key covers everything they capture.
        val key: String = s"${ObsIdSet.fromString.reverseGet(obsIds)}-${props.readonly}"

        <.div(props.getListStyle(dndScope.isDraggingOver(obsIds)))(
          <.div(
            ExploreStyles.ObsTreeGroup |+| Option
              .when(groupSelected)(ExploreStyles.SelectedObsTreeGroup)
              .orElse:
                Option.when(!dndScope.isDragging)(ExploreStyles.UnselectedObsTreeGroup)
              .orEmpty
          )(^.cursor.pointer, ^.onClick --> setObsSet(obsIds.some))(
            csHeader,
            TagMod.when(props.expandedIds.get.contains(obsIds))(
              cgObs.toTagMod(using badgeItem)
            )
          )
        ).dropTarget[Observation.Id, ObsIdSet](
          getData = _ => Data(obsIds),
          canDrop = _ => !props.readonly
        ).withKey(key)
      }

      dndScope.context(
        <.div(ExploreStyles.ObsTreeWrapper)(
          <.div(ExploreStyles.TreeToolbar)(
            UndoButtons(props.undoer, size = PlSize.Mini),
            ActionButtons(
              ActionButtons.ButtonProps(
                props.copyCallback,
                disabled = props.copyDisabled,
                tooltipExtra = props.selectedText
              ),
              ActionButtons.ButtonProps(
                props.pasteCallback,
                disabled = props.pasteDisabled,
                tooltipExtra = props.pasteText
              ),
              ActionButtons.ButtonProps(
                props.focusedObsSet.foldMap(deleteObs),
                disabled = props.deleteDisabled,
                tooltipExtra = props.deleteTooltip.orElse(props.selectedText)
              )
            )
          )
            .unless(props.readonly),
          <.div(ExploreStyles.ObsTree)(
            <.div(ExploreStyles.ObsScrollTree)(
              schedulingGroups.map((obsIds, c) => renderGroup(obsIds, c)).toTagMod
            )
          ),
          sequenceCopyDialog,
          dragPreview
        )
      )
