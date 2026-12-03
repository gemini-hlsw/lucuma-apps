// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.common.ConstraintsQueries
import explore.components.ActionButtons
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.ConstraintGroupList
import explore.model.DismissedWarnings
import explore.model.Focused
import explore.model.GroupList
import explore.model.ObsIdSet
import explore.model.ObsIdSetEditInfo
import explore.model.Observation
import explore.model.ObservationList
import explore.model.display.given
import explore.model.enums.AppTab
import explore.model.syntax.all.*
import explore.services.OdbObservationApi
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.ScienceBand
import lucuma.core.model.ConstraintSet
import lucuma.core.model.Program
import lucuma.core.syntax.all.*
import lucuma.react.common.ReactFnProps
import lucuma.react.fa.FontAwesomeIcon
import lucuma.react.pragmaticdnd.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Message
import lucuma.schemas.odb.input.*
import lucuma.ui.primereact.*
import lucuma.ui.syntax.all.given
import lucuma.ui.undo.*
import lucuma.ui.undo.UndoButtons
import monocle.Iso
import mouse.boolean.*
import org.typelevel.log4cats.Logger

import scala.collection.immutable.SortedSet

case class ConstraintGroupObsList(
  programId:             Program.Id,
  observations:          UndoSetter[ObservationList],
  undoer:                Undoer,
  constraintGroups:      ConstraintGroupList,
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
) extends ReactFnProps[ConstraintGroupObsList](ConstraintGroupObsList.component)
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
  private def constraintSetText(cs: ConstraintSet): String     = s"constraints '${cs.shortName}'"

  private val selectedText: Option[String]  = focusedObsSet.map(observationsText)
  private val clipboardText: Option[String] = clipboardObsContents.map(observationsText)
  private val pasteIntoText: Option[String] =
    focusedObsSet.flatMap: obsIdSet =>
      observations.get
        .get(obsIdSet.head) // All focused obs have the same constraints, so we can use head
        .map(obs => constraintSetText(obs.constraints))
  private val pasteText: Option[String]     =
    Option
      .unless(pasteDisabled)((clipboardText, pasteIntoText).mapN((c, s) => s"$c into $s"))
      .flatten

object ConstraintGroupObsList:
  private type Props = ConstraintGroupObsList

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
      newCs <- props.constraintGroups.get(destIds).filterNot(_ => destIds.intersects(draggedIds))
      grp   <- props.constraintGroups.findContainingObsIds(draggedIds)
    yield
      val obsEditInfo = ObsIdSetEditInfo.fromObservationList(draggedIds, observations.get)

      if (obsEditInfo.executed.nonEmpty)
        ToastCtx[IO]
          .showToast(
            "Cannot modify constraints for executed observations.",
            Message.Severity.Error,
            true
          )
          .runAsync
      else
        val traversal = Iso
          .id[ObservationList]
          .filterIndex(draggedIds.contains)
          .andThen(Observation.constraints)

        val constraintSet =
          observations.zoom(traversal.getAll.andThen(_.head), traversal.modify)

        expandedIds.mod(ids =>
          val base = ids - draggedIds - destIds + (destIds ++ draggedIds)
          (grp.obsIds -- draggedIds).fold(base)(base + _)
        ) >>
          ConstraintsQueries
            .UndoView(draggedIds, constraintSet)(
              // There should be a better way to do this.
              identity,
              identity,
              cs => _ => cs.toInput
            )
            .set(newCs)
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
      // The observation and its constraint group, as they were when Duplicate was pressed,
      // waiting for a Sequence Copy choice
      duplicating <- useStateView(none[(Observation, ObsIdSet)])
      _           <- useEffectOnMount:
                       val expandedIds = props.expandedIds

                       val selectedGroupObsIds =
                         props.focusedObsSet
                           .flatMap(idSet =>
                             props.constraintGroups.find { case (key, _) => idSet.subsetOf(key) }
                           )
                           .map(_._1)

                       // Unfocus the group with observations doesn't exist
                       val unfocus =
                         if (props.focusedObsSet.nonEmpty && selectedGroupObsIds.isEmpty)
                           ctx.replacePage((AppTab.Constraints, props.programId, Focused.None).some)
                         else Callback.empty

                       val expandSelected = selectedGroupObsIds.foldMap(obsIds => expandedIds.mod(_ + obsIds))

                       val cleanupExpandedIds =
                         expandedIds.mod(_.filter(ids => props.constraintGroups.contains(ids)))

                       for
                         _ <- unfocus
                         _ <- expandSelected
                         _ <- cleanupExpandedIds
                       yield ()
    yield
      import ctx.given

      val constraintGroups: List[(ObsIdSet, ConstraintSet)] =
        props.constraintGroups.toList.sortBy(_._2.summaryString)

      val dragPreview: VdomNode =
        preview.render: obsId =>
          val obsIds: ObsIdSet              = props.draggedObsIds(obsId)
          val obsEditInfo: ObsIdSetEditInfo =
            ObsIdSetEditInfo.fromObservationList(obsIds, props.observations.get)
          val content: Option[TagMod]       =
            if (obsEditInfo.executed.nonEmpty)
              (Message(
                text = "Contains executed observations",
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
        ctx.pushPage((AppTab.Constraints, props.programId, Focused(obsIdSet)).some)

      def setObs(obsId: Observation.Id): Callback =
        setObsSet(ObsIdSet.one(obsId).some)

      // The clone shares the constraints, so it joins the group of the original observation.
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

      def handleCtrlClick(obsId: Observation.Id, groupIds: ObsIdSet) =
        props.focusedObsSet.fold(setObs(obsId)) { selectedIds =>
          if (selectedIds.forall(groupIds.contains)) {
            if (selectedIds.contains(obsId)) {
              setObsSet(selectedIds.removeOne(obsId))
            } else setObsSet(selectedIds.add(obsId).some)
          } else Callback.empty // Not in the same group
        }

      val deleteObs: ObsIdSet => Callback = obsIds =>
        props.constraintGroups.keys
          .find(k => obsIds.subsetOf(k))
          .foldMap: groupObsIds =>
            props.undoableDeleteObs(
              obsIds,
              props.observations, {
                // After deletion keep expanded group
                val newObsIds = groupObsIds -- obsIds
                val expansion =
                  newObsIds.fold(Callback.empty)(a => props.expandedIds.mod(_ + a))
                expansion *> setObsSet(newObsIds)
              }
            )

      def renderGroup(obsIds: ObsIdSet, constraintSet: ConstraintSet): VdomNode = {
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
          <.span(ExploreStyles.ObsGroupTitleWithWrap)(constraintSet.shortName),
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
              .orElse(
                Option.when(!dndScope.isDragging)(ExploreStyles.UnselectedObsTreeGroup)
              )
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
          <.div(
            Button(
              onClick = setObsSet(none) >> props.setSummaryPanel,
              clazz = ExploreStyles.ButtonSummary,
              severity = Button.Severity.Secondary
            )(
              Icons.ListIcon.withClass(ExploreStyles.PaddedRightIcon),
              "Constraints Summary"
            )
          ),
          <.div(ExploreStyles.ObsTree)(
            <.div(ExploreStyles.ObsScrollTree)(
              constraintGroups.map((obsIds, c) => renderGroup(obsIds, c)).toTagMod
            )
          ),
          sequenceCopyDialog,
          dragPreview
        )
      )
