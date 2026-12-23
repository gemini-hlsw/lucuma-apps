// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.ObsGroupHelper
import explore.components.ActionButtons
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.AppRouter
import explore.model.AttachmentList
import explore.model.DismissedWarnings
import explore.model.Focused
import explore.model.Group
import explore.model.GroupList
import explore.model.ObsIdSet
import explore.model.Observation
import explore.model.ObservationList
import explore.model.ObservationsAndGroups
import explore.model.enums.AppTab
import explore.model.enums.GroupWarning
import explore.model.enums.Visible
import explore.model.syntax.all.*
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.hooks.Hooks.UseRef
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TooActivation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupViolationView
import lucuma.core.syntax.display.*
import lucuma.core.util.CalculatedValue
import lucuma.react.common.Css
import lucuma.react.common.ReactFnProps
import lucuma.react.pragmaticdnd.*
import lucuma.react.pragmaticdnd.facade.Availability
import lucuma.react.pragmaticdnd.facade.BaseEventPayload
import lucuma.react.primereact.Button
import lucuma.react.primereact.ConfirmDialog
import lucuma.react.primereact.DialogPosition
import lucuma.react.primereact.Message
import lucuma.react.primereact.PrimeStyles
import lucuma.react.primereact.Tree
import lucuma.react.primereact.Tree.Node
import lucuma.schemas.model.ObservingMode
import lucuma.ui.components.ThemeIcons
import lucuma.ui.dnd.*
import lucuma.ui.primereact.*
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.{*, given}
import lucuma.ui.undo.UndoButtons
import lucuma.ui.undo.UndoSetter
import lucuma.ui.undo.Undoer
import lucuma.ui.utils.*
import monocle.Iso
import org.scalajs.dom

import scala.collection.immutable.SortedSet

case class ObsTree(
  programId:             Program.Id,
  observationsAndGroups: UndoSetter[ObservationsAndGroups],
  groupsChildren:        Map[Option[Group.Id], List[Either[Observation, Group]]],
  parentGroups:          Either[Observation.Id, Group.Id] => List[Group.Id],
  groupWarnings:         Map[Group.Id, NonEmptySet[GroupWarning]],
  undoer:                Undoer,
  focusedObsId:          Option[Observation.Id], // obs explicitly selected for editing
  focusedTargetId:       Option[Target.Id],
  focusedGroupId:        Option[Group.Id],
  selectedObsIds:        List[Observation.Id],   // obs list selected in table
  setSummaryPanel:       Callback,
  expandedGroups:        View[Set[Group.Id]],
  showObsTree:           View[Visible],
  copyCallback:          Callback,
  pasteCallback:         Callback,
  clipboardObsContents:  Option[ObsIdSet],
  clipboardObsProgram:   Option[Program.Id],
  allocatedScienceBands: SortedSet[ScienceBand],
  dismissedWarnings:     DismissedWarnings,
  attachments:           AttachmentList,
  addingObservation:     View[AddingObservation],
  readonly:              Boolean,
  isStaffOrAdmin:        Boolean,
  showGroupProgress:     Boolean
) extends ReactFnProps(ObsTree.component)
    with ObsGroupHelper:
  private val selectedObsIdSet: Option[ObsIdSet] =
    focusedObsId.map(ObsIdSet.one(_)).orElse(ObsIdSet.fromList(selectedObsIds))

  protected val observations: UndoSetter[ObservationList] =
    observationsAndGroups.zoom(ObservationsAndGroups.observations)
  protected val groups: UndoSetter[GroupList]             =
    observationsAndGroups.zoom(ObservationsAndGroups.groups)

  // XXX Workaround for what seems to be a Scala 3.8.? bug where `ObsGroupHelper` members cannot be otherwise
  // accessed from within the component definition below.
  override def resolveGroupId(groupId: Option[Group.Id]): Option[Group.Id] =
    super.resolveGroupId(groupId)
  override val resolvedActiveGroupId: Option[Group.Id]                     = super.resolvedActiveGroupId
  override val pasteAfterObsId: Option[Observation.Id]                     = super.pasteAfterObsId

  private val focusedObsOrGroup: Option[Either[Observation.Id, Group.Id]] =
    focusedObsId.map(_.asLeft).orElse(focusedGroupId.map(_.asRight))

  private def groupInfo(
    elem: Either[Observation.Id, Group.Id]
  ): Option[(Option[Group.Id], NonNegShort)] =
    elem.fold(
      observations.get.get(_).map(obs => (obs.groupId, obs.groupIndex)),
      groups.get.get(_).map(group => (group.parentId, group.parentIndex))
    )

  private val focusedGroupInfo: Option[(Option[Group.Id], NonNegShort)] =
    focusedObsOrGroup.flatMap(groupInfo)

  private def groupIsEmpty(groupId: Group.Id): Boolean =
    groupsChildren.get(groupId.some).forall(_.isEmpty)

  private val isCalibObsSelected: Boolean                               =
    selectedObsIdSet
      .map(_.idSet.exists(observations.get.get(_).exists(_.isOdbCalibration)))
      .getOrElse(false)
  private val copyDisabled: Boolean                                     = selectedObsIdSet.isEmpty || isCalibObsSelected
  private val pasteDisabled: Boolean                                    = clipboardObsContents.isEmpty
  private val (deleteDisabled: Boolean, deletedTooltip: Option[String]) =
    selectedObsIdSet
      .map(obsIds =>
        if (observations.get.executedOf(obsIds).nonEmpty)
          (true, "- Cannot delete executed observations.".some)
        else if (isCalibObsSelected)
          (true, "- Cannot delete calibration observations.".some)
        else (false, none)
      )
      .orElse(
        focusedGroupId.map(groupId =>
          if (groupIsEmpty(groupId)) (false, none)
          else (true, "- Cannot delete non-empty groups.".some)
        )
      )
      .getOrElse((true, none))

  private def observationsText(observations: ObsIdSet): String =
    observations.idSet.size match
      case 1    => s"observation ${observations.idSet.head}"
      case more => s"$more observations"
  private def groupText(groupId: Group.Id): String             = s"group $groupId"

  private val copyText: Option[String]                               = selectedObsIdSet.map(observationsText)
  private def selectedText(obsIds: Iterable[Observation.Id]): String =
    obsIds.size match
      case 1    => s"observation ${obsIds.head}"
      case more => s"$more observations"
  private val pasteText: Option[String]                              =
    clipboardObsContents
      .map(_.idSet.toSortedSet)
      .map(selectedText)
      .map(_ + clipboardObsProgram.map(pid => s" from $pid").orEmpty)
      .map: text =>
        // Only a Copy from another program can go right after the focused observation.
        clipboardObsProgram
          .flatMap(_ => pasteAfterObsId)
          .map(obsId => s"$text after observation $obsId")
          .orElse(resolvedActiveGroupId.map(gid => s"$text into ${groupText(gid)}"))
          .getOrElse(text)
  private val deleteText: Option[String]                             =
    selectedObsIdSet.map(observationsText).orElse(focusedGroupId.map(groupText))

  // For a little way we have an orphan observation calibration when the group is dissolved
  private def isOrphanObservationCalibration(g: Group): Boolean =
    g.isObsCalibration &&
      !groupsChildren.get(g.id.some).orEmpty.exists(_.left.exists(_.isObsCalibrationParent))

  private def isVisibleInTree(value: Either[Observation, Group]): Boolean =
    value.fold(_ => true, g => !isOrphanObservationCalibration(g))

  // The parent observation of an observation calibration group (science or specphot standard),
  // plus its calibrations (eg: tellurics, daytime arcs), rendered within the parent's badge.
  private def mainAndAssociatedObs(groupId: Group.Id): (Option[Observation], List[Observation]) =
    val groupObservations: List[Observation] =
      groupsChildren
        .get(groupId.some)
        .orEmpty
        .collect:
          case Left(obs) => obs
    val mainObs: Option[Observation]         = groupObservations.find(_.isObsCalibrationParent)
    (mainObs, groupObservations.filterNot(o => mainObs.exists(_.id === o.id)))

  /**
   * The id of the DOM element rendering an observation or group, if it has one. Observation
   * calibrations, and the observation calibration group itself, don't get their own tree node: they
   * are rendered within the badge of the group's science observation.
   */
  private def treeElementId(target: Either[Observation.Id, Group.Id]): Option[String] =
    def obsCalibrationGroupElementId(groupId: Group.Id): Option[String] =
      mainAndAssociatedObs(groupId)._1.map(mainObs => s"obs-list-${mainObs.id}")

    target match
      case Left(obsId)    =>
        observations.get
          .get(obsId)
          .flatMap: obs =>
            obs.groupId
              .filter(groupId => groups.get.get(groupId).exists(_.isObsCalibration))
              .fold(s"obs-list-$obsId".some)(obsCalibrationGroupElementId)
      case Right(groupId) =>
        groups.get
          .get(groupId)
          .flatMap: group =>
            if group.isObsCalibration then obsCalibrationGroupElementId(groupId)
            else s"obs-group-$groupId".some

  private def createNode(
    value:        Either[Observation, Group],
    dragging:     Option[Either[Observation, Group]],
    dragOverPath: List[Group.Id]
  ): Node[Either[Observation, Group]] =
    Tree.Node(
      Tree.Id(value.fold(_.id.toString, _.id.toString)),
      value,
      children = value.toOption
        // Observation calibration group children are not shown as tree nodes but within the badge.
        .filterNot(_.isObsCalibration)
        .map: group =>
          groupsChildren
            .get(group.id.some)
            .map(_.filter(isVisibleInTree).map(createNode(_, dragging, dragOverPath)))
            .orEmpty
        .orEmpty
    )

  // Root elements are already sorted by index
  private val rootElements: List[Either[Observation, Group]] = groupsChildren.get(none).orEmpty

  private def treeNodes(
    dragging:     Option[Either[Observation, Group]],
    dragOverPath: List[Group.Id]
  ): List[Node[Either[Observation, Group]]] =
    rootElements
      .filter(_.fold(_ => true, g => !g.system || g.isObsCalibration))
      .filter(isVisibleInTree)
      .map(createNode(_, dragging, dragOverPath))

  private val systemTreeNodes: List[Node[Either[Observation, Group]]] =
    rootElements
      .filter(_.fold(_ => false, g => g.system && !g.isObsCalibration))
      .map(createNode(_, dragging = none, dragOverPath = List.empty))

object ObsTree:
  private type Props = ObsTree

  /**
   * Iso to go between Group.Id and Tree.Id
   */
  private val groupTreeIdLens: Iso[Set[Group.Id], Set[Tree.Id]] =
    Iso[Set[Group.Id], Set[Tree.Id]](_.map(gId => Tree.Id(gId.toString)))(
      _.flatMap(v => Group.Id.parse(v.value))
    )

  /**
   * Scrolls the element into view, if it is currently rendered. It is not rendered while its
   * ancestor groups are collapsed. Returns whether it was found.
   */
  private def scrollIntoViewIfRendered(elementId: String): CallbackTo[Boolean] =
    CallbackTo(Option(dom.document.getElementById(elementId)))
      .flatMap(_.fold(CallbackTo(false))(_.scrollIfNeeded.map(_ => true)))

  extension (node: Either[Observation, Group])
    def id: Either[Observation.Id, Group.Id] = node.bimap(_.id, _.id)

  private val ObsPerNightSubgroupMessage: String =
    "Groups can't be added to a group with Number / Night limits."

  // The ODB rejects any subgroup, other than an observation calibration group, in a group with
  // observations-per-night limits.
  private def isBlockedMove(
    groups:      GroupList,
    dragged:     Either[Observation, Group],
    destination: Option[Group.Id]
  ): Boolean =
    dragged.exists(!_.isObsCalibration) &&
      destination.flatMap(groups.get).exists(_.hasObsPerNightLimits)

  // A blocked operation is still offered, so that the drop indicator shows a warning.
  private def availability(blocked: Boolean): Availability =
    if blocked then Availability.Blocked else Availability.Available

  private val component =
    ScalaFnComponent[Props]: props =>
      // refocus if current focus ceases to exist
      inline def refocus(
        prevGroupInfo: UseRef[Option[(Option[Group.Id], NonNegShort)]]
      )(using AppRouter): HookResult[Unit] =
        useEffectWithDeps((props.focusedObsOrGroup, props.observations.get, props.groups.get)):
          (focusedObsOrGroup, obsList, groupList) =>
            focusedObsOrGroup.fold(prevGroupInfo.set(none)): elemId =>
              (prevGroupInfo.value, elemId.fold(obsList.contains(_), groupList.contains(_))) match
                case (_, true)           =>
                  prevGroupInfo.set(props.focusedGroupInfo)
                case (Some(prev), false) => // Previously focused element no longer exists
                  val prevGroup: Option[Group.Id]                    = prev._1
                  val prevIndex: NonNegShort                         = prev._2
                  val newElement: Option[Either[Observation, Group]] =
                    props.groupsChildren
                      .get(prevGroup)
                      .flatMap:
                        _.get(math.max(0, prevIndex.value - 1))
                      .orElse:
                        prevGroup.flatMap(groupList.get(_).map(_.asRight))

                  prevGroupInfo.set:
                    newElement.flatMap(e => props.groupInfo(e.id))
                  >>
                    newElement
                      .fold(focusObs(props.programId, none)):
                        _.fold(
                          obs => focusObs(props.programId, obs.id.some),
                          group => focusGroup(props.programId, group.id.some)
                        )
                case _                   => Callback.empty

      for
        ctx               <- useGivenContext(AppContext)
        // We use shadowRefs to avoid capture in the drag-and-drop handlers
        obsAndGroupsRef   <- useShadowRef(props.observationsAndGroups)
        groupsChildrenRef <- useShadowRef(props.groupsChildren)
        expandedGroupsRef <- useShadowRef(props.expandedGroups.get)
        dndScope          <- useDragAndDropScope[Either[Observation, Group], Either[Observation, Group]]()
        autoScrollRef     <- useAutoScrollRef(getAllowedAxis = _ => Axes.Vertical)
        // Saved index into the observation tree
        prevGroupInfo     <- useRef(props.focusedGroupInfo)
        // refocus if current focus ceases to exist
        _                 <- refocus(prevGroupInfo)
        adding            <- useStateView(AddingObservation(false))
        // The observation, as it was when Duplicate was pressed, waiting for a Sequence Copy choice
        duplicating       <- useStateView(none[Observation])
        // The group, as it was when Duplicate was pressed, waiting for a Sequence Copy choice
        duplicatingGroup  <- useStateView(none[GroupSequenceCopy])
        // Request scrolling to the newly created/selected observation or group
        pendingScroll     <- useStateView(none[Either[Observation.Id, Group.Id]])
        _                 <- useEffectWithDeps(props.focusedObsOrGroup)(pendingScroll.set)
        // Open the group (and all super-groups) of the focused observation or group
        _                 <- useEffectWithDeps(props.resolvedActiveGroupId):
                               _.map: activeGroupId =>
                                 props.expandedGroups.mod:
                                   _ ++ props.parentGroups(activeGroupId.asRight) + activeGroupId
                               .orEmpty
        // Scroll to the focused observation or group. Its element may not be rendered yet, if its
        // ancestor groups are still collapsed (see the effect above), in which case the request
        // stays pending and is retried when the expanded groups change.
        _                 <- useEffectWithDeps(
                               (pendingScroll.get.flatMap(props.treeElementId), props.expandedGroups.get)
                             ): (elementId, _) =>
                               elementId.foldMap: id =>
                                 scrollIntoViewIfRendered(id).flatMap: scrolled =>
                                   pendingScroll.set(none).when_(scrolled)
      yield
        def duplicate(obs: Observation, sequenceCopy: CloneSequenceMode): Callback =
          cloneObs(
            props.programId,
            List(obs.id),
            props.resolveGroupId(obs.groupId), // Clone to the same group
            props.observations,
            sequenceCopy
          ).switching(adding.async, AddingObservation(_))
            .withToastDuring(s"Duplicating obs ${obs.id}")
            .runAsync

        def duplicateGroupCB(group: Group, sequenceCopy: CloneSequenceMode): Callback =
          duplicateGroup(
            props.programId,
            group,
            sequenceCopy,
            props.observationsAndGroups,
            adding
          ).runAsync

        // Ignored while another insert or duplicate is running.
        def requestGroupDuplicate(group: Group): Callback =
          props.observationsAndGroups.get.sequenceCopyChoices(group.id) match
            case _ if adding.get.value => Callback.empty
            case Nil                   => duplicateGroupCB(group, CloneSequenceMode.None)
            case choices               => duplicatingGroup.set(GroupSequenceCopy(group, choices).some)

        def onDragDrop(
          payload: BaseEventPayload[Either[Observation, Group], Either[Observation, Group]]
        ): Callback =
          val dropTargetData: Option[Data[Either[Observation, Group]]] =
            payload.location.current.dropTargets.headOption.map(_.data)
          val instructionOpt: Option[Instruction]                      = dropTargetData.flatMap(_.extractInstruction)

          (dropTargetData.map(_.value), instructionOpt).tupled.foldMap: (dropTarget, instruction) =>
            val draggedNode: Either[Observation, Group]         = payload.source.data.value
            val draggedNodeId: Either[Observation.Id, Group.Id] = draggedNode.id
            val isDragIntoGroupHeader: Boolean                  =
              dropTarget.isRight && instruction.operation == Operation.Combine
            val dropGroupId: Option[Group.Id]                   = dropTarget.fold(
              obs => obs.groupId,
              group => if isDragIntoGroupHeader then group.id.some else group.parentId
            )

            if instruction.blocked then
              ToastCtx[IO].showToast(ObsPerNightSubgroupMessage, Message.Severity.Warning).runAsync
            else
              groupsChildrenRef.get.flatMap: groupsChildren =>
                val children: List[Either[Observation, Group]] =
                  groupsChildren
                    .get(dropGroupId)
                    .orEmpty
                    .filter:
                      case Left(_)      => true
                      case Right(group) => !group.system || group.isObsCalibration

                // Group indices may not be continuous. So, we compute position and then the index based on the actual children of the group.
                val newParentGroupPosIndex: Int =
                  if isDragIntoGroupHeader then 0
                  else
                    computeIndexInList[Either[Observation, Group]](
                      _.id === dropTarget.id,
                      instruction.operation
                    )(children).getOrElse(0)

                val newParentGroupIndex: NonNegShort =
                  if newParentGroupPosIndex < children.length then
                    children(newParentGroupPosIndex).fold(_.groupIndex, _.parentIndex)
                  else
                    children.lastOption
                      .map(_.fold(_.groupIndex, _.parentIndex))
                      .map(i => NonNegShort.unsafeFrom((i.value + 1).toShort))
                      .getOrElse(NonNegShort.unsafeFrom(0))

                obsAndGroupsRef.get.flatMap: obsAndGroups =>
                  draggedNodeId
                    .fold(
                      obsId =>
                        ObsActions
                          .obsGroupInfo(obsId)
                          .set(obsAndGroups)((dropGroupId, newParentGroupIndex).some),
                      groupId =>
                        ObsActions
                          .groupParentInfo(groupId)
                          .set(obsAndGroups)((dropGroupId, newParentGroupIndex).some)
                    ) >> // Open the group we moved to
                    dropGroupId.map(groupId => props.expandedGroups.mod(_ + groupId)).orEmpty
        end onDragDrop

        val expandedGroups: View[Set[Tree.Id]] = props.expandedGroups.as(groupTreeIdLens)

        val deleteObsList: List[Observation.Id] => Callback =
          selectedObsIds =>
            ConfirmDialog.confirmDialog(
              message = <.div(s"This action will delete ${props.selectedText(selectedObsIds)}."),
              header = "Observations delete",
              acceptLabel = "Yes, delete",
              position = DialogPosition.Top,
              accept = ObsActions
                .obsExistence(selectedObsIds, postMessage = ToastCtx[IO].showToast(_))
                .mod(props.observations)(_ => selectedObsIds.map(_ => none)),
              acceptClass = PrimeStyles.ButtonSmall,
              rejectClass = PrimeStyles.ButtonSmall,
              icon = Icons.SkullCrossBones(^.color.red)
            )

        val deleteGroup: Group.Id => Callback = groupId =>
          ObsActions
            .groupExistence(
              groupId,
              gid => focusGroup(props.programId, gid.some)
            )
            .set(props.groups)(none)
            .showToastCB(s"Deleted group ${groupId.shortName}")

        // This can be invoked for a single observation or for an observation calibration group.
        def renderObsCard(
          item:         Either[Observation, Group],
          inSystemTree: Boolean
        ): VdomNode =
          val (mainObs: Option[Observation], associatedObss: List[Observation]) =
            item.fold(obs => (obs.some, List.empty), group => props.mainAndAssociatedObs(group.id))

          // If we cannot determine the mainObs, render as a regular group.
          // .toOption.get is safe since it will only happen if we are in a group
          mainObs.fold(renderGroup(item.toOption.get, inSystemTree)) { obs =>
            // A badge stays selected while one of the calibrations it contains is focused
            val selected: Boolean =
              props.focusedObsId.exists(id => id === obs.id || associatedObss.exists(_.id === id))

            val badge =
              <.a(
                ^.id   := s"obs-list-${obs.id}",
                ^.href := ctx.router.pageUrl(
                  (AppTab.Observations,
                   props.programId,
                   Focused.singleObs(obs.id, props.focusedTargetId)
                  ).some
                ),
                ExploreStyles.ObsItem |+| ExploreStyles.SelectedObsItem.when_(selected),
                ^.onClick ==> linkOverride(focusObs(props.programId, obs.id.some))
              )(
                ObsBadge(
                  obs,
                  ObsBadge.Layout.ObservationsTab,
                  selected = selected,
                  setStateCB = (
                    (obsId: Observation.Id) =>
                      ObsActions
                        .obsEditState(obsId)
                        .set(props.observations)
                        .compose((_: ObservationWorkflowState).some)
                  ).some,
                  setSubtitleCB = ObsActions
                    .obsEditSubtitle(obs.id)
                    .set(props.observations)
                    .compose((_: Option[NonEmptyString]).some)
                    .some,
                  deleteCB = deleteObsList(List(obs.id)),
                  cloneCB = requestDuplicate(obs, duplicating, obs)(duplicate(obs, _)).some,
                  setScienceBandCB = (
                    (b: ScienceBand) =>
                      ObsActions.obsScienceBand(obs.id).set(props.observations)(b.some)
                  ).some,
                  setTooActivationCB = (
                    (a: TooActivation) =>
                      ObsActions.obsTooActivation(obs.id).set(props.observations)(a.some)
                  ).some,
                  setTelluricTypeCB = obs.observingMode.toOption.flatten
                    .filter(ObservingMode.telluricType.getOption(_).isDefined)
                    .map: mode =>
                      tt =>
                        ObsActions
                          .obsTelluricType(obs.id, mode.obsModeType)
                          .set(props.observations)(tt.some),
                  allocatedScienceBands = props.allocatedScienceBands,
                  dismissedWarnings = props.dismissedWarnings,
                  associatedObss = associatedObss,
                  programId = props.programId,
                  hasBlindOffset = obs.hasBlindOffset,
                  focusedObs = props.focusedObsId,
                  readonly = props.readonly,
                  maskName = obs.maskAttachmentId.flatMap(props.attachments.get).flatMap(_.maskName)
                )
              )

            React.Fragment(
              DraggableDropTarget[Either[Observation, Group], Either[Observation, Group]](
                badge,
                getInitialData = _ => Data(item),
                getData = args =>
                  obsAndGroupsRef.get.map: obsAndGroups =>
                    val reorder: Availability = availability:
                      isBlockedMove(
                        obsAndGroups.get.groups,
                        args.source.data.value,
                        item.fold(_.groupId, _.parentId)
                      )
                    Data(item).attachInstruction(
                      args,
                      Operations(reorderBefore = reorder, reorderAfter = reorder)
                    )
                ,
                canDrag = _ => !inSystemTree,
                canDrop = _ => !inSystemTree,
                onDropTargetDrop = onDragDrop(_)
              ),
              dndScope
                .dragOverWhere: (dragged, target) =>
                  target.id === item.id && target.id =!= dragged.id
                .flatMap(_.extractInstruction)
                .map: instruction =>
                  ListItemDropIndicator(instruction, gap = CssSize("4px"))
            )
          }
        end renderObsCard

        def renderGroup(group: Group, inSystemTree: Boolean): VdomNode =
          // Before progress is expected, a group shows how many elements it has instead.
          val progress: Option[CalculatedValue[GroupProgress]] =
            if group.system || !props.showGroupProgress then none
            else group.progress.flatMap(_.sequence)

          val elements: Option[Int] =
            Option.unless(group.system || props.showGroupProgress)(
              props.groupsChildren.get(group.id.some).orEmpty.count(props.isVisibleInTree)
            )

          val firstViolation: Option[String] =
            progress
              .map(_.value)
              .flatMap(_.blockingViolations.headOption)
              .map: v =>
                val observations = props.observations.get
                val groups       = props.groups.get
                GroupViolationView
                  .of(v, group.constraints, observations.get(_).flatMap(_.qa.state))
                  .message(GroupElementLink.label(_, observations, groups))

          val badge =
            <.span(^.width := "100%")(
              GroupBadge(
                group,
                props.groupWarnings.get(group.id),
                selected = props.focusedGroupId.contains_(group.id),
                onClickCB = linkOverride:
                  focusGroup(props.programId, group.id.some)
                ,
                href = ctx.router.pageUrl:
                  (AppTab.Observations, props.programId, Focused.group(group.id)).some
                ,
                deleteCB = deleteGroup(group.id),
                cloneCB = requestGroupDuplicate(group).some,
                isEmpty = props.groupIsEmpty(group.id),
                readonly = props.readonly || group.system,
                progress = progress,
                firstViolation = firstViolation,
                elements = elements
              )
            )

          React.Fragment(
            DraggableDropTarget[Either[Observation, Group], Either[Observation, Group]](
              badge,
              getInitialData = _ => Data(group.asRight),
              getData = args =>
                // Avoid capture of exandedGroups (getData is invoked repeatedly when dragging)
                for
                  expandedGroups <- expandedGroupsRef.get
                  obsAndGroups   <- obsAndGroupsRef.get
                yield
                  def availabilityInto(destination: Option[Group.Id]): Availability =
                    availability:
                      isBlockedMove(obsAndGroups.get.groups, args.source.data.value, destination)
                  // Reordering moves into this group's parent, combining moves into this group.
                  val reorder: Availability                                         = availabilityInto(group.parentId)
                  val combine: Availability                                         = availabilityInto(group.id.some)
                  Data(group.asRight).attachInstruction(
                    args,
                    if !expandedGroups.contains(group.id) then Operations(reorder, reorder, combine)
                    else Operations(reorderBefore = reorder, combine = combine)
                  )
              ,
              // Observation calibration groups are rendered as observations, which can be dragged.
              canDrag = _ => !inSystemTree || group.isObsCalibration,
              canDrop = _ => !inSystemTree && !group.isObsCalibration,
              onDropTargetDrop = onDragDrop(_)
            ),
            dndScope
              .dragOverWhere: (dragged, target) =>
                target.id === group.id.asRight && target.id =!= dragged.id
              .flatMap(_.extractInstruction)
              .map: instruction =>
                ListItemDropIndicator(instruction, gap = CssSize("4px"))
          )
        end renderGroup

        def renderItem(nodeValue: Either[Observation, Group], inSystemTree: Boolean): VdomNode =
          nodeValue match
            case Right(group) if group.isObsCalibration =>
              renderObsCard(group.asRight, inSystemTree)
            case Right(group)                           => renderGroup(group, inSystemTree)
            case Left(obs)                              => renderObsCard(obs.asLeft, inSystemTree)

        val expandFocusedGroup: Callback = props.expandedGroups.mod(_ ++ props.focusedGroupId)

        val sequenceCopyDialog: VdomNode =
          SequenceCopyDialog(
            duplicating.get,
            onChoose =
              choice => duplicating.set(none) >> duplicating.get.foldMap(duplicate(_, choice)),
            onCancel = duplicating.set(none)
          )

        val groupSequenceCopyDialog: VdomNode =
          SequenceCopyDialog(
            none,
            onChoose = choice =>
              duplicatingGroup.set(none) >>
                duplicatingGroup.get.foldMap: gc =>
                  // The group may have moved while the dialog was open.
                  val current: Group =
                    props.observationsAndGroups.get.groups.getOrElse(gc.group.id, gc.group)
                  duplicateGroupCB(current, choice)
            ,
            onCancel = duplicatingGroup.set(none),
            groupCopy = duplicatingGroup.get
          )

        val isSystemGroupFocused: Boolean =
          props.resolvedActiveGroupId
            .flatMap(props.groups.get.get(_))
            .exists(g => g.system && !g.isObsCalibration)

        val activeGroupHasObsPerNightLimits: Boolean =
          props.resolvedActiveGroupId
            .flatMap(props.groups.get.get(_))
            .exists(_.hasObsPerNightLimits)

        val tree: VdomNode =
          if (props.showObsTree.get === Visible.Shown) {
            React.Fragment(
              <.div(ExploreStyles.TreeToolbar)(
                React
                  .Fragment(
                    <.span(
                      Button(
                        severity = Button.Severity.Success,
                        icon = Icons.New,
                        label = "Obs",
                        disabled = adding.get.value || isSystemGroupFocused,
                        loading = adding.get.value,
                        tooltip = "Add a new Observation",
                        tooltipOptions = DefaultTooltipOptions,
                        onClick = insertObs(
                          props.programId,
                          props.resolvedActiveGroupId, // Set the active group as the new obs parent if it is selected
                          props.observations,
                          adding
                        ).runAsync *> expandFocusedGroup
                      ).withMods(testId := "explore-obs-tree-add-obs").mini.compact,
                      Button(
                        severity = Button.Severity.Success,
                        icon = Icons.New,
                        label = "Grp",
                        disabled =
                          adding.get.value || isSystemGroupFocused || activeGroupHasObsPerNightLimits,
                        loading = adding.get.value,
                        tooltip =
                          if activeGroupHasObsPerNightLimits then ObsPerNightSubgroupMessage
                          else "Add a new Group",
                        tooltipOptions = DefaultTooltipOptions,
                        onClick = insertGroup(
                          props.programId,
                          props.resolvedActiveGroupId, // Set the active group as the new group parent if it is selected
                          props.groups,
                          adding
                        ).runAsync *> expandFocusedGroup
                      ).mini.compact,
                      Button(
                        severity = Button.Severity.Success,
                        icon = Icons.New,
                        disabled = adding.get.value || isSystemGroupFocused,
                        loading = adding.get.value,
                        tooltip = "Add a new Daytime Calibration",
                        tooltipOptions = DefaultTooltipOptions,
                        onClick = insertDaytimeCalibration(
                          props.programId,
                          props.resolvedActiveGroupId,
                          props.observations,
                          adding
                        ).runAsync *> expandFocusedGroup
                      ).withMods(
                        testId := "explore-obs-tree-add-daytime-cal",
                        <.span(^.cls := "p-button-label", ThemeIcons.SunBright)
                      ).mini
                        .compact
                        .when(props.isStaffOrAdmin)
                    ),
                    UndoButtons(props.undoer, size = PlSize.Mini, disabled = adding.get.value),
                    ActionButtons(
                      ActionButtons.ButtonProps(
                        props.copyCallback,
                        disabled = props.copyDisabled,
                        tooltipExtra = props.copyText
                      ),
                      ActionButtons.ButtonProps(
                        props.pasteCallback,
                        disabled = props.pasteDisabled,
                        tooltipExtra = props.pasteText
                      ),
                      ActionButtons.ButtonProps(
                        props.selectedObsIdSet
                          .map(obsIdSet => deleteObsList(obsIdSet.idSet.toList))
                          .orElse(props.focusedGroupId.map(deleteGroup))
                          .orEmpty,
                        disabled = props.deleteDisabled,
                        tooltipExtra = props.deletedTooltip.orElse(props.deleteText)
                      )
                    )
                  )
                  .unless(props.readonly),
                Button(
                  severity = Button.Severity.Secondary,
                  outlined = true,
                  disabled = false,
                  tooltip = "Hide Observation Tree",
                  tooltipOptions = DefaultTooltipOptions,
                  icon = Icons.ArrowLeftFromLine,
                  clazz = ExploreStyles.ObsTreeHideShow,
                  onClick = props.showObsTree.mod(_.flip)
                ).mini.compact
              ),
              <.div(
                Button(
                  severity = Button.Severity.Secondary,
                  icon = Icons.ListIcon,
                  label = "Observations Summary",
                  onClick = focusObs(props.programId, none) >> props.setSummaryPanel,
                  clazz = ExploreStyles.ButtonSummary
                )
              ),
              <.div(^.overflow := "auto", ^.untypedRef := autoScrollRef)(
                Tree(
                  props.treeNodes(
                    dndScope.draggingValue,
                    dndScope.dragOverInnermost
                      .map(_.value.id)
                      .foldMap: dragOverIds =>
                        props.parentGroups(dragOverIds) ++ dragOverIds.toOption
                  ),
                  (n, _) => renderItem(n, inSystemTree = false),
                  expandedKeys = expandedGroups.get --
                    dndScope.draggingValue.flatMap(_.toOption.map(g => Tree.Id(g.id.toString))),
                  onToggle = expandedGroups.set
                ),
                Tree(
                  props.systemTreeNodes,
                  (n, _) => renderItem(n, inSystemTree = true),
                  expandedKeys = expandedGroups.get,
                  onToggle = expandedGroups.set
                )
              )
            )
          } else EmptyVdom

        dndScope.context(
          <.div(ExploreStyles.ObsTreeWrapper)(tree, sequenceCopyDialog, groupSequenceCopyDialog)
        )
