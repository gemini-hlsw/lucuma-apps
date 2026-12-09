// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.effect.IO
import cats.syntax.all.*
import crystal.*
import crystal.react.*
import crystal.react.hooks.*
import crystal.react.reuse.*
import explore.*
import explore.actions.ObservationPasteIntoConstraintSetAction
import explore.components.FocusedStatus
import explore.components.SimpleTile
import explore.components.Tile
import explore.components.TileContents
import explore.components.TileController
import explore.components.ui.ExploreStyles
import explore.constraints.ConstraintsPanel
import explore.constraints.ConstraintsSummaryTile
import explore.model.*
import explore.model.enums.AppTab
import explore.model.enums.GridLayoutSection
import explore.model.enums.SelectedPanel
import explore.model.reusability.given
import explore.observationtree.ConstraintGroupObsList
import explore.shortcuts.*
import explore.shortcuts.given
import japgolly.scalajs.react.*
import japgolly.scalajs.react.extra.router.SetRouteVia
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.ConstraintSet
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.react.common.ReactFnProps
import lucuma.react.hotkeys.*
import lucuma.react.hotkeys.hooks.*
import lucuma.react.resizeDetector.*
import lucuma.react.resizeDetector.hooks.*
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.{*, given}
import lucuma.ui.undo.*
import monocle.Iso

import scala.collection.immutable.SortedSet
import scala.scalajs.LinkingInfo

case class ConstraintsTabContents(
  userId:           Option[User.Id],
  programId:        Program.Id,
  programSummaries: UndoContext[ProgramSummaries],
  userPreferences:  UserPreferences,
  focusedObsSet:    Option[ObsIdSet],
  expandedIds:      View[SortedSet[ObsIdSet]],
  readonly:         Boolean
) extends ReactFnProps(ConstraintsTabContents.component):
  private val observations: ObservationList =
    programSummaries.zoom(ProgramSummaries.observations).get

object ConstraintsTabContents extends TwoPanels:
  private type Props = ConstraintsTabContents

  private val component =
    ScalaFnComponent[Props]: props =>
      for {
        ctx                <- useGivenContext(AppContext)
        // shadowClipboardObs (a copy as state only if it has observations)
        shadowClipboardObs <- useState(none[ObsIdSet])
        // initialize shadowClipboard
        _                  <- useEffectWithDeps(props.programId): programId =>
                                ExploreClipboard.get.flatMap:
                                  // ignore paste of an obs from a different pid
                                  case LocalClipboard.CopiedObservations(pid, idSet) if pid === programId =>
                                    shadowClipboardObs.setStateAsync(idSet.some)
                                  case _                                                                  =>
                                    shadowClipboardObs.setStateAsync(none)
        obsEditInfo        <- useMemo((props.focusedObsSet, props.observations)): (focused, obsList) =>
                                focused.map(ObsIdSetEditInfo.fromObservationList(_, obsList))
        // COPY Action Callback
        copyCallback       <-
          useCallbackWithDeps((props.focusedObsSet, props.programId)): (focusedObsSet, programId) =>
            focusedObsSet
              .map: obsIdSet =>
                (ExploreClipboard.set(LocalClipboard.CopiedObservations(programId, obsIdSet)) >>
                  shadowClipboardObs.setStateAsync(obsIdSet.some))
                  .withToast(s"Copied observation(s) ${obsIdSet.idSet.toList.mkString(", ")}")
              .orUnit
              .runAsync
        // PASTE Action Callback
        pasteCallback      <-
          useCallbackWithDeps((props.observations, props.focusedObsSet, props.readonly)):
            (observations, selObsSet, readonly) =>
              ExploreClipboard.get
                .flatMap:
                  case LocalClipboard.CopiedObservations(pid, copiedObsIdSet)
                      if pid === props.programId =>
                    val selectedConstraints: Option[ConstraintSet] =
                      selObsSet
                        .flatMap: focusedObsIdSet =>
                          observations // All focused obs have the same constraints, so we can use head
                            .get(focusedObsIdSet.idSet.head)
                            .map(_.constraints)

                    val obsAndConstraints: List[(Observation.Id, ConstraintSet)] =
                      selectedConstraints
                        .map: cs =>
                          copiedObsIdSet.idSet.toList.map: obsId =>
                            (obsId, cs)
                        .orEmpty

                    IO.whenA(obsAndConstraints.nonEmpty):
                      ObservationPasteIntoConstraintSetAction(
                        obsAndConstraints,
                        props.expandedIds.async.mod
                      )(props.programSummaries).void
                        .withToastDuring(
                          s"Pasting obs ${copiedObsIdSet.idSet.toList.mkString(", ")} into active constraint set",
                          s"Pasted obs ${copiedObsIdSet.idSet.toList.mkString(", ")} into active constraint set".some
                        )
                  case _ => IO.unit
                .runAsync
                .unless_(readonly)
        _                  <- useGlobalHotkeysWithDeps((copyCallback, pasteCallback)):
                                (copyCallback, pasteCallback) =>
                                  def callbacks: ShortcutCallbacks =
                                    case CopyAlt1 | CopyAlt2   => copyCallback
                                    case PasteAlt1 | PasteAlt2 => pasteCallback
                                    case GoToSummary           =>
                                      ctx.router.setPageVia(
                                        (AppTab.Constraints, props.programId, Focused.None).some,
                                        SetRouteVia.HistoryPush
                                      )

                                  UseHotkeysProps((GoToSummary :: (CopyKeys ::: PasteKeys)).toHotKeys, callbacks)
        state              <- useStateView[SelectedPanel](SelectedPanel.Uninitialized)
        _                  <- useEffectWithDeps((props.focusedObsSet, state.reuseByValue)):
                                (focusedObsSet, selected) =>
                                  (focusedObsSet, selected.get) match
                                    case (Some(_), _)                 => selected.set(SelectedPanel.Editor)
                                    case (None, SelectedPanel.Editor) => selected.set(SelectedPanel.Summary)
                                    case _                            => Callback.empty
        resize             <- useResizeDetector // Measure its size
      } yield
        def findConstraintGroup(
          obsIds: ObsIdSet,
          cgl:    ConstraintGroupList
        ): Option[ConstraintGroup] =
          cgl.find(_._1.intersect(obsIds).nonEmpty).map(ConstraintGroup.fromTuple)

        val backButton: VdomNode =
          makeBackButton(props.programId, AppTab.Constraints, state)

        val observations: UndoSetter[ObservationList] =
          props.programSummaries.zoom(ProgramSummaries.observations)

        val rightSide = (_: UseResizeDetectorReturn) => {
          val tile =
            obsEditInfo.value
              .flatMap: editInfo =>
                findConstraintGroup(editInfo.editing, props.programSummaries.get.constraintGroups)
                  .map(cg => (editInfo, cg))
              .fold[Tile[?]](
                ConstraintsSummaryTile(
                  props.userId,
                  props.programId,
                  props.programSummaries.get.constraintGroups,
                  props.expandedIds,
                  backButton
                )
              ) { case (obsEditInfo, constraintGroup) =>
                // will only edit the non-executed ones, but we need something to pass to the
                // constraints panel. However, if all are executed, it will be readonly
                val idsToEdit    = obsEditInfo.unExecuted.getOrElse(obsEditInfo.editing)
                val obsTraversal = Iso
                  .id[ObservationList]
                  .filterIndex((id: Observation.Id) => idsToEdit.contains(id))

                val csTraversal = obsTraversal.andThen(Observation.constraints)

                val constraintSet: UndoSetter[ConstraintSet] =
                  observations.zoom(csTraversal.getAll.andThen(_.head), csTraversal.modify)

                val constraintsTitle: String = idsToEdit.single match
                  case Some(id) => s"Observation $id"
                  case None     => s"Editing Constraints for ${idsToEdit.size} Observations"

                val constraintsMessage: Option[String] =
                  if (props.readonly)
                    none
                  else if (obsEditInfo.allAreExecuted)
                    if (obsEditInfo.editing.length > 1)
                      "All of the current observations are executed. Constraints are readonly.".some
                    else
                      "The current observation has been executed. Constraints are readonly.".some
                  else if (obsEditInfo.executed.isDefined)
                    "Some of the current observations are executed. Only unexecuted observations will be modified.".some
                  else none

                SimpleTile(
                  ObsTabTileIds.ConstraintsId.id,
                  constraintsTitle,
                  backButton.some,
                  autoHeight = true
                )(_ =>
                  TileContents:
                    React.Fragment(
                      constraintsMessage.map(msg => <.div(msg, ExploreStyles.SharedEditWarning)),
                      ConstraintsPanel(
                        idsToEdit,
                        none,
                        none,
                        none,
                        constraintSet,
                        props.readonly || obsEditInfo.allAreExecuted
                      )
                    )
                )
              }

          TileController(
            props.userId,
            resize.width.getOrElse(0),
            ExploreGridLayouts.sectionLayout(GridLayoutSection.ConstraintsLayout),
            props.userPreferences.constraintsTabLayout,
            List(tile),
            GridLayoutSection.ConstraintsLayout,
            None
          ): VdomNode
        }

        val constraintsTree: VdomNode =
          ConstraintGroupObsList(
            props.programId,
            observations,
            props.programSummaries,
            props.programSummaries.get.constraintGroups,
            props.programSummaries.get.groups,
            props.focusedObsSet,
            state.set(SelectedPanel.Summary),
            props.expandedIds,
            copyCallback,
            pasteCallback,
            shadowClipboardObs.value,
            props.programSummaries.get.allocatedScienceBands,
            props.programSummaries.get.dismissedWarnings,
            props.readonly
          )

        React.Fragment(
          if (LinkingInfo.developmentMode)
            FocusedStatus(AppTab.Constraints, props.programId, Focused(props.focusedObsSet))
          else EmptyVdom,
          makeOneOrTwoPanels(
            state,
            constraintsTree,
            rightSide,
            RightSideCardinality.Multi,
            resize
          )
        )
