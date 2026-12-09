// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import clue.data.Input
import clue.data.syntax.*
import crystal.react.*
import crystal.react.hooks.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.archiveDuplication.ArchiveDuplicationTile
import explore.attachments.AttachmentsTile
import explore.common.Aligner
import explore.common.UserPreferencesQueries.GlobalUserPreferences
import explore.components.AutoHeightTable
import explore.components.SimpleTile
import explore.components.Tile
import explore.components.TileContents
import explore.components.TileController
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.AttachmentList
import explore.model.DismissedWarnings
import explore.model.ExploreGridLayouts
import explore.model.GlobalPreferences
import explore.model.Group
import explore.model.GroupList
import explore.model.ObsAttachmentAssignmentMap
import explore.model.Observation
import explore.model.ObservationList
import explore.model.OverviewTabTileIds
import explore.model.ProgramDetails
import explore.model.TargetAttachmentAssignmentMap
import explore.model.TargetList
import explore.model.enums.GridLayoutSection
import explore.model.enums.GroupWarning
import explore.model.enums.Visible
import explore.model.layout.LayoutsMap
import explore.syntax.ui.*
import explore.validations.GroupWarningsTile
import explore.validations.ObservationValidationsTableBody
import explore.validations.ObservationValidationsTableTileState
import explore.validations.ObservationValidationsTableTitle
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.ProgramType
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.react.resizeDetector.hooks.*
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.odb.input.*
import lucuma.ui.optics.OptionNonEmptyStringIso
import lucuma.ui.primereact.FormInputTextAreaView
import lucuma.ui.primereact.given
import lucuma.ui.sso.UserVault
import lucuma.ui.syntax.all.given
import lucuma.ui.undo.*
import lucuma.ui.undo.UndoButtons

import scala.collection.immutable.SortedSet

case class OverviewTabContents(
  programId:                   Program.Id,
  userVault:                   Option[UserVault],
  undoer:                      Undoer,
  attachments:                 View[AttachmentList],
  obsAttachmentAssignments:    ObsAttachmentAssignmentMap,
  targetAttachmentAssignments: TargetAttachmentAssignmentMap,
  observations:                View[ObservationList],
  targets:                     TargetList,
  targetObservations:          Map[Target.Id, SortedSet[Observation.Id]],
  groups:                      GroupList,
  groupWarnings:               Map[Group.Id, NonEmptySet[GroupWarning]],
  detailsUndoSetter:           UndoSetter[ProgramDetails],
  globalPreferences:           View[GlobalPreferences],
  layout:                      LayoutsMap,
  proposalIsAccepted:          Boolean,
  readonly:                    Boolean
) extends ReactFnProps(OverviewTabContents):
  val userId: Option[User.Id] = userVault.map(_.user.id)

object OverviewTabContents
    extends ReactFnComponent[OverviewTabContents](props =>
      for {
        ctx    <- useGivenContext(AppContext)
        resize <- useResizeDetector
      } yield
        val defaultLayouts = ExploreGridLayouts.sectionLayout(GridLayoutSection.OverviewLayout)

        val archiveDuplicationFilters: View[Visible] =
          props.globalPreferences
            .zoom(GlobalPreferences.archiveDuplicationTableFilters)
            .withOnMod: v =>
              props.userId.foldMap: uid =>
                GlobalUserPreferences
                  .storeTableFilterPreferences[IO](uid, archiveDuplicationTableFilters = v.some)
                  .runAsync

        val dismissedWarningsView: View[DismissedWarnings] =
          props.detailsUndoSetter.model
            .zoom(ProgramDetails.dismissedWarnings)
            .withOnMod(dw =>
              ctx.odbApi.updateProgramDismissedWarnings(props.programId, dw).runAsync
            )

        val warningsAndErrorsTile = SimpleTile(
          OverviewTabTileIds.WarningsAndErrorsId.id,
          "Warnings And Errors",
          autoHeight = true,
          autoHeightMinRows = 4
        )(tileSize =>
          for tileState <- useStateView(ObservationValidationsTableTileState.Empty)
          yield TileContents(
            ObservationValidationsTableTitle(tileState, tileSize),
            ObservationValidationsTableBody(
              props.userId,
              props.programId,
              props.observations,
              dismissedWarningsView,
              props.userVault.isStaffOrAdmin,
              tileState
            ),
            contentHeightPx = AutoHeightTable.heightPx(tileState.get.visibleRowCount).some
          )
        )

        val groupWarningsTile =
          GroupWarningsTile(props.userId, props.programId, props.groups, props.groupWarnings)

        val isScienceProgram =
          props.detailsUndoSetter.get.programType === ProgramType.Science

        val showObsAttachments =
          props.proposalIsAccepted || !isScienceProgram

        val attachmentsTile: Option[Tile[?]] =
          props.userVault.map(userVault =>
            AttachmentsTile(
              props.programId,
              userVault,
              props.obsAttachmentAssignments,
              props.targetAttachmentAssignments,
              props.attachments,
              props.observations.get,
              props.targetObservations,
              showObsAttachments,
              props.readonly
            )
          )

        // only edit program description here for non-science programs. For science programs it
        // is edited as the abstract on the proposals tab.
        val descriptionTile: Option[Tile[?]] =
          Option.unless(isScienceProgram):
            val descriptionAligner: Aligner[Option[NonEmptyString], Input[NonEmptyString]] =
              Aligner(
                props.detailsUndoSetter,
                UpdateProgramsInput(
                  WHERE = props.programId.toWhereProgram.assign,
                  SET = ProgramPropertiesInput()
                ),
                ctx.odbApi.updateProgram(_)
              ).zoom(ProgramDetails.description,
                     UpdateProgramsInput.SET.andThen(ProgramPropertiesInput.description).modify
              )
            val descriptionView                                                            =
              descriptionAligner.view(_.orUnassign)

            SimpleTile(
              OverviewTabTileIds.DescriptionId.id,
              "Description",
              bodyClass = ExploreStyles.ProgramDescription
            )(_ =>
              TileContents(
                title = <.div(ExploreStyles.TitleUndoButtons)(
                  UndoButtons(props.undoer, disabled = props.readonly)
                ),
                body = FormInputTextAreaView(
                  id = "program-description".refined,
                  descriptionView.as(OptionNonEmptyStringIso)
                )
              )
            )

        // A duplication check is a proposal concern, so it is offered on science programs only.
        val archiveDuplicationTile: Option[Tile[?]] =
          Option.when(isScienceProgram):
            ArchiveDuplicationTile(
              props.userId,
              props.programId,
              props.observations.get,
              props.targets,
              props.detailsUndoSetter.get.proposalStatus,
              archiveDuplicationFilters,
              props.readonly
            )

        <.div(ExploreStyles.MultiPanelTile)(
          TileController(
            props.userId,
            resize.width.getOrElse(0),
            defaultLayouts,
            props.layout,
            List(
              warningsAndErrorsTile.some,
              groupWarningsTile.some,
              attachmentsTile,
              descriptionTile,
              archiveDuplicationTile
            ).flattenOption,
            GridLayoutSection.OverviewLayout
          )
        ).withRef(resize.ref)
    )
