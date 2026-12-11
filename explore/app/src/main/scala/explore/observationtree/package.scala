// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.effect.IO
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.react.*
import eu.timepit.refined.types.numeric.NonNegShort
import explore.ObsGroupHelper
import explore.model.AppRouter
import explore.model.Attachment
import explore.model.Focused
import explore.model.Group
import explore.model.GroupList
import explore.model.Observation
import explore.model.ObservationList
import explore.model.ObservationsAndGroups
import explore.model.enums.AppTab
import explore.services.OdbGroupApi
import explore.services.OdbObservationApi
import japgolly.scalajs.react.*
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.Instrument
import lucuma.core.model.Program
import lucuma.core.syntax.display.*
import lucuma.core.util.NewBoolean
import lucuma.schemas.ObservationDB.Types.*
import lucuma.ui.primereact.*
import lucuma.ui.syntax.effect.*
import lucuma.ui.syntax.toast.*
import lucuma.ui.undo.AsyncAction
import lucuma.ui.undo.UndoSetter
import org.typelevel.log4cats.Logger

def focusObs(
  programId: Program.Id,
  obsId:     Option[Observation.Id]
)(using router: AppRouter): Callback =
  router.pushPage:
    (AppTab.Observations, programId, obsId.fold(Focused.None)(Focused.singleObs(_))).some

def focusGroup(
  programId: Program.Id,
  groupId:   Option[Group.Id]
)(using router: AppRouter): Callback =
  router.pushPage:
    (AppTab.Observations, programId, groupId.fold(Focused.None)(Focused.group(_))).some

/** The name of the group if it has one, otherwise the short form of its id. */
def groupLabel(group: Group): String = group.name.fold(group.id.shortName)(_.value)

def cloneObs(
  programId:    Program.Id,
  obsIds:       List[Observation.Id],
  newGroupId:   Option[Group.Id],
  observations: UndoSetter[ObservationList],
  sequenceCopy: CloneSequenceMode = CloneSequenceMode.None
)(using AppRouter, ToastCtx[IO], OdbObservationApi[IO]): IO[Unit] =
  ObsActions
    .cloneObservations(
      obsIds,
      newGroupId,
      sequenceCopy,
      focusObs = obsId => focusObs(programId, obsId.some),
      postMessage = ToastCtx[IO].showToast(_)
    )(observations)
    .void

/** Copies `obsIds`, from another program, into `programId`. */
def copyObs(
  programId:    Program.Id,
  obsIds:       List[Observation.Id],
  newGroupId:   Option[Group.Id],
  afterObsId:   Option[Observation.Id],
  observations: UndoSetter[ObservationList],
  sequenceCopy: CloneSequenceMode
)(using AppRouter, ToastCtx[IO], OdbObservationApi[IO]): IO[Unit] =
  ObsActions
    .copyObservations(
      obsIds,
      programId,
      newGroupId,
      afterObsId,
      sequenceCopy,
      focusObs = obsId => focusObs(programId, obsId.some),
      postMessage = ToastCtx[IO].showToast(_)
    )(observations)
    .void
    .withToastDuring(s"Copying obs ${obsIds.mkString(", ")}")

/**
 * Duplicates `obs` right away when there is nothing to ask about its sequence. Otherwise sets
 * `duplicating` to `pending`, which opens the `SequenceCopyDialog`.
 */
def requestDuplicate[A](
  obs:         Observation,
  duplicating: View[Option[A]],
  pending:     A
)(duplicate: CloneSequenceMode => Callback): Callback =
  if obs.execution.sequenceCopyChoices.isEmpty then duplicate(CloneSequenceMode.None)
  else duplicating.set(pending.some)

/**
 * Duplicates `obs` into its own program group, for tabs other than Observations. `focusClone` runs
 * when the clone is created or redone, `onRemoved` when it is undone.
 */
def duplicateObs(
  obs:          Observation,
  sequenceCopy: CloneSequenceMode,
  observations: UndoSetter[ObservationList],
  groups:       GroupList,
  focusClone:   Observation.Id => Callback,
  onRemoved:    Callback
)(using ToastCtx[IO], OdbObservationApi[IO]): IO[Unit] =
  ObsActions
    .cloneObservations(
      List(obs.id),
      ObsGroupHelper.resolveGroupId(groups, obs.groupId),
      sequenceCopy,
      focusObs = focusClone,
      postMessage = ToastCtx[IO].showToast(_),
      onRemoved = onRemoved
    )(observations)
    .void
    .withToastDuring(s"Duplicating obs ${obs.id}")

def obsEditAttachments(
  obsId:         Observation.Id,
  attachmentIds: Set[Attachment.Id]
)(using
  odbApi:        OdbObservationApi[IO]
): IO[Unit] =
  odbApi.updateObservations(
    List(obsId),
    ObservationPropertiesInput(attachments = attachmentIds.toList.assign)
  )

object AddingObservation extends NewBoolean
type AddingObservation = AddingObservation.Type

def insertObs(
  programId:    Program.Id,
  parentId:     Option[Group.Id],
  observations: UndoSetter[ObservationList],
  adding:       View[AddingObservation]
)(using AppRouter, ToastCtx[IO], Logger[IO], OdbObservationApi[IO]): IO[Unit] =
  insertWith(ObsActions.insertObservation(programId, parentId, _, _), "Creating observation")(
    programId,
    observations,
    adding
  )

def insertDaytimeCalibration(
  programId:    Program.Id,
  parentId:     Option[Group.Id],
  observations: UndoSetter[ObservationList],
  adding:       View[AddingObservation]
)(using AppRouter, ToastCtx[IO], Logger[IO], OdbObservationApi[IO]): IO[Unit] =
  insertWith(
    ObsActions.insertDaytimeCalibration(programId, parentId, Instrument.GmosNorth, _, _),
    "Creating daytime calibration"
  )(programId, observations, adding)

private def insertWith(
  action:       (
    Observation.Id => Callback,
    String => IO[Unit]
  ) => AsyncAction[ObservationList, Observation.Id, Option[Observation]],
  toastMessage: String
)(
  programId:    Program.Id,
  observations: UndoSetter[ObservationList],
  adding:       View[AddingObservation]
)(using AppRouter, ToastCtx[IO], Logger[IO]): IO[Unit] =
  action(obsId => focusObs(programId, obsId.some), ToastCtx[IO].showToast(_))(
    observations
  ).void
    .switching(adding.as(AddingObservation.Value).async)
    .withToastDuring(toastMessage)

def insertGroup(
  programId: Program.Id,
  parentId:  Option[Group.Id],
  groups:    UndoSetter[GroupList],
  adding:    View[AddingObservation]
)(using router: AppRouter, odbApi: OdbGroupApi[IO])(using Logger[IO]): IO[Unit] =
  odbApi
    .createGroup(programId, parentId)
    .flatMap: group =>
      ObsActions
        .groupExistence(group.id, g => focusGroup(programId, g.some))
        .set(groups)(group.some)
        .toAsync
    .void
    .switching(adding.as(AddingObservation.Value).async)

/**
 * Duplicates `group` with its contents right after it, focusing the new group. Shows a toast and
 * flips `adding` while it works.
 */
def duplicateGroup(
  programId:             Program.Id,
  group:                 Group,
  sequenceCopy:          CloneSequenceMode,
  observationsAndGroups: UndoSetter[ObservationsAndGroups],
  adding:                View[AddingObservation]
)(using AppRouter, ToastCtx[IO], Logger[IO], OdbGroupApi[IO]): IO[Unit] =
  ObsActions
    .cloneGroup(
      group.id,
      NonNegShort.unsafeFrom((group.parentIndex.value + 1).toShort),
      sequenceCopy,
      focusGroup = gid => focusGroup(programId, gid.some),
      postMessage = ToastCtx[IO].showToast(_)
    )(observationsAndGroups)
    .void
    .switching(adding.as(AddingObservation.Value).async)
    .withToastDuring(s"Duplicating group ${groupLabel(group)}")
