// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.effect.IO
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.react.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.Group
import explore.model.GroupClone
import explore.model.GroupList
import explore.model.Observation
import explore.model.ObservationList
import explore.model.ObservationsAndGroups
import explore.services.OdbGroupApi
import explore.services.OdbObservationApi
import japgolly.scalajs.react.*
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.TooActivation
import lucuma.core.model.Program
import lucuma.core.model.TelluricType
import lucuma.core.syntax.display.*
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.odb.input.*
import lucuma.ui.optics.*
import lucuma.ui.undo.Action
import lucuma.ui.undo.AsyncAction
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*

object ObsActions:
  def obsGroupInfo(
    obsId:  Observation.Id
  )(using
    odbApi: OdbObservationApi[IO]
  ): Action[ObservationsAndGroups, Option[(Option[Group.Id], NonNegShort)]] =
    Action(
      getter = ObservationsAndGroups.observations
        .andThen(ObservationList.obsWithId(obsId))
        .composeOptionLens(Observation.groupInfo)
        .get,
      setter = groupInfo =>
        observationsAndGroups =>
          groupInfo.fold(observationsAndGroups): newGroupInfo =>
            observationsAndGroups.relocateObservation(obsId, newGroupInfo._1, newGroupInfo._2)
    )(
      onSet = (_, groupInfo) =>
        groupInfo
          .map: (groupId, index) =>
            odbApi
              .moveObservation(obsId, groupId, index)
              .void
          .orEmpty
    )

  def groupParentInfo(
    groupId: Group.Id
  )(using
    odbApi:  OdbGroupApi[IO]
  ): Action[ObservationsAndGroups, Option[(Option[Group.Id], NonNegShort)]] =
    Action(
      getter = ObservationsAndGroups.groups
        .andThen(GroupList.groupWithId(groupId))
        .composeOptionLens(Group.parentInfo)
        .get,
      setter = parentInfo =>
        observationsAndGroups =>
          parentInfo.fold(observationsAndGroups): newParentInfo =>
            observationsAndGroups.relocateGroup(groupId, newParentInfo._1, newParentInfo._2)
    )(
      onSet = (_, parentInfo) =>
        parentInfo
          .map: (parentId, index) =>
            odbApi.moveGroup(groupId, parentId, index).void
          .orEmpty
    )

  def obsEditState(obsId: Observation.Id)(using
    odbApi: OdbObservationApi[IO]
  ) = Action(
    // need to also optimistically update the list of valid transistions
    access = ObservationList.obsWithId(obsId).composeOptionLens(Observation.unlawfulWorkflowState)
  )(
    onSet = (_, state) =>
      state
        .foldMap: st =>
          odbApi.setObservationWorkflowState(obsId, st)
  )

  def obsEditSubtitle(obsId: Observation.Id)(using
    odbApi: OdbObservationApi[IO]
  ): Action[ObservationList, Option[Option[NonEmptyString]]] = Action(
    access = ObservationList.obsWithId(obsId).composeOptionLens(Observation.subtitle)
  )(onSet =
    (_, subtitleOpt) =>
      odbApi.updateObservations(
        List(obsId),
        ObservationPropertiesInput(subtitle = subtitleOpt.flatten.orUnassign)
      )
  )

  def obsScienceBand(
    obsId: Observation.Id
  )(using odbApi: OdbObservationApi[IO]): Action[ObservationList, Option[ScienceBand]] =
    Action(
      access = ObservationList.obsWithId(obsId).composeOptionOptionLens(Observation.scienceBand)
    )(
      onSet = (_, scienceBand) =>
        odbApi.updateObservations(
          List(obsId),
          ObservationPropertiesInput(scienceBand = scienceBand.orUnassign)
        )
    )

  // The ODB raises the scheduling mode itself when the activation requires it, so only the
  // activation is sent.
  def obsTooActivation(
    obsId: Observation.Id
  )(using odbApi: OdbObservationApi[IO]): Action[ObservationList, Option[TooActivation]] =
    Action(
      access = ObservationList.obsWithId(obsId).composeOptionLens(Observation.tooActivationWithMode)
    )(
      onSet = (_, tooActivation) =>
        tooActivation.foldMap: a =>
          odbApi.updateObservations(
            List(obsId),
            ObservationPropertiesInput(
              schedulingConstraints = SchedulingConstraintsInput(tooActivation = a.assign).assign
            )
          )
    )

  // The telluric type lives inside the observing mode, thus only modes that generate
  // tellurics are accepted.
  private def telluricTypeModeInput(
    modeType:     ObservingModeType,
    telluricType: TelluricType
  ): Option[ObservingModeInput] =
    val input = telluricType.toInput.assign
    modeType match
      case ObservingModeType.Flamingos2LongSlit =>
        ObservingModeInput
          .Flamingos2LongSlit(Flamingos2LongSlitInput(telluricType = input))
          .some
      case ObservingModeType.Flamingos2Mos      =>
        ObservingModeInput.Flamingos2Mos(Flamingos2MosInput(telluricType = input)).some
      case ObservingModeType.Igrins2LongSlit    =>
        ObservingModeInput.Igrins2LongSlit(Igrins2LongSlitInput(telluricType = input)).some
      case ObservingModeType.GnirsLongSlit      =>
        ObservingModeInput.GnirsLongSlit(GnirsLongSlitInput(telluricType = input)).some
      case ObservingModeType.GnirsIfu           =>
        ObservingModeInput.GnirsIfu(GnirsIfuInput(telluricType = input)).some
      case _                                    =>
        none

  def obsTelluricType(
    obsId:    Observation.Id,
    modeType: ObservingModeType
  )(using
    odbApi:   OdbObservationApi[IO]
  )(using Logger[IO]): Action[ObservationList, Option[TelluricType]] =
    Action(
      getter = (obsList: ObservationList) =>
        obsList
          .get(obsId)
          .flatMap(_.observingMode.toOption.flatten)
          .flatMap(ObservingMode.telluricType.getOption),
      setter = telluricTypeOpt =>
        obsList =>
          telluricTypeOpt.fold(obsList): tt =>
            obsList.updatedWith(obsId):
              _.map:
                Observation.observingMode
                  .modify(_.map(_.map(ObservingMode.telluricType.replace(tt))))
    )(
      onSet = (_, telluricTypeOpt) =>
        telluricTypeOpt.foldMap: tt =>
          telluricTypeModeInput(modeType, tt).fold(
            // For developers
            error"No ObservingModeInput mapping for mode $modeType in telluricTypeModeInput"
          ): modeInput =>
            odbApi.updateObservations(
              List(obsId),
              ObservationPropertiesInput(observingMode = modeInput.assign)
            )
    )

  def groupExistence(
    groupId:  Group.Id,
    setGroup: Group.Id => Callback
  )(using
    odbApi:   OdbGroupApi[IO]
  ): Action[GroupList, Option[Group]] =
    Action(
      GroupList.groupWithId(groupId)
    )(
      onSet = (_, groupOpt) =>
        groupOpt.fold {
          odbApi.deleteGroup(groupId)
        }(_ => setGroup(groupId).toAsync),
      onRestore = (_, groupOpt) =>
        groupOpt.fold {
          odbApi.deleteGroup(groupId)
        } { _ =>
          odbApi.undeleteGroup(groupId) >> setGroup(groupId).toAsync
        }
    )

  /** What an undo stack entry of `cloneGroup` holds. */
  enum GroupCloneEdit:
    /** The Duplicate itself, before any undo or redo: adds the copy. */
    case Insert(copy: GroupClone)

    /** Undo and redo: removes the copy when present, otherwise puts `snapshot` back. */
    case Toggle(snapshot: Option[GroupClone])

  // ODB updates can add the copy first, so undo and redo go by the model, not the recorded value.
  def cloneGroup(
    groupId:      Group.Id,
    atIndex:      NonNegShort,
    sequenceCopy: CloneSequenceMode,
    focusGroup:   Group.Id => Callback = _ => Callback.empty,
    postMessage:  String => IO[Unit] = _ => IO.unit
  )(using
    odbApi:       OdbGroupApi[IO]
  ): AsyncAction[ObservationsAndGroups, GroupClone.Ids, GroupCloneEdit] =
    AsyncAction(
      asyncGet = odbApi
        .cloneGroup(groupId, atIndex, sequenceCopy)
        .map(clone => (clone.ids, GroupCloneEdit.Insert(clone))),
      getter = (ids: GroupClone.Ids) =>
        (oag: ObservationsAndGroups) => GroupCloneEdit.Toggle(oag.cloneWithIds(ids)),
      setter = (ids: GroupClone.Ids) =>
        (edit: GroupCloneEdit) =>
          (oag: ObservationsAndGroups) =>
            edit match
              case GroupCloneEdit.Insert(copy)     => oag.addClone(copy)
              case GroupCloneEdit.Toggle(snapshot) =>
                if oag.groups.contains(ids.root) then oag.removeClone(ids)
                else snapshot.fold(oag)(oag.addClone),
      onSet = ids => (_, _) => focusGroup(ids.root).toAsync,
      onRestore = ids =>
        // `oag` is the model before the restore is applied.
        (oag, _) =>
          if oag.groups.contains(ids.root) then
            odbApi.deleteGroupWithContents(ids.root) >>
              postMessage(s"Deleted group ${ids.root.shortName} and its contents")
          else
            odbApi.undeleteGroupWithContents(ids.root) >>
              postMessage(s"Restored group ${ids.root.shortName} and its contents") >>
              focusGroup(ids.root).toAsync
    )

  private def singleObsGetter(obsId: Observation.Id): ObservationList => Option[Observation] =
    _.get(obsId)

  private def obsListGetter(
    obsIds: List[Observation.Id]
  ): ObservationList => List[Option[Observation]] =
    obsList => obsIds.map(obsList.get)

  private def singleObsSetter(obsId: Observation.Id)(
    obsOpt: Option[Observation]
  ): ObservationList => ObservationList =
    obsList =>
      obsOpt.fold(obsList - obsId): obs =>
        obsList + (obsId -> obs)

  private def obsListSetter(obsIds: List[Observation.Id])(
    obsOpts: List[Option[Observation]]
  ): ObservationList => ObservationList =
    obsList =>
      obsIds.zip(obsOpts).foldLeft(obsList) { case (acc, (obsId, obsOpt)) =>
        singleObsSetter(obsId)(obsOpt)(acc)
      }

  def obsExistence(
    obsIds:      List[Observation.Id],
    focusObs:    Observation.Id => Callback = _ => Callback.empty,
    postMessage: String => IO[Unit] = _ => IO.unit
  )(using
    odbApi:      OdbObservationApi[IO]
  ): Action[ObservationList, List[Option[Observation]]] =
    Action(getter = obsListGetter(obsIds), setter = obsListSetter(obsIds))(
      onSet = (_, elemListOpt) =>
        elemListOpt.sequence.fold(
          odbApi.deleteObservations(obsIds) >>
            postMessage(s"Deleted ${obsIds.length} observation(s)")
        )(obsList => // Not much to do here, the observation must be created before we get here
          obsList.headOption.foldMap(obs => focusObs(obs.id).toAsync)
        ),
      onRestore = (_, elemWithIndexOpt) =>
        elemWithIndexOpt.sequence.fold(
          odbApi.deleteObservations(obsIds) >>
            postMessage(s"Deleted ${obsIds.length} observation(s)")
        )(obsList =>
          odbApi.undeleteObservations(obsIds) >>
            postMessage(s"Restored ${obsIds.length} observation(s)") >>
            obsList.headOption.foldMap(obs => focusObs(obs.id).toAsync)
        )
    )

  def cloneObservations(
    idsToClone:   List[Observation.Id],
    newGroupId:   Option[Group.Id],
    sequenceCopy: CloneSequenceMode,
    focusObs:     Observation.Id => Callback = _ => Callback.empty,
    postMessage:  String => IO[Unit] = _ => IO.unit,
    onRemoved:    Callback = Callback.empty
  )(using
    odbApi:       OdbObservationApi[IO]
  ): AsyncAction[ObservationList, List[Observation.Id], List[Option[Observation]]] =
    obsCreation(
      idsToClone.traverse(odbApi.cloneObservation(_, newGroupId, sequenceCopy)),
      focusObs,
      postMessage,
      onRemoved
    )

  def copyObservations(
    idsToCopy:    List[Observation.Id],
    programId:    Program.Id,
    newGroupId:   Option[Group.Id],
    afterObsId:   Option[Observation.Id],
    sequenceCopy: CloneSequenceMode,
    focusObs:     Observation.Id => Callback = _ => Callback.empty,
    postMessage:  String => IO[Unit] = _ => IO.unit
  )(using
    odbApi:       OdbObservationApi[IO]
  ): AsyncAction[ObservationList, List[Observation.Id], List[Option[Observation]]] =
    obsCreation(
      odbApi.copyObservations(idsToCopy, programId, newGroupId, afterObsId, sequenceCopy),
      focusObs,
      postMessage,
      Callback.empty
    )

  private def obsCreation(
    create:      IO[List[Observation]],
    focusObs:    Observation.Id => Callback,
    postMessage: String => IO[Unit],
    onRemoved:   Callback
  )(using
    odbApi:      OdbObservationApi[IO]
  ): AsyncAction[ObservationList, List[Observation.Id], List[Option[Observation]]] =
    AsyncAction(
      asyncGet = create.map(obsList => (obsList.map(_.id), obsList.map(_.some))),
      getter = obsListGetter,
      setter = obsListSetter,
      onSet = obsIds =>
        (_, elemListOpt) =>
          elemListOpt.sequence.fold(
            odbApi.deleteObservations(obsIds) >>
              postMessage(s"Deleted ${obsIds.length} observation(s)") >>
              onRemoved.toAsync
          )(obsList => obsList.headOption.foldMap(obs => focusObs(obs.id).toAsync)),
      onRestore = obsIds =>
        (_, elemListOpt) =>
          elemListOpt.sequence.fold(
            odbApi.deleteObservations(obsIds) >>
              postMessage(s"Deleted ${obsIds.length} observation(s)") >>
              onRemoved.toAsync
          )(obsList =>
            odbApi.undeleteObservations(obsIds) >>
              postMessage(s"Restored ${obsIds.length} observation(s)") >>
              obsList.headOption.foldMap(obs => focusObs(obs.id).toAsync)
          )
    )

  def insertObservation(
    programId:     Program.Id,
    parentGroupId: Option[Group.Id],
    focusObs:      Observation.Id => Callback = _ => Callback.empty,
    postMessage:   String => IO[Unit] = _ => IO.unit
  )(using
    odbApi:        OdbObservationApi[IO]
  ): AsyncAction[ObservationList, Observation.Id, Option[Observation]] =
    insertCreated(odbApi.createObservation(programId, parentGroupId), focusObs, postMessage)

  def insertDaytimeCalibration(
    programId:     Program.Id,
    parentGroupId: Option[Group.Id],
    instrument:    Instrument,
    focusObs:      Observation.Id => Callback = _ => Callback.empty,
    postMessage:   String => IO[Unit] = _ => IO.unit
  )(using
    odbApi:        OdbObservationApi[IO]
  ): AsyncAction[ObservationList, Observation.Id, Option[Observation]] =
    insertCreated(
      odbApi.createDaytimeCalibration(programId, parentGroupId, instrument),
      focusObs,
      postMessage
    )

  private def insertCreated(
    create:      IO[Observation],
    focusObs:    Observation.Id => Callback,
    postMessage: String => IO[Unit]
  )(using
    odbApi:      OdbObservationApi[IO]
  ): AsyncAction[ObservationList, Observation.Id, Option[Observation]] =
    AsyncAction(
      asyncGet = create.map(o => (o.id, o.some)),
      getter = singleObsGetter,
      setter = singleObsSetter,
      onSet = obsId =>
        (_, optObs) =>
          optObs.fold(
            odbApi.deleteObservations(List(obsId)) >>
              postMessage(s"Deleted observation $obsId")
          )(_ => focusObs(obsId).toAsync),
      onRestore = obsId =>
        (_, optObs) =>
          optObs.fold(
            odbApi.deleteObservations(List(obsId)) >>
              postMessage(s"Deleted observation $obsId")
          )(_ =>
            odbApi.undeleteObservations(List(obsId)) >>
              postMessage(s"Restored observation $obsId") >> focusObs(obsId).toAsync
          )
    )
