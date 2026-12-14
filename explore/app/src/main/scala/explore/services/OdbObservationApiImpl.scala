// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.services

import cats.effect.Async
import cats.effect.Resource
import cats.effect.syntax.all.*
import cats.implicits.*
import clue.StreamingClient
import clue.data.*
import clue.data.syntax.*
import clue.syntax.*
import crystal.Pot
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosBigDecimal
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.Attachment
import explore.model.ConfigurationRequest
import explore.model.GuidingConfiguration
import explore.model.MaskDesign
import explore.model.Observation
import explore.model.ObservationsAndGroups
import explore.model.SchedulingConstraints
import explore.utils.*
import lucuma.ags.GuideStarId
import lucuma.ags.GuideStarName
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.FacilityObservingModeType
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.math.Coordinates
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.Group
import lucuma.core.model.ObservationReference
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.OdbError
import lucuma.schemas.ObservationDB
import lucuma.schemas.ObservationDB.Enums.Existence
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.model.enums.BlindOffsetType
import lucuma.schemas.odb.drain
import lucuma.schemas.odb.input.*
import queries.common.ObsQueriesGQL.*
import queries.common.ProgramSummaryQueriesGQL.AllProgramObservations
import queries.common.ProgramSummaryQueriesGQL.AllProgramObservationsObservingMode
import queries.common.TargetQueriesGQL.SetGuideTarget

import java.time.Instant
import scala.concurrent.duration.*

trait OdbObservationApiImpl[F[_]: Async](using StreamingClient[F, ObservationDB])
    extends OdbObservationApi[F]:
  self: OdbApiHelper[F] =>

  def updateObservations(input: UpdateObservationsInput): F[Unit] =
    UpdateObservationMutation[F]
      .execute(input)
      .processErrors
      .void

  // The ODB skips a telluric silently when the edit touches anything but its science ETM.
  def updateTelluricObservation(obsId: Observation.Id, input: UpdateObservationsInput): F[Unit] =
    UpdateObservationMutation[F]
      .execute(input)
      .processErrors
      .flatMap: result =>
        raiseAndResetCache(
          new Exception(s"The ODB did not apply the exposure time change to telluric $obsId.")
        ).unlessA(result.updateObservations.observations.exists(_.id === obsId))

  def updateObservations(
    obsIds: List[Observation.Id],
    input:  ObservationPropertiesInput
  ): F[Unit] =
    updateObservations:
      UpdateObservationsInput(
        WHERE = obsIds.toWhereObservation.assign,
        SET = input
      )

  def updateDaytimeCalibration(obsId: Observation.Id, input: DaytimeCalibrationInput): F[Unit] =
    UpdateObservationMutation[F]
      .execute:
        UpdateObservationsInput(
          WHERE = List(obsId).toWhereObservation.assign,
          SET = ObservationPropertiesInput(observingMode =
            ObservingModeInput.DaytimeCalibration(input).assign
          )
        )
      .processErrorsKeepingCache { case _: OdbError.InvalidArgument => }
      .void

  def updateObservationConstraintSet(
    obsIds:      List[Observation.Id],
    constraints: ConstraintSet
  ): F[Unit] = {
    val createER: ElevationRangeInput = constraints.elevationRange match
      case ElevationRange.ByAirMass(min, max)   =>
        ElevationRangeInput(airMass =
          // These are actually safe, because min and max in the model are refined [1.0 - 3.0]
          AirMassRangeInput(
            min = PosBigDecimal.unsafeFrom(min.toBigDecimal).assign,
            max = PosBigDecimal.unsafeFrom(max.toBigDecimal).assign
          ).assign
        )
      case ElevationRange.ByHourAngle(min, max) =>
        ElevationRangeInput(hourAngle =
          HourAngleRangeInput(
            minHours = min.toBigDecimal.assign,
            maxHours = max.toBigDecimal.assign
          ).assign
        )

    val editInput = ObservationPropertiesInput(
      constraintSet = ConstraintSetInput(
        imageQuality = constraints.imageQuality.assign,
        cloudExtinction = constraints.cloudExtinction.assign,
        skyBackground = constraints.skyBackground.assign,
        waterVapor = constraints.waterVapor.assign,
        elevationRange = createER.assign
      ).assign
    )

    updateObservations(obsIds, editInput)
  }

  def updateVisualizationTime(
    obsIds:          List[Observation.Id],
    observationTime: Option[Instant]
  ): F[Unit] = {
    val editInput = ObservationTimesInput(observationTime =
      observationTime.flatMap(Timestamp.fromInstantTruncated).orUnassign
    )

    UpdateObservationTimesMutation[F]
      .execute:
        UpdateObservationsTimesInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = editInput
        )
      .processErrors
      .void
  }

  def updateVisualizationDuration(
    obsIds:              List[Observation.Id],
    observationDuration: Option[TimeSpan]
  ): F[Unit] = {
    val editInput = ObservationTimesInput(
      observationDuration = observationDuration.map(_.toInput).orUnassign
    )

    UpdateObservationTimesMutation[F]
      .execute:
        UpdateObservationsTimesInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = editInput
        )
      .processErrors
      .void
  }

  def updateVisualizationTimeAndDuration(
    obsIds:              List[Observation.Id],
    observationTime:     Option[Instant],
    observationDuration: Option[TimeSpan]
  ): F[Unit] = {
    val editInput =
      ObservationTimesInput(
        observationTime = observationTime.flatMap(Timestamp.fromInstantTruncated).orUnassign,
        observationDuration = observationDuration.map(_.toInput).orUnassign
      )

    UpdateObservationTimesMutation[F]
      .execute:
        UpdateObservationsTimesInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = editInput
        )
      .processErrors
      .void
  }

  def updatePosAngle(
    obsIds:             List[Observation.Id],
    posAngleConstraint: PosAngleConstraint
  ): F[Unit] = {
    val editInput =
      ObservationPropertiesInput(posAngleConstraint = posAngleConstraint.toInput.assign)

    UpdateObservationMutation[F]
      .execute:
        UpdateObservationsInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = editInput
        )
      .processErrors
      .void
  }

  def updateGhostIfu2SkyPosition(
    obsIds:      List[Observation.Id],
    skyPosition: Option[Coordinates]
  ): F[Unit] = {
    val editInput = ObservationPropertiesInput(observingMode =
      ObservingModeInput
        .GhostIfu(
          GhostIfuInput(skyPosition =
            skyPosition
              .map(c => CoordinatesInput(ra = c.ra.toInput.assign, dec = c.dec.toInput.assign))
              .orUnassign
          )
        )
        .assign
    )

    updateObservations(obsIds, editInput)
  }

  def updateExplicitBase(
    obsIds:       List[Observation.Id],
    explicitBase: Option[Coordinates]
  ): F[Unit] = {
    val editInput = ObservationPropertiesInput(targetEnvironment =
      TargetEnvironmentInput(explicitBase =
        explicitBase
          .map(c => CoordinatesInput(ra = c.ra.toInput.assign, dec = c.dec.toInput.assign))
          .orUnassign
      ).assign
    )

    updateObservations(obsIds, editInput)
  }

  def updateGuiding(obsIds: List[Observation.Id], guiding: GuidingConfiguration): F[Unit] =
    updateObservations(
      obsIds,
      ObservationPropertiesInput(targetEnvironment =
        TargetEnvironmentInput(
          explicitGuideProbe = guiding.explicitGuideProbe.orUnassign,
          altair = guiding.altair.map(_.toInput).orUnassign
        ).assign
      )
    )

  def updateNotes(
    obsIds: List[Observation.Id],
    notes:  Option[NonEmptyString]
  ): F[Unit] = {
    val editInput = ObservationPropertiesInput(observerNotes = notes.orUnassign)

    UpdateObservationMutation[F]
      .execute:
        UpdateObservationsInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = editInput
        )
      .processErrors
      .void
  }

  def createObservation(
    programId: Program.Id,
    parentId:  Option[Group.Id]
  ): F[Observation] =
    ProgramCreateObservation[F]
      .execute:
        CreateObservationInput(
          programId = programId.assign,
          SET = parentId
            .map(gId => ObservationPropertiesInput(groupId = gId.assign))
            .orIgnore
        )
      .processNoDataErrors
      .map: result =>
        result.createObservation.observation

  def createObservationWithTargets(
    programId: Program.Id,
    targetIds: Set[Target.Id]
  ): F[Observation] =
    ProgramCreateObservation[F]
      .execute:
        CreateObservationInput(
          programId = programId.assign,
          SET = ObservationPropertiesInput(
            targetEnvironment = TargetEnvironmentInput(asterism = targetIds.toList.assign).assign
          ).assign
        )
      .processErrors
      .map(_.createObservation.observation)

  def createDaytimeCalibration(
    programId:  Program.Id,
    parentId:   Option[Group.Id],
    instrument: Instrument
  ): F[Observation] =
    ProgramCreateObservation[F]
      .execute:
        CreateObservationInput(
          programId = programId.assign,
          SET = ObservationPropertiesInput(
            groupId = parentId.orIgnore,
            observingMode = ObservingModeInput
              .DaytimeCalibration(DaytimeCalibrationInput(instrument = instrument.assign))
              .assign
          ).assign
        )
      .processErrorsIgnoring(ignorePendingObsCalc)
      .map(_.createObservation.observation)
      .flatMap(hydrateObservingMode)

  // Re-hydrate an observation with a one query call to fill the blanks of the subquery.
  private[services] def hydrateObservingMode(obs: Observation): F[Observation] =
    obs.basicConfiguration.fold(obs.pure[F]): bc =>
      observationObservingMode(obs.id, bc.obsModeType).map: mode =>
        Observation.observingMode.replace(Pot.Ready(mode))(obs)

  def cloneObservation(
    obsId:        Observation.Id,
    newGroupId:   Option[Group.Id],
    sequenceCopy: CloneSequenceMode
  ): F[Observation] =
    CloneObservationMutation[F]
      .execute:
        CloneObservationInput(
          observationId = obsId.assign,
          SET = ObservationPropertiesInput(groupId = newGroupId.orUnassign).assign,
          sequence = sequenceCopy
        )
      .processNoDataErrors
      .map(_.cloneObservation.newObservation)
      .flatMap(hydrateObservingMode)

  def copyObservations(
    obsIds:       List[Observation.Id],
    programId:    Program.Id,
    newGroupId:   Option[Group.Id],
    afterObsId:   Option[Observation.Id],
    sequenceCopy: CloneSequenceMode
  ): F[List[Observation]] =
    CopyObservationsMutation[F]
      .execute:
        CopyObservationsInput(
          observationIds = obsIds,
          destinationProgramId = programId,
          groupId = newGroupId.filter(_ => afterObsId.isEmpty).orIgnore,
          afterObservationId = afterObsId.orIgnore,
          copyFinderCharts = true,
          copyMosMasks = true,
          sequence = sequenceCopy
        )
      .processNoDataErrors
      .flatMap:
        _.copyObservations.copies
          .map(_.newObservation)
          // The copies are already committed: a failed hydration must not hide them.
          .parTraverseN(8)(obs => hydrateObservingMode(obs).handleError(_ => obs))

  def sequenceCopyChoices(obsIds: List[Observation.Id]): F[List[CloneSequenceMode]] =
    ObservationsSequenceState[F]
      .query(obsIds.toWhereObservation)
      .processErrors
      .map: data =>
        ObservationsAndGroups.mergeSequenceCopyChoices:
          data.observations.matches.map(_.execution.sequenceCopyChoices)

  def applyObservation(
    obsId:                   Observation.Id,
    onTargets:               Option[List[Target.Id]] = none,
    onConstraintSet:         Option[ConstraintSet] = none,
    onSchedulingConstraints: Option[SchedulingConstraints] = none
  ): F[Observation] =
    CloneObservationMutation[F]
      .execute:
        CloneObservationInput(
          observationId = obsId.assign,
          SET = ObservationPropertiesInput(
            targetEnvironment =
              onTargets.map(tids => TargetEnvironmentInput(asterism = tids.assign)).orIgnore,
            constraintSet = onConstraintSet.map(_.toInput).orIgnore,
            schedulingConstraints = onSchedulingConstraints.map(_.toInput).orIgnore,
            attachments = List.empty.assign // Always clean observation attachments
          ).assign,
          sequence = CloneSequenceMode.None
        )
      .processErrorsIgnoring(ignorePendingObsCalc)
      .map(_.cloneObservation.newObservation)
      .flatMap(hydrateObservingMode)

  def deleteObservation(obsId: Observation.Id): F[Unit] =
    deleteObservations(List(obsId))

  def undeleteObservation(obsId: Observation.Id): F[Unit] =
    undeleteObservations(List(obsId))

  def deleteObservations(obsIds: List[Observation.Id]): F[Unit] =
    UpdateObservationMutation[F]
      .execute:
        UpdateObservationsInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = ObservationPropertiesInput(existence = Existence.Deleted.assign)
        )
      .processErrors
      .void

  def undeleteObservations(obsIds: List[Observation.Id]): F[Unit] =
    UpdateObservationMutation[F]
      .execute:
        UpdateObservationsInput(
          WHERE = obsIds.toWhereObservation.assign,
          SET = ObservationPropertiesInput(existence = Existence.Present.assign),
          includeDeleted = true.assign
        )
      .processErrors
      .void

  /**
   * @param programId
   * @param obsId
   * @param groupId
   *   Group to move to. `None` to move to top level
   * @param groupIndex
   *   New index in group. `None` to leave position unchanged
   */
  def moveObservation(
    obsId:      Observation.Id,
    groupId:    Option[Group.Id],
    groupIndex: NonNegShort
  ): F[Unit] =
    val input = UpdateObservationsInput(
      WHERE = obsId.toWhereObservation.assign,
      SET = ObservationPropertiesInput(
        groupId = groupId.orUnassign,
        groupIndex = groupIndex.assign
      )
    )
    UpdateObservationMutation[F].execute(input).processErrors.void

  def setGuideTarget(obsId: Observation.Id, selection: Option[GuideStarId]): F[Unit] =
    val input = SetGuideTargetInput(
      observationId = obsId.assign,
      guideTarget = selection
        .map: id =>
          id.catalogName.fold(
            GuideTargetSelectionInput.ObservationTarget(
              ObservationGuideTargetSelectionInput(targetId = id.observationTargetId.orIgnore)
            )
          )(name => GuideTargetSelectionInput.CatalogName(name.toNonEmptyString))
        .orUnassign
    )
    SetGuideTarget[F].execute(input).processErrors.void

  def guideTargetSelection(obsId: Observation.Id): F[Option[GuideStarId]] =
    ObservationLoadedElements[F]
      .query(obsId)
      .processErrors
      .map:
        _.observation
          .flatMap(_.targetEnvironment.guideTargetSelection)
          .flatMap: s =>
            Observation.guideStarSelection(s.catalogName, s.observationTarget.map(_.targetId))

  def maskDesign(
    obsId:        Observation.Id,
    attachmentId: Attachment.Id,
    linkedToObs:  Boolean
  ): F[Option[MaskDesign]] =
    if linkedToObs then
      ObservationMaskDesignQuery[F]
        .query(obsId)
        .processErrors
        .map:
          _.observation.flatMap(_.attachments.find(_.id === attachmentId).flatMap(_.mask))
    else
      ProgramMaskDesignQuery[F]
        .query(obsId)
        .processErrors
        .map:
          _.observation.flatMap(_.program.attachments.find(_.id === attachmentId).flatMap(_.mask))

  def createConfigurationRequest(
    obsId:         Observation.Id,
    justification: Option[NonEmptyString]
  ): F[ConfigurationRequest] =
    val input = CreateConfigurationRequestInput(
      observationId = obsId.assign,
      SET = ConfigurationRequestProperties(justification = justification.orIgnore).assign
    )
    CreateConfigurationRequestMutation[F].execute(input).processErrors.map(_._1)

  def updateConfiguration(
    obsId:              Observation.Id,
    observingMode:      Input[ObservingModeInput],
    posAngleConstraint: Input[PosAngleConstraintInput] = Input.ignore,
    altair:             Input[AltairInput] = Input.ignore
  ): F[Option[ObservingMode]] =
    // No mode assigned means the mode is being removed, so the response's `observingMode` is null
    // and no mode-view needs selecting.
    val flags: ModeViewFlags = modeViewFlagsFor(observingMode)

    // The ODB rejects Altair behind modes that don't support it, so switching to one (or removing
    // the mode) drops it in the same mutation.
    val keepsAltair: Boolean =
      observingMode.fold(true, false, modeTypeFor(_).exists(_.supportsAltair))

    val input = UpdateObservationsInput(
      WHERE = obsId.toWhereObservation.assign,
      SET = ObservationPropertiesInput(
        observingMode = observingMode,
        posAngleConstraint = posAngleConstraint,
        // An explicit Altair assignment or removal is forwarded as is; otherwise Altair is left
        // alone unless the new mode can't carry it.
        targetEnvironment = altair match
          case Ignore               =>
            if keepsAltair then Input.ignore
            else TargetEnvironmentInput(altair = Input.unassign).assign
          case Assign(_) | Unassign =>
            TargetEnvironmentInput(altair = altair).assign
      )
    )

    UpdateConfigurationMutation[F]
      .execute(
        input,
        includeGmosNorthLongSlit = flags.gmosNorthLongSlit,
        includeGmosSouthLongSlit = flags.gmosSouthLongSlit,
        includeGmosNorthImaging = flags.gmosNorthImaging,
        includeGmosSouthImaging = flags.gmosSouthImaging,
        includeGmosNorthMos = flags.gmosNorthMos,
        includeGmosSouthMos = flags.gmosSouthMos,
        includeGmosNorthIfu = flags.gmosNorthIfu,
        includeGmosSouthIfu = flags.gmosSouthIfu,
        includeFlamingos2Imaging = flags.flamingos2Imaging,
        includeFlamingos2LongSlit = flags.flamingos2LongSlit,
        includeFlamingos2Mos = flags.flamingos2Mos,
        includeIgrins2LongSlit = flags.igrins2LongSlit,
        includeGnirsImaging = flags.gnirsImaging,
        includeGnirsLongSlit = flags.gnirsLongSlit,
        includeGnirsIfu = flags.gnirsIfu,
        includeGhostIfu = flags.ghostIfu,
        includeScorpioLongSlit = flags.scorpioLongSlit,
        includeScorpioImaging = flags.scorpioImaging,
        includeVisitor = flags.visitor,
        includeExchange = flags.exchange,
        includeDaytimeCalibration = flags.daytimeCalibration
      )
      .processErrors
      .map(_.updateObservations.observations.headOption.flatMap(_.observingMode))

  def setObservationWorkflowState(obsId: Observation.Id, st: ObservationWorkflowState): F[Unit] =
    SetObservationWorkflowStateMutation[F]
      .execute:
        SetObservationWorkflowStateInput(obsId, st)
      .processErrors
      .void

  def resolveObservationReference(
    obsRef: ObservationReference
  ): F[Option[(Program.Id, Observation.Id)]] =
    ResolveObsReference[F]
      .query(obsRef.assign)
      .processErrors
      .map(_.observation.map(r => (r.program.id, r.id)))

  def observationEditSubscription(
    obsId: Observation.Id
  ): Resource[F, fs2.Stream[F, Unit]] =
    ObservationEditSubscription
      .subscribe[F](obsId.toObservationEditInput)
      .raiseFirstNoDataError
      .ignoreGraphQLErrors
      .map: // TODO Do we want throttle in all subscriptions? Parametrize throttle timeout?
        _.void.throttle(5.seconds)

  def programObservationsDeltaSubscription(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, ProgramObservationsDelta.Data.ObservationEdit]] =
    ProgramObservationsDelta
      .subscribe[F](programId.toObservationEditInput)
      .processErrors("ProgramObservationsDelta", ignorePendingObsCalc)
      .map(_.map(_.observationEdit))

  def allProgramObservations(programId: Program.Id): F[List[Observation]] =
    drain(
      (offset: Option[Observation.Id]) =>
        AllProgramObservations[F]
          .query(programId.toWhereObservation, offset.orUnassign)
          // We need this because we currently get errors for things like having no targets
          .processNoDataErrors
          .map(_.observations),
      _.matches,
      _.hasMore,
      _.id
    )

  // One flag per `ObservingMode`, for the `@include` directives in `ObservingModeByTypeSubquery`
  private case class ModeViewFlags(
    gmosNorthLongSlit:  Boolean = false,
    gmosSouthLongSlit:  Boolean = false,
    gmosNorthImaging:   Boolean = false,
    gmosSouthImaging:   Boolean = false,
    gmosNorthMos:       Boolean = false,
    gmosSouthMos:       Boolean = false,
    gmosNorthIfu:       Boolean = false,
    gmosSouthIfu:       Boolean = false,
    flamingos2Imaging:  Boolean = false,
    flamingos2LongSlit: Boolean = false,
    flamingos2Mos:      Boolean = false,
    igrins2LongSlit:    Boolean = false,
    gnirsImaging:       Boolean = false,
    gnirsLongSlit:      Boolean = false,
    gnirsIfu:           Boolean = false,
    ghostIfu:           Boolean = false,
    scorpioLongSlit:    Boolean = false,
    scorpioImaging:     Boolean = false,
    visitor:            Boolean = false,
    exchange:           Boolean = false,
    daytimeCalibration: Boolean = false
  )

  // `ObservingModeInput` is a `@oneOf`, so it names exactly the mode-view to turn on.
  private def modeViewFlagsFor(input: Input[ObservingModeInput]): ModeViewFlags =
    input.toOption.fold(ModeViewFlags()):
      case ObservingModeInput.Visitor(_)            => ModeViewFlags(visitor = true)
      case ObservingModeInput.Exchange(_)           => ModeViewFlags(exchange = true)
      case ObservingModeInput.DaytimeCalibration(_) => ModeViewFlags(daytimeCalibration = true)
      case facilityInput                            =>
        modeTypeFor(facilityInput).fold(ModeViewFlags())(modeViewFlagsFor)

  // Visitor and exchange inputs don't pin down a single mode type, and neither can carry Altair.
  private def modeTypeFor(input: ObservingModeInput): Option[FacilityObservingModeType] =
    input match
      case ObservingModeInput.GmosNorthLongSlit(_)  => ObservingModeType.GmosNorthLongSlit.some
      case ObservingModeInput.GmosSouthLongSlit(_)  => ObservingModeType.GmosSouthLongSlit.some
      case ObservingModeInput.GmosNorthImaging(_)   => ObservingModeType.GmosNorthImaging.some
      case ObservingModeInput.GmosSouthImaging(_)   => ObservingModeType.GmosSouthImaging.some
      case ObservingModeInput.GmosNorthMos(_)       => ObservingModeType.GmosNorthMos.some
      case ObservingModeInput.GmosSouthMos(_)       => ObservingModeType.GmosSouthMos.some
      case ObservingModeInput.GmosNorthIfu(_)       => ObservingModeType.GmosNorthIfu.some
      case ObservingModeInput.GmosSouthIfu(_)       => ObservingModeType.GmosSouthIfu.some
      case ObservingModeInput.Flamingos2Imaging(_)  => ObservingModeType.Flamingos2Imaging.some
      case ObservingModeInput.Flamingos2LongSlit(_) => ObservingModeType.Flamingos2LongSlit.some
      case ObservingModeInput.Flamingos2Mos(_)      => ObservingModeType.Flamingos2Mos.some
      case ObservingModeInput.Igrins2LongSlit(_)    => ObservingModeType.Igrins2LongSlit.some
      case ObservingModeInput.GnirsImaging(_)       => ObservingModeType.GnirsImaging.some
      case ObservingModeInput.GnirsLongSlit(_)      => ObservingModeType.GnirsLongSlit.some
      case ObservingModeInput.GnirsIfu(_)           => ObservingModeType.GnirsIfu.some
      // Deprecated in favor of gnirsLongSlit / gnirsIfu, and never built here.
      case ObservingModeInput.GnirsSpectroscopy(_)  =>
        sys.error("Deprecated gnirsSpectroscopy input; use gnirsLongSlit or gnirsIfu")
      case ObservingModeInput.GhostIfu(_)           => ObservingModeType.GhostIfu.some
      case ObservingModeInput.ScorpioLongSlit(_)    => ObservingModeType.ScorpioLongSlit.some
      case ObservingModeInput.ScorpioImaging(_)     => ObservingModeType.ScorpioImaging.some
      case ObservingModeInput.Visitor(_)            => none
      case ObservingModeInput.Exchange(_)           => none
      case ObservingModeInput.DaytimeCalibration(_) => none

  // Every ObservingModeType maps to exactly one `ObservingMode` union view.
  // We turn on only that view's `@include` flag so the server resolves a single mode-view.
  private def modeViewFlagsFor(modeType: ObservingModeType): ModeViewFlags =
    modeType match
      case ObservingModeType.Igrins2LongSlit                                 =>
        ModeViewFlags(igrins2LongSlit = true)
      case ObservingModeType.Flamingos2Imaging                               =>
        ModeViewFlags(flamingos2Imaging = true)
      case ObservingModeType.Flamingos2LongSlit                              =>
        ModeViewFlags(flamingos2LongSlit = true)
      case ObservingModeType.Flamingos2Mos                                   =>
        ModeViewFlags(flamingos2Mos = true)
      case ObservingModeType.GmosNorthLongSlit                               =>
        ModeViewFlags(gmosNorthLongSlit = true)
      case ObservingModeType.GmosNorthImaging                                =>
        ModeViewFlags(gmosNorthImaging = true)
      case ObservingModeType.GmosNorthMos                                    =>
        ModeViewFlags(gmosNorthMos = true)
      case ObservingModeType.GmosSouthLongSlit                               =>
        ModeViewFlags(gmosSouthLongSlit = true)
      case ObservingModeType.GmosSouthImaging                                =>
        ModeViewFlags(gmosSouthImaging = true)
      case ObservingModeType.GmosSouthMos                                    =>
        ModeViewFlags(gmosSouthMos = true)
      case ObservingModeType.GmosNorthIfu                                    =>
        ModeViewFlags(gmosNorthIfu = true)
      case ObservingModeType.GmosSouthIfu                                    =>
        ModeViewFlags(gmosSouthIfu = true)
      case ObservingModeType.GnirsImaging                                    =>
        ModeViewFlags(gnirsImaging = true)
      case ObservingModeType.GnirsLongSlit                                   =>
        ModeViewFlags(gnirsLongSlit = true)
      case ObservingModeType.GnirsIfu                                        =>
        ModeViewFlags(gnirsIfu = true)
      case ObservingModeType.GhostIfu                                        =>
        ModeViewFlags(ghostIfu = true)
      case ObservingModeType.ScorpioLongSlit                                 =>
        ModeViewFlags(scorpioLongSlit = true)
      case ObservingModeType.ScorpioImaging                                  =>
        ModeViewFlags(scorpioImaging = true)
      case ObservingModeType.ExchangeKeck | ObservingModeType.ExchangeSubaru =>
        ModeViewFlags(exchange = true)
      case ObservingModeType.AlopekeSpeckle | ObservingModeType.AlopekeWideField |
          ObservingModeType.MaroonX | ObservingModeType.VisitorNorth |
          ObservingModeType.VisitorSouth | ObservingModeType.ZorroSpeckle |
          ObservingModeType.ZorroWideField =>
        ModeViewFlags(visitor = true)
      case ObservingModeType.DaytimeCalibration                              =>
        ModeViewFlags(daytimeCalibration = true)

  private def fetchObservingModes(
    where:    WhereObservation,
    modeType: ObservingModeType
  ): F[List[(Observation.Id, Option[ObservingMode])]] =
    val flags: ModeViewFlags = modeViewFlagsFor(modeType)
    drain(
      (offset: Option[Observation.Id]) =>
        AllProgramObservationsObservingMode[F]
          .query(
            where,
            offset.orUnassign,
            includeGmosNorthLongSlit = flags.gmosNorthLongSlit,
            includeGmosSouthLongSlit = flags.gmosSouthLongSlit,
            includeGmosNorthImaging = flags.gmosNorthImaging,
            includeGmosSouthImaging = flags.gmosSouthImaging,
            includeGmosNorthMos = flags.gmosNorthMos,
            includeGmosSouthMos = flags.gmosSouthMos,
            includeGmosNorthIfu = flags.gmosNorthIfu,
            includeGmosSouthIfu = flags.gmosSouthIfu,
            includeFlamingos2Imaging = flags.flamingos2Imaging,
            includeFlamingos2LongSlit = flags.flamingos2LongSlit,
            includeFlamingos2Mos = flags.flamingos2Mos,
            includeIgrins2LongSlit = flags.igrins2LongSlit,
            includeGnirsImaging = flags.gnirsImaging,
            includeGnirsLongSlit = flags.gnirsLongSlit,
            includeGnirsIfu = flags.gnirsIfu,
            includeGhostIfu = flags.ghostIfu,
            includeScorpioLongSlit = flags.scorpioLongSlit,
            includeScorpioImaging = flags.scorpioImaging,
            includeVisitor = flags.visitor,
            includeExchange = flags.exchange,
            includeDaytimeCalibration = flags.daytimeCalibration
          )
          .processNoDataErrors
          .map(_.observations),
      _.matches,
      _.hasMore,
      _.id
    ).map(_.map(m => (m.id, m.observingMode)))

  def programObservationsObservingModes(
    programId: Program.Id,
    modeType:  ObservingModeType
  ): F[List[(Observation.Id, Option[ObservingMode])]] =
    fetchObservingModes(
      WhereObservation(
        program = programId.toWhereProgram.assign,
        observingModeType = WhereOptionEqObservingModeType(EQ = modeType.assign).assign
      ),
      modeType
    )

  def observationObservingMode(
    obsId:    Observation.Id,
    modeType: ObservingModeType
  ): F[Option[ObservingMode]] =
    fetchObservingModes(obsId.toWhereObservation, modeType).map(_.headOption.flatMap(_._2))

  def obsCalcSubscription(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, ObsCalcSubscription.Data.ObscalcUpdate]] =
    ObsCalcSubscription
      .subscribe[F](ObscalcUpdateInput(programId.assign))
      .processErrors("ObsCalcSubscription", ignorePendingObsCalc)
      .map(_.map(_.obscalcUpdate))

  def setBlindOffsetTarget(
    obsId:           Observation.Id,
    target:          Target,
    blindOffsetType: BlindOffsetType
  ): F[Target.Id] =
    val optId: F[Option[Target.Id]] = SetBlindOffsetMutation[F]
      .execute(
        obsId.toWhereObservation,
        true,
        target.toTargetPropertiesInput.assign,
        blindOffsetType
      )
      .processErrors
      .map(
        _.updateObservations.observations.headOption
          .flatMap(_.targetEnvironment.blindOffsetTarget)
          .map(_.id)
      )
    // Since we just set the blind offset and didn't get an error, we should have a Target.Id
    optId.flatMap:
      case None        =>
        Async[F].raiseError(
          new Exception("Unexpected error: Target Id not return for blind offset creation.")
        )
      case Some(value) => value.pure

  def deleteBlindOffsetTarget(obsId: Observation.Id): F[Unit] =
    // The blind offset type doesn't really matter here.
    // Also the API deletes the target if we set useBlindOffset to false, but it doesn't
    // hurt to do it explicitly.
    SetBlindOffsetMutation[F]
      .execute(obsId.toWhereObservation, false, Input.unassign, BlindOffsetType.Automatic)
      .processErrors
      .void

  def initializeAutomaticBlindOffset(obsId: Observation.Id): F[Unit] =
    // By setting useBlindOffset to true and blindOffsetType to automatic, the target
    // we be set by whomever is doing the automatic target assignments. At the time of this
    // writing, that is explore.
    SetBlindOffsetMutation[F]
      .execute(obsId.toWhereObservation, true, Input.unassign, BlindOffsetType.Automatic)
      .processErrors
      .void
