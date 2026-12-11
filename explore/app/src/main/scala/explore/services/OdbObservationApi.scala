// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.services

import cats.effect.Resource
import cats.syntax.option.*
import clue.data.Input
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.Attachment
import explore.model.ConfigurationRequest
import explore.model.GuidingConfiguration
import explore.model.MaskDesign
import explore.model.Observation
import explore.model.SchedulingConstraints
import lucuma.ags.GuideStarId
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ObservingModeType
import lucuma.core.math.Coordinates
import lucuma.core.model.ConstraintSet
import lucuma.core.model.Group
import lucuma.core.model.ObservationReference
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.util.TimeSpan
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.model.enums.BlindOffsetType
import queries.common.ObsQueriesGQL.ObsCalcSubscription
import queries.common.ObsQueriesGQL.ProgramObservationsDelta

import java.time.Instant

trait OdbObservationApi[F[_]]:
  def updateObservations(input:        UpdateObservationsInput): F[Unit]
  def updateObservations(obsIds:       List[Observation.Id], input: ObservationPropertiesInput): F[Unit]
  def updateTelluricObservation(obsId: Observation.Id, input:       UpdateObservationsInput): F[Unit]

  /**
   * Replaces the daytime calibration mode. An ODB rejection of the input, such as an unusable mask,
   * is raised without resetting the program cache.
   */
  def updateDaytimeCalibration(obsId: Observation.Id, input: DaytimeCalibrationInput): F[Unit]
  def updateObservationConstraintSet(
    obsIds:      List[Observation.Id],
    constraints: ConstraintSet
  ): F[Unit]
  def updateVisualizationTime(
    obsIds:          List[Observation.Id],
    observationTime: Option[Instant]
  ): F[Unit]
  def updateVisualizationDuration(
    obsIds:              List[Observation.Id],
    observationDuration: Option[TimeSpan]
  ): F[Unit]
  def updateVisualizationTimeAndDuration(
    obsIds:              List[Observation.Id],
    observationTime:     Option[Instant],
    observationDuration: Option[TimeSpan]
  ): F[Unit]
  def updatePosAngle(
    obsIds:             List[Observation.Id],
    posAngleConstraint: PosAngleConstraint
  ): F[Unit]
  // Sets the GHOST IFU2 sky position on the given observations. None to clear
  def updateGhostIfu2SkyPosition(
    obsIds:      List[Observation.Id],
    skyPosition: Option[Coordinates]
  ): F[Unit]

  // Sets an explicit Base Position on the given observations. None resets it.
  def updateExplicitBase(
    obsIds:       List[Observation.Id],
    explicitBase: Option[Coordinates]
  ): F[Unit]

  // Sets the explicit guide probe and replaces the whole Altair configuration in one mutation, so
  // the ODB never validates a probe against the Altair setting being replaced. None clears either.
  def updateGuiding(obsIds: List[Observation.Id], guiding: GuidingConfiguration): F[Unit]

  def updateNotes(obsIds:                     List[Observation.Id], notes: Option[NonEmptyString]): F[Unit]
  def createObservation(programId:            Program.Id, parentId:        Option[Group.Id]): F[Observation]
  def createObservationWithTargets(programId: Program.Id, targetIds:       Set[Target.Id]): F[Observation]
  def createDaytimeCalibration(
    programId:  Program.Id,
    parentId:   Option[Group.Id],
    instrument: Instrument
  ): F[Observation]
  def cloneObservation(
    obsId:        Observation.Id,
    newGroupId:   Option[Group.Id],
    sequenceCopy: CloneSequenceMode
  ): F[Observation]

  /**
   * Copies `obsIds` from another program into `programId`, with their attachments: right after
   * `afterObsId` when given, otherwise at the end of `newGroupId`.
   */
  def copyObservations(
    obsIds:       List[Observation.Id],
    programId:    Program.Id,
    newGroupId:   Option[Group.Id],
    afterObsId:   Option[Observation.Id],
    sequenceCopy: CloneSequenceMode
  ): F[List[Observation]]

  /** The Sequence Copy choices for copying `obsIds`, empty when none has a stored sequence. */
  def sequenceCopyChoices(obsIds:  List[Observation.Id]): F[List[CloneSequenceMode]]
  def applyObservation(
    obsId:                   Observation.Id,
    onTargets:               Option[List[Target.Id]] = none,
    onConstraintSet:         Option[ConstraintSet] = none,
    onSchedulingConstraints: Option[SchedulingConstraints] = none
  ): F[Observation]
  def deleteObservation(obsId:     Observation.Id): F[Unit]
  def undeleteObservation(obsId:   Observation.Id): F[Unit]
  def deleteObservations(obsIds:   List[Observation.Id]): F[Unit]
  def undeleteObservations(obsIds: List[Observation.Id]): F[Unit]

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
  ): F[Unit]
  def setGuideTarget(obsId:       Observation.Id, selection: Option[GuideStarId]): F[Unit]
  def guideTargetSelection(obsId: Observation.Id): F[Option[GuideStarId]]
  def maskDesign(
    obsId:        Observation.Id,
    attachmentId: Attachment.Id,
    linkedToObs:  Boolean
  ): F[Option[MaskDesign]]

  def createConfigurationRequest(
    obsId:         Observation.Id,
    justification: Option[NonEmptyString]
  ): F[ConfigurationRequest]
  def updateConfiguration(
    obsId:              Observation.Id,
    observingMode:      Input[ObservingModeInput],
    posAngleConstraint: Input[PosAngleConstraintInput] = Input.ignore,
    altair:             Input[AltairInput] = Input.ignore
  ): F[Option[ObservingMode]]
  def setObservationWorkflowState(obsId: Observation.Id, st: ObservationWorkflowState): F[Unit]
  def resolveObservationReference(
    obsRef: ObservationReference
  ): F[Option[(Program.Id, Observation.Id)]]
  def observationEditSubscription(obsId: Observation.Id): Resource[F, fs2.Stream[F, Unit]]
  def programObservationsDeltaSubscription(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, ProgramObservationsDelta.Data.ObservationEdit]]
  def allProgramObservations(programId:  Program.Id): F[List[Observation]]

  /**
   * Fetches (id, full ObservingMode) pairs for every observation in the program of a given mode
   */
  def programObservationsObservingModes(
    programId: Program.Id,
    modeType:  ObservingModeType
  ): F[List[(Observation.Id, Option[ObservingMode])]]

  /**
   * Fetches the full ObservingMode for a single observation, given its mode type. Used to
   * re-hydrate the cached mode after observationEdit.
   */
  def observationObservingMode(
    obsId:    Observation.Id,
    modeType: ObservingModeType
  ): F[Option[ObservingMode]]

  def obsCalcSubscription(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, ObsCalcSubscription.Data.ObscalcUpdate]]

  def setBlindOffsetTarget(
    obsId:           Observation.Id,
    target:          Target,
    blindOffsetType: BlindOffsetType
  ): F[Target.Id]

  def deleteBlindOffsetTarget(obsId:        Observation.Id): F[Unit]
  def initializeAutomaticBlindOffset(obsId: Observation.Id): F[Unit]
