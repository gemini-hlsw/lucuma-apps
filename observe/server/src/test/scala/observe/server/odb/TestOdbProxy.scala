// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.odb

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.effect.Async
import cats.effect.Ref
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosLong
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Instrument
import lucuma.core.enums.ProgramType
import lucuma.core.enums.SkyBackground
import lucuma.core.enums.WaterVapor
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.ExecutionConfig
import lucuma.core.model.sequence.ExecutionSequence
import lucuma.core.model.sequence.InstrumentExecutionConfig
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2StaticConfig
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2StaticConfig
import lucuma.core.refined.auto.*
import lucuma.core.util.Timestamp
import lucuma.schemas.model.BasicConfiguration
import monocle.Lens
import monocle.syntax.all.focus
import observe.common.EventsGQL.RecordDatasetMutation.Data.RecordDataset.Dataset
import observe.common.ObsQueriesGql.ObsQuery.Data
import observe.common.ObsQueriesGql.ObsQuery.Data.Observation as ODBObservation
import observe.common.RemainingStepSubquery
import observe.model.dhs.ImageFileId
import observe.model.odb.ObsRecordedIds
import observe.server.TestCommon

import java.time.Instant
import scala.concurrent.duration.*

trait TestOdbProxy[F[_]] extends OdbProxy[F]:
  def outCapture: F[List[TestOdbProxy.OdbEvent]]

  /** Every remaining-steps and step read, in call order. */
  def readLog: F[List[TestOdbProxy.OdbRead]]

  /** The future limit of every step read, in call order. */
  def readLimits: F[List[(Observation.Id, NonNegInt)]]

object TestOdbProxy {

  case class SequenceState(
    acquisition: Option[Atom[?]],
    science:     List[Atom[?]]
  ):
    private def completeStepInAtom(
      stepId: Step.Id
    )(a: Atom[?]): Option[Atom[?]] =
      NonEmptyList
        .fromList(a.steps.filterNot(_.id === stepId))
        .map: newSteps =>
          a.copy(steps = newSteps)

    def completeStep(stepId: Step.Id): SequenceState =
      copy(
        acquisition = acquisition.flatMap(completeStepInAtom(stepId)),
        science = science.map(completeStepInAtom(stepId)).flattenOption
      )

    def resetAcquisition(original: Option[Atom[?]]): SequenceState =
      copy(acquisition = original)

    /** The steps still to execute, as the remaining-steps read reports them. */
    def remainingSteps: List[RemainingStepSubquery.Data] =
      (acquisition.toList ++ science)
        .flatMap(_.steps.toList)
        .map: step =>
          RemainingStepSubquery.Data(
            step.stepConfig,
            step.observeClass,
            RemainingStepSubquery.Data.Estimate(step.estimate.total)
          )

  /** How the test ODB answers the remaining-steps read of an observation. */
  enum RemainingStepsMode:
    case FromState, Failing
    case Overridden(steps: OdbProxy.RemainingSteps)

  /** An ODB read made by the engine. */
  enum OdbRead derives Eq:
    case RemainingSteps(obsId: Observation.Id)
    case Step(obsId: Observation.Id)

  case class InstrumentState(
    obsId:     Observation.Id,
    staticCfg: Any,
    sequence:  SequenceState
  )

  extension (sequences: List[(Instrument, InstrumentState)])
    def sequenceForObs(obsId: Observation.Id): Option[(Instrument, SequenceState, Any)] =
      sequences.find(_._2.obsId === obsId).map { case (inst, state) =>
        (inst, state.sequence, state.staticCfg)
      }

    def updateObs(
      obsId: Observation.Id
    )(f: SequenceState => SequenceState): List[(Instrument, InstrumentState)] =
      sequences.map:
        case (inst, state) if state.obsId === obsId =>
          (inst, state.copy(sequence = f(state.sequence)))
        case other                                  => other

  case class State(
    sequences:  List[(Instrument, InstrumentState)],
    out:        List[OdbEvent],
    reads:      List[OdbRead] = Nil,
    readLimits: List[(Observation.Id, NonNegInt)] = Nil
  ):
    def updateObs(obsId: Observation.Id)(f: SequenceState => SequenceState): State =
      copy(sequences = sequences.updateObs(obsId)(f))

  private def buildInstrumentExecutionSequence(
    i:              Instrument,
    nextAtom:       Atom[?],
    possibleFuture: List[Atom[?]],
    hasMore:        Boolean
  ): ExecutionSequence[?] =
    i match
      case Instrument.GmosNorth  =>
        ExecutionSequence[gmos.DynamicConfig.GmosNorth](
          nextAtom.asInstanceOf[Atom[gmos.DynamicConfig.GmosNorth]],
          possibleFuture.asInstanceOf[List[Atom[gmos.DynamicConfig.GmosNorth]]],
          hasMore
        )
      case Instrument.GmosSouth  =>
        ExecutionSequence[gmos.DynamicConfig.GmosSouth](
          nextAtom.asInstanceOf[Atom[gmos.DynamicConfig.GmosSouth]],
          possibleFuture.asInstanceOf[List[Atom[gmos.DynamicConfig.GmosSouth]]],
          hasMore
        )
      case Instrument.Flamingos2 =>
        ExecutionSequence[Flamingos2DynamicConfig](
          nextAtom.asInstanceOf[Atom[Flamingos2DynamicConfig]],
          possibleFuture.asInstanceOf[List[Atom[Flamingos2DynamicConfig]]],
          hasMore
        )
      case Instrument.Igrins2    =>
        ExecutionSequence[Igrins2DynamicConfig](
          nextAtom.asInstanceOf[Atom[Igrins2DynamicConfig]],
          possibleFuture.asInstanceOf[List[Atom[Igrins2DynamicConfig]]],
          hasMore
        )
      case i                     => sys.error(s"Unexpected instrument $i")

  def buildExecutionConfig(
    i:           Instrument,
    static:      Any,
    acquisition: Option[ExecutionSequence[?]],
    science:     Option[ExecutionSequence[?]]
  ): InstrumentExecutionConfig =
    i match
      case Instrument.GmosNorth  =>
        InstrumentExecutionConfig.GmosNorth(
          ExecutionConfig(
            static.asInstanceOf[gmos.StaticConfig.GmosNorth],
            acquisition.asInstanceOf[Option[ExecutionSequence[gmos.DynamicConfig.GmosNorth]]],
            science.asInstanceOf[Option[ExecutionSequence[gmos.DynamicConfig.GmosNorth]]]
          )
        )
      case Instrument.GmosSouth  =>
        InstrumentExecutionConfig.GmosSouth(
          ExecutionConfig(
            static.asInstanceOf[gmos.StaticConfig.GmosSouth],
            acquisition.asInstanceOf[Option[ExecutionSequence[gmos.DynamicConfig.GmosSouth]]],
            science.asInstanceOf[Option[ExecutionSequence[gmos.DynamicConfig.GmosSouth]]]
          )
        )
      case Instrument.Flamingos2 =>
        InstrumentExecutionConfig.Flamingos2(
          ExecutionConfig(
            static.asInstanceOf[Flamingos2StaticConfig],
            acquisition.asInstanceOf[Option[ExecutionSequence[Flamingos2DynamicConfig]]],
            science.asInstanceOf[Option[ExecutionSequence[Flamingos2DynamicConfig]]]
          )
        )
      case Instrument.Igrins2    =>
        InstrumentExecutionConfig.Igrins2(
          ExecutionConfig(
            static.asInstanceOf[Igrins2StaticConfig],
            acquisition.asInstanceOf[Option[ExecutionSequence[Igrins2DynamicConfig]]],
            science.asInstanceOf[Option[ExecutionSequence[Igrins2DynamicConfig]]]
          )
        )
      case i                     => sys.error(s"Unexpected instrument $i")

  def buildGmosNorth[F[_]: Async](
    obsId:                   Observation.Id,
    staticCfg:               gmos.StaticConfig.GmosNorth,
    acquisition:             Option[Atom[gmos.DynamicConfig.GmosNorth]],
    science:                 List[Atom[gmos.DynamicConfig.GmosNorth]] = List.empty,
    obsData:                 Option[ODBObservation] = None,
    updateStartObserve:      SequenceState => SequenceState = identity,
    resetAcquisitionFailure: Option[Throwable] = None,
    stepStopDelay:           FiniteDuration = Duration.Zero
  ): F[TestOdbProxy[F]] =
    build(
      Map(
        Instrument.GmosNorth -> InstrumentState(
          obsId,
          staticCfg,
          SequenceState(acquisition, science)
        )
      ),
      obsData,
      _.updateObs(obsId)(updateStartObserve),
      resetAcquisitionFailure,
      stepStopDelay = stepStopDelay
    )

  def build[F[_]: Async](
    sequences:               Map[Instrument, InstrumentState],
    obsData:                 Option[ODBObservation] = None,
    updateStartObserve:      State => State = identity,
    resetAcquisitionFailure: Option[Throwable] = None, // When set, `resetAcquisition` fails with it
    remainingStepsModes:     Map[Observation.Id, RemainingStepsMode] = Map.empty,
    stepStopDelay:           FiniteDuration = Duration.Zero
  ): F[TestOdbProxy[F]] =
    buildMulti(
      sequences.toList,
      obsData,
      updateStartObserve,
      resetAcquisitionFailure,
      remainingStepsModes = remainingStepsModes,
      stepStopDelay = stepStopDelay
    )

  /**
   * Like `build`, but several observations may share an instrument, and `calibrationRoles` gives
   * the role `read` reports for each observation.
   */
  def buildMulti[F[_]: Async](
    sequences:               List[(Instrument, InstrumentState)],
    obsData:                 Option[ODBObservation] = None,
    updateStartObserve:      State => State = identity,
    resetAcquisitionFailure: Option[Throwable] = None,
    calibrationRoles:        Map[Observation.Id, CalibrationRole] = Map.empty,
    remainingStepsModes:     Map[Observation.Id, RemainingStepsMode] = Map.empty,
    observingModes:          Map[Observation.Id, Option[BasicConfiguration]] = Map.empty,
    stepStopDelay:           FiniteDuration = Duration.Zero
  ): F[TestOdbProxy[F]] =
    Ref
      .of[F, State](State(sequences, List.empty))
      .map(rf =>
        new TestOdbProxy[F] {
          private def addEvent(ev: OdbEvent): F[Unit] =
            rf.modify(s => (s.focus(_.out).modify(_.appended(ev)), ()))

          override def resetAcquisition(obsId: Observation.Id): F[Unit] =
            resetAcquisitionFailure.fold(
              rf.update:
                _.updateObs(obsId):
                  _.resetAcquisition(sequences.sequenceForObs(obsId).flatMap(_._2.acquisition))
              >> addEvent(ResetAcquisition(obsId))
            )(Async[F].raiseError)

          override def readQueueObservation(obsId: Observation.Id): F[OdbQueueObservation] =
            rf.get.map: s =>
              val (instrument: Instrument, _, _) =
                s.sequences
                  .sequenceForObs(obsId)
                  .getOrElse(sys.error(s"Observation $obsId not found in test ODB state"))
              val role: Option[CalibrationRole]  = calibrationRoles.get(obsId)
              OdbQueueObservation(
                role,
                observingModes.getOrElse(
                  obsId,
                  role.as(BasicConfiguration.DaytimeCalibration(instrument))
                )
              )

          override def read(obsId: Observation.Id, futureLimit: NonNegInt): F[OdbObservationData] =
            rf.updateAndGet(s => s.copy(readLimits = s.readLimits :+ (obsId -> futureLimit)))
              .map { s =>
                val (i: Instrument, st: SequenceState, staticCfg) =
                  s.sequences
                    .sequenceForObs(obsId)
                    .getOrElse(sys.error(s"Observation $obsId not found in test ODB state"))
                val sciAtom: Option[Atom[?]]                      = st.science.headOption
                val sciTail: List[Atom[?]]                        =
                  st.science match
                    case head :: tail => tail
                    case Nil          => Nil
                val t                                             = Timestamp.fromInstantTruncatedAndBounded(Instant.ofEpochSecond(31816800))

                OdbObservationData(
                  obsData.getOrElse(
                    ODBObservation(
                      obsId,
                      title = "Test Observation".refined,
                      t.some,
                      Data.Observation.Program(
                        Program.Id(PosLong.unsafeFrom(1)),
                        ProgramType.Science,
                        None,
                        ODBObservation.Program.Goa(NonNegInt.unsafeFrom(0)),
                        List.empty
                      ),
                      TestCommon.defaultTargetEnvironment.some,
                      ConstraintSet(
                        ImageQuality.Preset.TwoPointZero,
                        CloudExtinction.Preset.TwoPointZero,
                        SkyBackground.Bright,
                        WaterVapor.Wet,
                        ElevationRange.ByAirMass.Default
                      ),
                      ODBObservation.SchedulingConstraints(List.empty),
                      calibrationRoles.get(obsId)
                    )
                  ),
                  buildExecutionConfig(
                    i,
                    staticCfg,
                    st.acquisition.map(buildInstrumentExecutionSequence(i, _, List.empty, false)),
                    sciAtom
                      .map(buildInstrumentExecutionSequence(i, _, sciTail, false))
                  )
                )
              }

          override def readExecutionConfig(
            obsId:       Observation.Id,
            instrument:  Instrument,
            futureLimit: NonNegInt
          ): F[InstrumentExecutionConfig] =
            rf.update(s => s.copy(reads = s.reads :+ OdbRead.Step(obsId))) >>
              read(obsId).map(_.executionConfig)

          override def readRemainingSteps(
            obsId:      Observation.Id,
            instrument: Instrument
          ): F[OdbProxy.RemainingSteps] =
            rf.updateAndGet(s => s.copy(reads = s.reads :+ OdbRead.RemainingSteps(obsId)))
              .flatMap: s =>
                remainingStepsModes.getOrElse(obsId, RemainingStepsMode.FromState) match
                  case RemainingStepsMode.Failing           =>
                    Async[F].raiseError(new RuntimeException("The ODB is down"))
                  case RemainingStepsMode.Overridden(steps) => steps.pure[F]
                  case RemainingStepsMode.FromState         =>
                    val (i: Instrument, st: SequenceState, staticCfg: Any) =
                      s.sequences
                        .sequenceForObs(obsId)
                        .getOrElse(sys.error(s"Observation $obsId not found in test ODB state"))
                    val isNodAndShuffle: Boolean                           =
                      i match
                        case Instrument.GmosNorth =>
                          staticCfg
                            .asInstanceOf[gmos.StaticConfig.GmosNorth]
                            .nodAndShuffle
                            .isDefined
                        case Instrument.GmosSouth =>
                          staticCfg
                            .asInstanceOf[gmos.StaticConfig.GmosSouth]
                            .nodAndShuffle
                            .isDefined
                        case _                    => false
                    OdbProxy
                      .RemainingSteps(isNodAndShuffle,
                                      st.remainingSteps,
                                      calibrationRoles.get(obsId)
                      )
                      .pure[F]

          override def visitStart(obsId: Observation.Id): F[Unit] = addEvent(
            VisitStart(obsId)
          )

          override def sequenceStart(obsId: Observation.Id): F[Unit] =
            addEvent(SequenceStart(obsId))

          override def stepStartStep[D](obsId: Observation.Id, stepId: Step.Id): F[Unit] =
            addEvent(StepStartStep(obsId))

          override def stepStartConfigure(obsId: Observation.Id, stepId: Step.Id): F[Unit] =
            addEvent(StepStartConfigure(obsId))

          override def stepEndConfigure(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            addEvent(StepEndConfigure(obsId)).as(true)

          override def stepStartObserve(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            addEvent(StepStartObserve(obsId)).as(true)

          override def datasetStartExposure(
            obsId:  Observation.Id,
            stepId: Step.Id,
            fileId: ImageFileId
          ): F[Dataset] =
            addEvent(DatasetStartExposure(obsId, fileId)) *> Dataset(
              lucuma.core.model.sequence.Dataset
                .Id(PosLong.unsafeFrom(scala.util.Random.between(1L, Long.MaxValue))),
              None
            ).pure[F]

          override def datasetEndExposure(obsId: Observation.Id, fileId: ImageFileId): F[Boolean] =
            addEvent(DatasetEndExposure(obsId, fileId)).as(true)

          override def datasetStartReadout(obsId: Observation.Id, fileId: ImageFileId): F[Boolean] =
            addEvent(DatasetStartReadout(obsId, fileId)).as(true)

          override def datasetEndReadout(obsId: Observation.Id, fileId: ImageFileId): F[Boolean] =
            addEvent(DatasetEndReadout(obsId, fileId)).as(true)

          override def datasetStartWrite(obsId: Observation.Id, fileId: ImageFileId): F[Boolean] =
            addEvent(DatasetStartWrite(obsId, fileId)).as(true)

          override def datasetEndWrite(obsId: Observation.Id, fileId: ImageFileId): F[Boolean] =
            addEvent(DatasetEndWrite(obsId, fileId)).as(true)

          override def datasetAbort(obsId: Observation.Id, fileId: ImageFileId): F[Unit] =
            addEvent(DatasetAbort(obsId, fileId))

          override def stepContinue(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            addEvent(StepContinue(obsId)).as(true)

          override def stepPause(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            addEvent(StepPause(obsId)).as(true)

          override def stepEndObserve(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            addEvent(StepEndObserve(obsId)).as(true)

          override def stepEndStep(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            rf.update { s =>
              // This is a hook to let a test caller modify the sequence at the end of a step
              updateStartObserve(s).updateObs(obsId)(_.completeStep(stepId))
            } >> addEvent(StepEndStep(obsId))
              .as(true)

          override def stepAbort(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            addEvent(StepAbort(obsId)).as(true)

          override def stepStop(obsId: Observation.Id, stepId: Step.Id): F[Boolean] =
            Async[F].sleep(stepStopDelay) *> addEvent(StepStop(obsId)).as(true)

          override def obsContinue(obsId: Observation.Id): F[Boolean] =
            addEvent(ObsContinue(obsId)).as(true)

          override def obsPause(obsId: Observation.Id): F[Boolean] =
            addEvent(ObsPause(obsId)).as(true)

          override def obsStop(obsId: Observation.Id): F[Boolean] =
            addEvent(ObsStop(obsId)).as(true)

          override def outCapture: F[List[OdbEvent]] = rf.get.map(_.out)

          override def readLog: F[List[OdbRead]] = rf.get.map(_.reads)

          override def readLimits: F[List[(Observation.Id, NonNegInt)]] =
            rf.get.map(_.readLimits)

          override def getCurrentRecordedIds: F[ObsRecordedIds] = ObsRecordedIds.Empty.pure[F]

          override def flushEvents(obsId: Observation.Id): F[Unit] = Async[F].unit
        }
      )

  sealed trait OdbEvent
  case class ResetAcquisition(obsId: Observation.Id)                          extends OdbEvent
  case class VisitStart[S](obsId: Observation.Id)                             extends OdbEvent
  case class SequenceStart(obsId: Observation.Id)                             extends OdbEvent
  case class StepStartStep[D](obsId: Observation.Id)                          extends OdbEvent
  case class StepStartConfigure(obsId: Observation.Id)                        extends OdbEvent
  case class StepEndConfigure(obsId: Observation.Id)                          extends OdbEvent
  case class StepStartObserve(obsId: Observation.Id)                          extends OdbEvent
  case class DatasetStartExposure(obsId: Observation.Id, fileId: ImageFileId) extends OdbEvent
  case class DatasetEndExposure(obsId: Observation.Id, fileId: ImageFileId)   extends OdbEvent
  case class DatasetStartReadout(obsId: Observation.Id, fileId: ImageFileId)  extends OdbEvent
  case class DatasetEndReadout(obsId: Observation.Id, fileId: ImageFileId)    extends OdbEvent
  case class DatasetStartWrite(obsId: Observation.Id, fileId: ImageFileId)    extends OdbEvent
  case class DatasetEndWrite(obsId: Observation.Id, fileId: ImageFileId)      extends OdbEvent
  case class DatasetAbort(obsId: Observation.Id, fileId: ImageFileId)         extends OdbEvent
  case class StepContinue(obsId: Observation.Id)                              extends OdbEvent
  case class StepPause(obsId: Observation.Id)                                 extends OdbEvent
  case class StepEndObserve(obsId: Observation.Id)                            extends OdbEvent
  case class StepEndStep(obsId: Observation.Id)                               extends OdbEvent
  case class StepAbort(obsId: Observation.Id)                                 extends OdbEvent
  case class StepStop(obsId: Observation.Id)                                  extends OdbEvent
  case class ObsContinue(obsId: Observation.Id)                               extends OdbEvent
  case class ObsPause(obsId: Observation.Id)                                  extends OdbEvent
  case class ObsStop(obsId: Observation.Id)                                   extends OdbEvent
}
