// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import cats.data.NonEmptyList
import cats.effect.Async
import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all.*
import coulomb.integrations.cats.all.given
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosLong
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.ImageQuality
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.ExecutionConfig
import lucuma.core.model.sequence.ExecutionSequence
import lucuma.core.model.sequence.InstrumentExecutionConfig
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.refined.auto.*
import lucuma.core.refined.given
import lucuma.core.util.Timestamp
import lucuma.schemas.ObservationDB
import observe.common.ObsQueriesGql.ObsQuery.Data.Observation as ODBObservation
import observe.common.ObsQueriesGql.ObsQuery.Data.Observation.TargetEnvironment.BasePosition
import observe.common.ObsQueriesGql.ObsQuery.Data.Observation.TargetEnvironment.BlindOffsetTarget
import observe.common.ObsQueriesGql.ObsQuery.Data.Observation.TargetEnvironment.FirstScienceTarget
import observe.common.test.*
import observe.model
import observe.model.ClientId
import observe.model.CurrentConditions
import observe.model.Notification
import observe.model.Observer
import observe.model.Operator
import observe.model.SequenceStatus
import observe.model.UserPrompt
import observe.model.config.ObserveEngineConfiguration
import observe.model.enums.ObservatorySubsystem.Gcal
import observe.model.enums.ObservatorySubsystem.Tcs
import observe.model.enums.RunOverride
import observe.model.enums.SubsystemControlMode
import observe.server.SeqEvent.RequestConfirmation
import observe.server.engine.Breakpoints
import observe.server.engine.DummyExecutionZipper
import observe.server.engine.DummyStepGen
import observe.server.engine.EngineEvent
import observe.server.engine.EngineEvent.SequenceComplete
import observe.server.engine.EngineHandle
import observe.server.engine.Event
import observe.server.engine.EventResult
import observe.server.engine.EventResult.EngineUpdate
import observe.server.engine.EventResult.Outcome
import observe.server.engine.LoadedStep
import observe.server.engine.SequenceState
import observe.server.engine.user
import observe.server.odb.OdbObservationData
import observe.server.odb.TestOdbProxy
import observe.server.tcs.DummyTargetKeywordsReader
import observe.server.tcs.DummyTcsKeywordsReader
import observe.server.tcs.TargetKeywordsReader

import java.time.Instant
import java.util.UUID

class ObserveEngineSuite extends TestCommon {

  import TestCommon.*

  private val clientId: model.ClientId.Type = ClientId(UUID.randomUUID())
  private val observer: Observer            = Observer("Joe".refined)
  private val operator: Operator            = Operator("Joe".refined)

  private case class EngineObserver[F[_]: Async](
    oe:           ObserveEngine[F],
    initialState: EngineState[F] = EngineState.default[F]
  ) {
    private val state: Ref[F, EngineState[F]] = Ref.unsafe(initialState)

    def executeAndWait(
      f:     ObserveEngine[F] => F[Unit],
      until: PartialFunction[(EventResult, EngineState[F]), Boolean],
      tap:   PartialFunction[(EventResult, EngineState[F]), F[Unit]] = PartialFunction.empty
    ): F[(EventResult, EngineState[F])] =
      for
        _  <- f(oe)
        s  <- state.get
        r  <- oe.eventResultStream(s)
                //  .evalTap(r => cats.effect.Sync[F].delay(println(s"**** ${r._1}"))) // Uncomment for debugging
                .evalTap((r, s) => tap.lift((r, s)).getOrElse(Async[F].unit))
                .takeThrough(r => !until.lift(r).getOrElse(false))
                .compile
                .last
        ret = r.get
        _  <- state.set(ret._2)
      yield ret

    def executeAndWaitResult(
      f:     ObserveEngine[F] => F[Unit],
      until: PartialFunction[EventResult, Boolean],
      tap:   PartialFunction[(EventResult, EngineState[F]), F[Unit]] = PartialFunction.empty
    ): F[EngineState[F]] =
      executeAndWait(f, r => until.lift(r._1).getOrElse(false), tap).map(_._2)

    def executeAndWaitState(
      f:     ObserveEngine[F] => F[Unit],
      until: PartialFunction[EngineState[F], Boolean],
      tap:   PartialFunction[(EventResult, EngineState[F]), F[Unit]] = PartialFunction.empty
    ): F[EngineState[F]] =
      executeAndWait(f, r => until.lift(r._2).getOrElse(false), tap).map(_._2)
  }

  val reqConditions = ConstraintSet(
    ImageQuality.Preset.PointThree,
    CloudExtinction.Preset.PointFive,
    SkyBackground.Dark,
    WaterVapor.Median,
    ElevationRange.ByHourAngle.Default
  )

  val defaultObs = ODBObservation(
    id = seqObsId1,
    title = "Test Observation".refined,
    Timestamp.fromInstantTruncatedAndBounded(Instant.ofEpochSecond(31816800)).some,
    ODBObservation.Program(
      Program.Id(PosLong.unsafeFrom(123)),
      ProgramType.Science,
      None,
      ODBObservation.Program.Goa(NonNegInt.unsafeFrom(0)),
      List.empty
    ),
    defaultTargetEnvironment
      .copy(
        firstScienceTarget = Some(FirstScienceTarget(Target.Id.fromLong(1).get, "proof".refined))
      )
      .some,
    reqConditions,
    ODBObservation.SchedulingConstraints(List.empty)
  )

  test("ObserveEngine setOperator should set operator's name") {
    val s0 = EngineState.default[IO]
    (for {
      oe <- observeEngine
      sf <- advanceN(oe, s0, oe.setOperator(user, operator), 1)
    } yield sf.flatMap(EngineState.operator.get).exists { op =>
      op === operator
    }).assert
  }

  test("ObserveEngine setImageQuality should set Image Quality condition") {
    val iq = ImageQuality.Preset.PointEight.toImageQuality
    val s0 = EngineState.default[IO]

    (for {
      oe <- observeEngine
      sf <- advanceN(oe, s0, oe.setImageQuality(iq, user, clientId), 1)
    } yield sf.flatMap(EngineState.conditions.andThen(CurrentConditions.iq).get).exists { op =>
      op === iq
    }).assert

  }

  test("ObserveEngine setWaterVapor should set Water Vapor condition") {
    val wv = WaterVapor.VeryDry
    val s0 = EngineState.default[IO]
    (for {
      oe <- observeEngine
      sf <- advanceN(oe, s0, oe.setWaterVapor(wv, user, clientId), 1)
    } yield sf.flatMap(EngineState.conditions.andThen(CurrentConditions.wv).get).exists { op =>
      op === wv
    }).assert
  }

  test("ObserveEngine setCloudExtinction should set Cloud Extinction condition") {
    val ce = CloudExtinction.Preset.TwoPointZero.toCloudExtinction
    val s0 = EngineState.default[IO]
    (for {
      oe <- observeEngine
      sf <- advanceN(oe, s0, oe.setCloudExtinction(ce, user, clientId), 1)
    } yield sf.flatMap(EngineState.conditions.andThen(CurrentConditions.ce).get).exists { op =>
      op === ce
    }).assert
  }

  test("ObserveEngine setSkyBackground should set Sky Background condition") {
    val sb = SkyBackground.Bright
    val s0 = EngineState.default[IO]
    (for {
      oe <- observeEngine
      sf <- advanceN(oe, s0, oe.setSkyBackground(sb, user, clientId), 1)
    } yield sf.flatMap(EngineState.conditions.andThen(CurrentConditions.sb).get).exists { op =>
      op === sb
    }).assert
  }

  test("ObserveEngine setObserver should set observer's name") {
    val s0 = loadDefaultSequence(seqObsId1)
      .apply(EngineState.default[IO])
    (for {
      oe <- observeEngine
      sf <-
        advanceN(oe, s0, oe.setObserver(seqObsId1, user, observer), 1)
    } yield sf
      .flatMap(EngineState.atSequence(seqObsId1).getOption)
      .flatMap(_.observer)
      .exists { op =>
        op === observer
      }).assert
  }

  test("ObserveEngine loadSequence on an already loaded observation should set the new observer") {
    val reloader: Observer = Observer("Jane".refined)

    def load(eo: EngineObserver[IO], by: Observer): IO[EngineState[IO]] =
      eo.executeAndWaitResult(
        _.loadSequence(Instrument.GmosNorth, seqObsId1, by, user, clientId),
        { case EventResult.UserCommandResponse(_, _, Some(SeqEvent.LoadSequence(_, _))) => true }
      )

    def observerOf(st: EngineState[IO]): Option[Observer] =
      EngineState.atSequence[IO](seqObsId1).getOption(st).flatMap(_.observer)

    for {
      odb                <-
        TestOdbProxy.build[IO](
          Map(
            Instrument.GmosNorth -> TestOdbProxy.InstrumentState(
              seqObsId1,
              staticCfg1,
              TestOdbProxy.SequenceState(none, List.empty)
            )
          )
        )
      (_, observeEngine) <- bothEngines(defaultServices.map(_.copy(odb = odb)))
      eo                  = EngineObserver(observeEngine)
      loaded             <- load(eo, observer)
      reloaded           <- load(eo, reloader)
    } yield {
      assertEquals(observerOf(loaded), observer.some)
      assertEquals(observerOf(reloaded), reloader.some)
    }
  }

  test("ObserveEngine loadSequence should refuse an observation of a system program"):
    val systemObs =
      defaultObs.copy(program = defaultObs.program.copy(programType = ProgramType.System))

    for {
      odb                <-
        TestOdbProxy.build[IO](
          Map(
            Instrument.GmosNorth -> TestOdbProxy.InstrumentState(
              seqObsId1,
              staticCfg1,
              TestOdbProxy.SequenceState(none, List.empty)
            )
          ),
          systemObs.some
        )
      (_, observeEngine) <- bothEngines(defaultServices.map(_.copy(odb = odb)))
      st                 <-
        EngineObserver(observeEngine).executeAndWaitResult(
          _.loadSequence(Instrument.GmosNorth, seqObsId1, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.NotifyUser(Notification.LoadingFailed(_, _), _))
                ) =>
              true
          }
        )
    } yield assert(EngineState.atSequence[IO](seqObsId1).getOption(st).isEmpty)

  test("ObserveEngine should not run 2nd sequence because it's using the same subsystem") {
    for {
      odb                  <-
        TestOdbProxy.build[IO](
          Map(
            Instrument.GmosSouth -> TestOdbProxy.InstrumentState(
              seqObsId2,
              staticCfg2,
              TestOdbProxy.SequenceState(none, List.empty)
            ),
            Instrument.GmosNorth -> TestOdbProxy.InstrumentState(
              seqObsId1,
              staticCfg1,
              TestOdbProxy.SequenceState(
                Atom( // We need a step for checks to run
                  atomId1,
                  none,
                  NonEmptyList.one:
                    Step[DynamicConfig.GmosNorth](
                      stepId(1),
                      dynamicCfg1,
                      stepCfg1,
                      telescopeCfg1,
                      StepEstimate.Zero,
                      ObserveClass.Science,
                      Breakpoint.Disabled
                    )
                ).some,
                List.empty
              )
            )
          )
        )
      (eng, observeEngine) <- bothEngines(defaultServices.map(_.copy(odb = odb)))
      eo                    = EngineObserver(observeEngine)
      _                    <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosNorth, seqObsId1, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId1, clientId))
                ) =>
              true
          }
        )
      _                    <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosSouth, seqObsId2, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId2, clientId))
                ) =>
              true
          }
        )
      _                    <-
        eng.offer:
          Event.modifyState[IO]:
            EngineHandle
              .modifySequenceState[IO](seqObsId2):
                SequenceState.status.replace(SequenceStatus.Running.Init) >>>
                  SequenceState.loadedStep.replace:
                    LoadedStep(DummyStepGen, DummyExecutionZipper).some
              .as(SeqEvent.NullSeqEvent)
      res                  <-
        eo.executeAndWait(
          _.startSequence(seqObsId1, user, observer, clientId, RunOverride.Default),
          {
            case (EventResult.UserCommandResponse(
                    _,
                    Outcome.Ok,
                    Some(SeqEvent.Busy(seqObsId1, clientId, _, _))
                  ),
                  state
                ) => // Loaded step should have been cleared
              state.selected.gmosNorth.exists(_.loadedStep.isEmpty)
            case (EngineUpdate(SequenceComplete(seqObsId1), Outcome.Ok), _) => true
          }
        )
    } yield res._1 match {
      case EngineUpdate(SequenceComplete(_), Outcome.Ok) =>
        fail("Sequence completed when it should not have even started.")
      case _                                             => ()
    }
  }

  test("ObserveEngine should run 2nd sequence when there are no shared subsystems") {
    for {
      odb                  <-
        TestOdbProxy.build[IO](
          Map(
            Instrument.GmosSouth -> TestOdbProxy.InstrumentState(
              seqObsId2,
              staticCfg2,
              TestOdbProxy.SequenceState(none, List.empty)
            ),
            Instrument.GmosNorth -> TestOdbProxy.InstrumentState(
              seqObsId1,
              staticCfg1,
              TestOdbProxy.SequenceState(
                Atom( // We need a step for checks to run
                  atomId1,
                  none,
                  NonEmptyList.one:
                    Step[DynamicConfig.GmosNorth](
                      stepId(1),
                      dynamicCfg1,
                      stepCfg1,
                      telescopeCfg1,
                      StepEstimate.Zero,
                      ObserveClass.Science,
                      Breakpoint.Disabled
                    )
                ).some,
                List.empty
              )
            )
          )
        )
      (eng, observeEngine) <- bothEngines(defaultServices.map(_.copy(odb = odb)))
      eo                    = EngineObserver(observeEngine)
      _                    <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosNorth, seqObsId1, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId1, clientId))
                ) =>
              true
          }
        )
      _                    <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosSouth, seqObsId2, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId2, clientId))
                ) =>
              true
          }
        )
      _                    <-
        eng.offer:
          Event.modifyState[IO]:
            EngineHandle
              .modifySequenceState[IO](seqObsId2):
                SequenceState.status.replace(SequenceStatus.Running.Init) >>>
                  SequenceState.loadedStep.replace:
                    LoadedStep(
                      DummyStepGen.copy(subsystems = Set(Instrument.GmosSouth)),
                      DummyExecutionZipper
                    ).some
              .as(SeqEvent.NullSeqEvent)
      _                    <-
        eo.executeAndWaitResult(
          _.startSequence(seqObsId1, user, observer, clientId, RunOverride.Default),
          {
            case EventResult.UserCommandResponse(
                  _,
                  Outcome.Ok,
                  Some(SeqEvent.AcquisitionCompleted(seqObsId1))
                ) =>
              true
          }
        )
    } yield () // If the test completes, it's correct.
  }

  test("ObserveEngine configureSubsystem should run a system configuration") {
    val s0 = loadSequenceWithSubsystems(
      seqObsId1,
      Set(Instrument.GmosNorth, Tcs),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    )
      .apply(EngineState.default[IO])

    val acquisitionStep = NonEmptyList.one:
      Step[DynamicConfig.GmosNorth](
        stepId(1),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      )

    val obsData = s0.selected.gmosNorth.map(_.observation)

    val acqAtom = Atom[DynamicConfig.GmosNorth](atomId1, none, acquisitionStep)

    (for {
      odb <-
        TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, acqAtom.some, List.empty, obsData)
      oe  <- observeEngineWithODB(odb)
      sf  <- advanceN(
               oe,
               s0,
               oe.configureSubsystem(
                 seqObsId1,
                 observer,
                 user,
                 stepId(1),
                 Tcs,
                 clientId
               ),
               2
             )
    } yield sf
      .flatMap(EngineState.atSequence(seqObsId1).getOption)
      .flatMap(s => s.configActionCoord(stepId(1), Tcs).map(s.seq.getSingleState))
      .exists(_.started)).assert
  }

  test("ObserveEngine configureSubsystem for a science step should not switch the sequence type") {
    val s0 = (loadSequenceWithSubsystems(
      seqObsId1,
      Set(Instrument.GmosNorth, Tcs),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState
        .sequenceStateAt[IO](seqObsId1)
        .modify(_.copy(currentSequenceType = SequenceType.Acquisition)))
      .apply(EngineState.default[IO])

    def step(idx: Int): Step[DynamicConfig.GmosNorth] =
      Step[DynamicConfig.GmosNorth](
        stepId(idx),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      )

    val obsData = s0.selected.gmosNorth.map(_.observation)

    (for {
      acqAtomId <- IO.randomUUID.map(Atom.Id.fromUuid)
      sciAtomId <- IO.randomUUID.map(Atom.Id.fromUuid)
      odb       <- TestOdbProxy.buildGmosNorth[IO](
                     seqObsId1,
                     staticCfg1,
                     Atom[DynamicConfig.GmosNorth](acqAtomId, none, NonEmptyList.one(step(1))).some,
                     List(Atom[DynamicConfig.GmosNorth](sciAtomId, none, NonEmptyList.one(step(2)))),
                     obsData
                   )
      oe        <- observeEngineWithODB(odb)
      sf        <- advanceN(
                     oe,
                     s0,
                     oe.configureSubsystem(seqObsId1, observer, user, stepId(2), Tcs, clientId),
                     2
                   )
    } yield {
      val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      // The science step is loaded so its configuration can run...
      assertEquals(seq.flatMap(_.seq.loadedStep.map(_.id)), stepId(2).some)
      assert(
        seq
          .flatMap(s => s.configActionCoord(stepId(2), Tcs).map(s.seq.getSingleState))
          .exists(_.started)
      )
      // ...but the sequence is still in acquisition, so the pending acquisition stays visible.
      assertEquals(seq.map(_.seq.currentSequenceType), SequenceType.Acquisition.some)
    }).assert
  }

  private def acquisitionCommandState(
    seqType:       SequenceType,
    status:        SequenceStatus,
    loadedStepIdx: Option[Int] = 1.some
  ): EngineState[IO] =
    (loadSequence(
      seqObsId1,
      loadedStepIdx.map(stepGenWithSubsystems(_, Set(Instrument.GmosNorth, Tcs))),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState
        .sequenceStateAt[IO](seqObsId1)
        .modify(
          _.copy(
            currentSequenceType = seqType,
            status = status,
            // Toggled in Observe: science step 4 enabled (disabled in the ODB) and science step 2
            // disabled (enabled in the ODB). The ODB never learns about these.
            breakpoints = Breakpoints(Set(stepId(4)))
          )
        ))
      .apply(EngineState.default[IO])

  private def acquisitionCommandStep(
    idx:        Int,
    obsClass:   ObserveClass,
    breakpoint: Breakpoint = Breakpoint.Disabled
  ): Step[DynamicConfig.GmosNorth] =
    Step[DynamicConfig.GmosNorth](
      stepId(idx),
      dynamicCfg1,
      stepCfg1,
      telescopeCfg1,
      StepEstimate.Zero,
      obsClass,
      breakpoint
    )

  private def acquisitionCommandAtom(
    steps: NonEmptyList[Step[DynamicConfig.GmosNorth]]
  ): IO[Atom[DynamicConfig.GmosNorth]] =
    IO.randomUUID.map: uuid =>
      Atom[DynamicConfig.GmosNorth](Atom.Id.fromUuid(uuid), none, steps)

  /**
   * Runs `command` on an engine whose ODB has the acquisition steps 1 and 3 (the latter with a
   * breakpoint) and the science step 2 (acquisition and science may be omitted), returning the
   * final engine state and the ODB events.
   */
  private def runAcquisitionCommand(
    s0:                      EngineState[IO],
    command:                 ObserveEngine[IO] => IO[Unit],
    withAcquisition:         Boolean = true,
    withScience:             Boolean = true,
    resetAcquisitionFailure: Option[Throwable] = None
  ): IO[(Option[EngineState[IO]], List[TestOdbProxy.OdbEvent])] =
    for
      acqAtom <- acquisitionCommandAtom(
                   NonEmptyList.of(
                     acquisitionCommandStep(1, ObserveClass.Acquisition),
                     acquisitionCommandStep(3, ObserveClass.Acquisition, Breakpoint.Enabled)
                   )
                 )
      sciAtom <- acquisitionCommandAtom(
                   NonEmptyList.of(
                     acquisitionCommandStep(2, ObserveClass.Science, Breakpoint.Enabled),
                     acquisitionCommandStep(4, ObserveClass.Science)
                   )
                 )
      odb     <- TestOdbProxy.buildGmosNorth[IO](
                   seqObsId1,
                   staticCfg1,
                   acqAtom.some.filter(_ => withAcquisition),
                   List(sciAtom).filter(_ => withScience),
                   s0.selected.gmosNorth.map(_.observation),
                   resetAcquisitionFailure = resetAcquisitionFailure
                 )
      oe      <- observeEngineWithODB(odb)
      // setObserver and the command itself are two engine events
      sf      <- advanceN(oe, s0, command(oe), 2)
      events  <- odb.outCapture
    yield (sf, events)

  private def loadedStepId(s: Option[EngineState[IO]]): Option[Step.Id] =
    s.flatMap(EngineState.atSequence(seqObsId1).getOption).flatMap(_.seq.loadedStep.map(_.id))

  test("ObserveEngine skipAcquisition loads the first science step while idle") {
    val s0 = acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Idle)
    runAcquisitionCommand(s0, _.skipAcquisition(seqObsId1, user, observer, clientId)).map:
      (sf, _) =>
        val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
        assertEquals(seq.map(_.seq.status), SequenceStatus.Idle.some)
        assertEquals(seq.map(_.seq.currentSequenceType), SequenceType.Science.some)
        assertEquals(loadedStepId(sf), stepId(2).some)
  }

  test("ObserveEngine skipAcquisition does nothing while the sequence is running") {
    val s0 = acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Running.Init)
    runAcquisitionCommand(s0, _.skipAcquisition(seqObsId1, user, observer, clientId)).map:
      (sf, _) =>
        val after = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
        assertEquals(after.map(_.seq.status), SequenceStatus.Running.Init.some)
        assertEquals(after.map(_.seq.currentSequenceType), SequenceType.Acquisition.some)
        assertEquals(loadedStepId(sf), loadedStepId(s0.some))
  }

  test(
    "ObserveEngine skipAcquisition leaves the sequence as it was when there is no science step"
  ) {
    val s0 = acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Idle)
    runAcquisitionCommand(
      s0,
      _.skipAcquisition(seqObsId1, user, observer, clientId),
      withScience = false
    ).map: (sf, _) =>
      val after = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(after.map(_.seq.status), SequenceStatus.Idle.some)
      assertEquals(after.map(_.seq.currentSequenceType), SequenceType.Acquisition.some)
      assertEquals(loadedStepId(sf), loadedStepId(s0.some))
  }

  test(
    "ObserveEngine resetAcquisition resets the ODB acquisition and loads its first step while idle"
  ) {
    val s0 = acquisitionCommandState(SequenceType.Science, SequenceStatus.Idle)
    runAcquisitionCommand(s0, _.resetAcquisition(seqObsId1, user, observer, clientId)).map:
      (sf, events) =>
        val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
        assertEquals(seq.map(_.seq.status), SequenceStatus.Idle.some)
        assertEquals(seq.map(_.seq.currentSequenceType), SequenceType.Acquisition.some)
        assertEquals(loadedStepId(sf), stepId(1).some)
        // The breakpoint of the regenerated (not yet loaded) acquisition step is registered, while
        // the science ones stay as toggled in Observe, whatever the ODB says.
        assertEquals(seq.map(_.seq.breakpoints.value), Set(stepId(3), stepId(4)).some)
        assertEquals(events, List(TestOdbProxy.ResetAcquisition(seqObsId1)))
  }

  test("ObserveEngine resetAcquisition does nothing while the sequence is running") {
    val s0 = acquisitionCommandState(SequenceType.Science, SequenceStatus.Running.Init)
    runAcquisitionCommand(s0, _.resetAcquisition(seqObsId1, user, observer, clientId)).map:
      (sf, events) =>
        val after = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
        assertEquals(after.map(_.seq.status), SequenceStatus.Running.Init.some)
        assertEquals(after.map(_.seq.currentSequenceType), SequenceType.Science.some)
        assertEquals(loadedStepId(sf), loadedStepId(s0.some))
        assertEquals(events, Nil)
  }

  test("ObserveEngine resetAcquisition leaves the sequence as it was when the ODB reset fails") {
    val s0 = acquisitionCommandState(SequenceType.Science, SequenceStatus.Idle)
    runAcquisitionCommand(
      s0,
      _.resetAcquisition(seqObsId1, user, observer, clientId),
      resetAcquisitionFailure = new RuntimeException("ITC failed").some
    ).map: (sf, _) =>
      val after = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(after.map(_.seq.status), SequenceStatus.Idle.some)
      assertEquals(after.map(_.seq.currentSequenceType), SequenceType.Science.some)
      assertEquals(loadedStepId(sf), loadedStepId(s0.some))
      assertEquals(after.map(_.seq.breakpoints.value), Set(stepId(4)).some)
  }

  test(
    "ObserveEngine resetAcquisition leaves the sequence as it was when there is no acquisition"
  ) {
    val s0 = acquisitionCommandState(SequenceType.Science, SequenceStatus.Idle)
    runAcquisitionCommand(
      s0,
      _.resetAcquisition(seqObsId1, user, observer, clientId),
      withAcquisition = false
    ).map: (sf, _) =>
      val after = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(after.map(_.seq.status), SequenceStatus.Idle.some)
      assertEquals(after.map(_.seq.currentSequenceType), SequenceType.Science.some)
      assertEquals(loadedStepId(sf), loadedStepId(s0.some))
      assertEquals(after.map(_.seq.breakpoints.value), Set(stepId(4)).some)
  }

  test("ObserveEngine reloadAfterEdit re-reads the loaded step of the edited type while idle") {
    // The loaded step (id 9) is gone from the ODB after the replace; the ODB now starts at step 1.
    val s0: EngineState[IO] =
      acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Idle, 9.some)
    runAcquisitionCommand(
      s0,
      _.reloadAfterEdit(seqObsId1, user, observer, SequenceType.Acquisition, clientId)
    ).map: (sf, events) =>
      val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(seq.map(_.seq.status), SequenceStatus.Idle.some)
      assertEquals(seq.map(_.seq.currentSequenceType), SequenceType.Acquisition.some)
      assertEquals(loadedStepId(sf), stepId(1).some)
      // The acquisition's breakpoint comes from the ODB, the science ones are kept as toggled.
      assertEquals(seq.map(_.seq.breakpoints.value), Set(stepId(3), stepId(4)).some)
      assertEquals(events, Nil)
  }

  test("ObserveEngine reloadAfterEdit loads no step when none is loaded") {
    val s0: EngineState[IO] =
      acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Idle, none)
    runAcquisitionCommand(
      s0,
      _.reloadAfterEdit(seqObsId1, user, observer, SequenceType.Acquisition, clientId)
    ).map: (sf, _) =>
      val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(seq.map(_.seq.status), SequenceStatus.Idle.some)
      assertEquals(loadedStepId(sf), none)
      assertEquals(seq.map(_.seq.breakpoints.value), Set(stepId(3), stepId(4)).some)
  }

  test(
    "ObserveEngine reloadAfterEdit of the other type keeps the loaded step and the current type breakpoints"
  ) {
    val s0 = acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Idle)
    runAcquisitionCommand(
      s0,
      _.reloadAfterEdit(seqObsId1, user, observer, SequenceType.Science, clientId)
    ).map: (sf, _) =>
      val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(seq.map(_.seq.currentSequenceType), SequenceType.Acquisition.some)
      assertEquals(loadedStepId(sf), stepId(1).some)
      assertEquals(seq.map(_.seq.breakpoints.value), Set(stepId(2)).some)
  }

  test("ObserveEngine reloadAfterEdit only updates the breakpoints of a completed sequence") {
    val s0 = acquisitionCommandState(SequenceType.Science, SequenceStatus.Completed)
    runAcquisitionCommand(
      s0,
      _.reloadAfterEdit(seqObsId1, user, observer, SequenceType.Science, clientId)
    ).map: (sf, _) =>
      val seq = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(seq.map(_.seq.status), SequenceStatus.Completed.some)
      assertEquals(loadedStepId(sf), loadedStepId(s0.some))
      assertEquals(seq.map(_.seq.breakpoints.value), Set(stepId(2)).some)
  }

  test("ObserveEngine reloadAfterEdit takes the breakpoints while the sequence is running") {
    val s0: EngineState[IO] =
      acquisitionCommandState(SequenceType.Acquisition, SequenceStatus.Running.Init, 9.some)
    runAcquisitionCommand(
      s0,
      _.reloadAfterEdit(seqObsId1, user, observer, SequenceType.Acquisition, clientId)
    ).map: (sf, _) =>
      val after = sf.flatMap(EngineState.atSequence(seqObsId1).getOption)
      assertEquals(after.map(_.seq.status), SequenceStatus.Running.Init.some)
      assertEquals(loadedStepId(sf), stepId(9).some)
      assertEquals(after.map(_.seq.breakpoints.value), Set(stepId(3), stepId(4)).some)
  }

  test("ObserveEngine should not run a system configuration if sequence is running") {
    val s0 = (loadSequenceWithSubsystems(
      seqObsId1,
      Set(Instrument.GmosNorth, Tcs),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState
        .sequenceStateAt[IO](seqObsId1)
        .andThen(SequenceState.status[IO])
        .replace(SequenceStatus.Running.Init)).apply(EngineState.default[IO])

    val acquisitionStep = NonEmptyList.one:
      Step[DynamicConfig.GmosNorth](
        stepId(1),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      )

    val acqAtom = Atom[DynamicConfig.GmosNorth](atomId1, none, acquisitionStep)

    val obsData = s0.selected.gmosNorth.map(_.observation)

    (for {
      odb <-
        TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, acqAtom.some, List.empty, obsData)
      oe  <- observeEngineWithODB(odb)
      sf  <- advanceOne(
               oe,
               s0,
               oe.configureSubsystem(
                 seqObsId1,
                 observer,
                 user,
                 stepId(1),
                 Tcs,
                 clientId
               )
             )
    } yield sf
      .flatMap(EngineState.atSequence(seqObsId1).getOption)
      .flatMap(s => s.configActionCoord(stepId(1), Tcs).map(s.seq.getSingleState))
      .exists(_.isIdle)).assert
  }

  test("ObserveEngine should not run a system configuration if system is in use") {
    val s0 = (loadSequenceWithSubsystems(
      seqObsId1,
      Set(Instrument.GmosNorth, Tcs),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      loadSequenceWithSubsystems(
        seqObsId2,
        Set(Instrument.GmosSouth, Tcs),
        EngineState.instrumentLoaded(Instrument.GmosSouth)
      ) >>>
      EngineState
        .sequenceStateAt[IO](seqObsId1)
        .andThen(SequenceState.status[IO])
        .replace(SequenceStatus.Running.Init)).apply(EngineState.default[IO])

    (for {
      oe <- observeEngine
      sf <-
        advanceN(
          oe,
          s0,
          oe.configureSubsystem(seqObsId2, observer, user, stepId(1), Tcs, clientId),
          2
        )
    } yield sf
      .flatMap(
        EngineState
          .atSequence(seqObsId2)
          .getOption
      )
      .flatMap(s => s.configActionCoord(stepId(1), Tcs).map(s.seq.getSingleState))
      .exists(_.isIdle)).assert
  }

  test(
    "ObserveEngine should run a system configuration when other sequence is running with other subsystems"
  ) {
    val s0 = (loadSequenceWithSubsystems(
      seqObsId1,
      Set(Instrument.GmosNorth, Tcs),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      loadSequenceWithSubsystems(
        seqObsId2,
        Set(Instrument.GmosNorth, Gcal),
        EngineState.instrumentLoaded(Instrument.GmosSouth)
      ) >>>
      EngineState
        .sequenceStateAt[IO](seqObsId1)
        .andThen(SequenceState.status[IO])
        .replace(SequenceStatus.Running.Init)).apply(EngineState.default[IO])

    val acquisitionStep = NonEmptyList.one:
      Step[DynamicConfig.GmosNorth](
        stepId(1),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      )

    val acqAtom = Atom[DynamicConfig.GmosNorth](atomId1, none, acquisitionStep)

    val obsData = s0.selected.gmosNorth.map(_.observation)

    (for {
      odb <-
        TestOdbProxy.buildGmosNorth[IO](seqObsId2, staticCfg1, acqAtom.some, List.empty, obsData)
      oe  <- observeEngineWithODB(odb)
      sf  <- advanceN(
               oe,
               s0,
               oe.configureSubsystem(seqObsId2, observer, user, stepId(1), Gcal, clientId),
               2
             )
    } yield sf
      .flatMap(EngineState.atSequence(seqObsId2).getOption)
      .flatMap(s => s.configActionCoord(stepId(1), Gcal).map(s.seq.getSingleState))
      .exists(_.started)).assert
  }

  private def testTargetSequenceData(
    targetName:        NonEmptyString,
    blindOffsetTarget: Option[NonEmptyString] = none,
    stepConfig:        StepConfig = StepConfig.Science,
    basePositionName:  Option[NonEmptyString] = none
  ): (ODBObservation, NonEmptyList[Step[DynamicConfig.GmosNorth]]) = {

    val stepList: NonEmptyList[Step[DynamicConfig.GmosNorth]] =
      NonEmptyList.one:
        Step[DynamicConfig.GmosNorth](
          stepId1,
          dynamicCfg1,
          stepConfig,
          telescopeCfg1,
          StepEstimate.Zero,
          ObserveClass.Science,
          Breakpoint.Disabled
        )

    val obs = ODBObservation(
      id = seqObsId1,
      title = "Test Observation".refined,
      Timestamp.fromInstantTruncatedAndBounded(Instant.ofEpochSecond(31816800)).some,
      ODBObservation.Program(
        Program.Id(PosLong.unsafeFrom(123)),
        ProgramType.Science,
        None,
        ODBObservation.Program.Goa(NonNegInt.unsafeFrom(0)),
        List.empty
      ),
      defaultTargetEnvironment
        .copy(
          firstScienceTarget = Some(FirstScienceTarget(Target.Id.fromLong(1).get, targetName)),
          useBlindOffset = blindOffsetTarget.isDefined,
          blindOffsetTarget =
            blindOffsetTarget.map(name => BlindOffsetTarget(Target.Id.fromLong(2).get, name)),
          basePosition = basePositionName.map(name =>
            BasePosition(ObservationDB.Enums.BasePositionType.Asterism, name, none, none, none)
          )
        )
        .some,
      reqConditions,
      ODBObservation.SchedulingConstraints(List.empty)
    )

    (obs, stepList)
  }

  // The target check only runs against a real Tcs, so these tests pretend to read its keywords.
  private val settingsWithRealTcs: ObserveEngineConfiguration =
    defaultSettings.copy(subsystemControlModes =
      defaultSettings.subsystemControlModes.copy(tcs = SubsystemControlMode.ReadOnly)
    )

  private def servicesWithTargetName(name: String): IO[Services[IO]] =
    defaultServices.map:
      _.copy(tcsKeywordReader = new DummyTcsKeywordsReader.DummyTcsKeywordReaderImpl[IO] {
        override def sourceATarget: TargetKeywordsReader[IO] =
          new DummyTargetKeywordsReader.DummyTargetKeywordsReaderImpl[IO] {
            override def objectName: IO[String] = name.pure[IO]
          }
      })

  /**
   * Starts a sequence with the Tcs pointing at `tcsTarget` and returns the resulting status.
   * Exactly one of the acquisition or science atoms is expected to be defined.
   */
  private def startWithTcsTarget(
    obs:         ODBObservation,
    steps:       NonEmptyList[Step[DynamicConfig.GmosNorth]],
    isScience:   Boolean,
    tcsTarget:   String,
    runOverride: RunOverride = RunOverride.Default,
    settings:    ObserveEngineConfiguration = settingsWithRealTcs
  ): IO[Option[SequenceStatus]] =
    val atom: Atom[DynamicConfig.GmosNorth]                     = Atom[DynamicConfig.GmosNorth](atomId1, none, steps)
    val seq: Option[ExecutionSequence[DynamicConfig.GmosNorth]] =
      ExecutionSequence(atom, List.empty, false).some
    val s0: EngineState[IO]                                     =
      ODBSequencesLoader
        .loadSequenceMod[IO](
          none,
          OdbObservationData(
            obs,
            InstrumentExecutionConfig.GmosNorth(
              if isScience then ExecutionConfig(staticCfg1, none, seq)
              else ExecutionConfig(staticCfg1, seq, none)
            )
          ),
          EngineState.instrumentLoaded(Instrument.GmosNorth)
        )
        .apply(EngineState.default[IO])
    for
      odb <- TestOdbProxy.buildGmosNorth[IO](
               seqObsId1,
               staticCfg1,
               if isScience then none else atom.some,
               if isScience then List(atom) else List.empty
             )
      oe  <- observeEngineWithODB(odb, servicesWithTargetName(tcsTarget), settings)
      sf  <- advanceOne(
               oe,
               s0,
               oe.startSequence(seqObsId1, user, observer, clientId, runOverride)
             )
    yield sf.flatMap(EngineState.sequenceStateAt[IO](seqObsId1).getOption).map(_.status)

  private val BlindOffsetName: NonEmptyString = "offsetstar".refined

  test("ObserveEngine start should check the blind offset target for the acquisition sequence"):
    val (obs, steps) = testTargetSequenceData("proof".refined, BlindOffsetName.some)
    for
      atBlind   <- startWithTcsTarget(obs, steps, isScience = false, BlindOffsetName.value)
      atScience <- startWithTcsTarget(obs, steps, isScience = false, "proof")
    yield
      assert(atBlind.exists(_.isRunning))
      assert(atScience.exists(_.isIdle))

  test(
    "ObserveEngine start should check the science target for the science sequence with a blind offset"
  ):
    val (obs, steps) = testTargetSequenceData("proof".refined, BlindOffsetName.some)
    for
      atScience <- startWithTcsTarget(obs, steps, isScience = true, "proof")
      atBlind   <- startWithTcsTarget(obs, steps, isScience = true, BlindOffsetName.value)
    yield
      assert(atScience.exists(_.isRunning))
      assert(atBlind.exists(_.isIdle))

  test("ObserveEngine start should check the base position name when the ODB provides it"):
    val baseName: NonEmptyString = "proof, other...".refined
    val (obs, steps)             = testTargetSequenceData("proof".refined, basePositionName = baseName.some)
    for
      atBase    <- startWithTcsTarget(obs, steps, isScience = true, "proof, other...")
      atScience <- startWithTcsTarget(obs, steps, isScience = true, "proof")
    yield
      assert(atBase.exists(_.isRunning))
      assert(atScience.exists(_.isIdle))

  test("ObserveEngine start should start the sequence if it passes the target check"):
    val (obs, steps) = testTargetSequenceData("proof".refined)
    startWithTcsTarget(obs, steps, isScience = false, "proof").map: status =>
      assert(status.exists(_.isRunning))

  test("ObserveEngine start should not start the sequence if it fails the target check"):
    val (obs, steps) = testTargetSequenceData("proof".refined)
    startWithTcsTarget(obs, steps, isScience = false, "proof1").map: status =>
      assert(status.exists(_.isIdle))

  test("ObserveEngine start should start the sequence that fails the target check if forced"):
    val (obs, steps) = testTargetSequenceData("proof".refined)
    startWithTcsTarget(obs, steps, isScience = false, "proof1", RunOverride.Override).map: status =>
      assert(status.exists(_.isRunning))

  test("ObserveEngine start should compare the target names trimmed"):
    val (obs, steps) = testTargetSequenceData("proof".refined)
    startWithTcsTarget(obs, steps, isScience = false, "proof  ").map: status =>
      assert(status.exists(_.isRunning))

  test("ObserveEngine start should not check the target when the Tcs is simulated"):
    val (obs, steps) = testTargetSequenceData("proof".refined)
    startWithTcsTarget(obs, steps, isScience = true, "proof1", settings = defaultSettings).map:
      status => assert(status.exists(_.isRunning))

  private val GcalStepConfig: StepConfig =
    StepConfig.Gcal(
      StepConfig.Gcal.Lamp.fromContinuum(GcalContinuum.QuartzHalogen5W),
      GcalFilter.None,
      GcalDiffuser.Visible,
      GcalShutter.Open
    )

  test("ObserveEngine start should not check the target for gcal steps"):
    val (obs, steps) = testTargetSequenceData("proof".refined, none, GcalStepConfig)
    startWithTcsTarget(obs, steps, isScience = false, "proof1").map: status =>
      assert(status.exists(_.isRunning))

  private def proceedToScienceWithTcsTarget(
    tcsTarget:         String,
    runOverride:       RunOverride,
    scienceStepConfig: StepConfig = StepConfig.Science
  ): IO[(Option[EventResult], Option[SequenceState[IO]])] =
    val (obs, acqSteps)                        = testTargetSequenceData("proof".refined)
    val acqAtom: Atom[DynamicConfig.GmosNorth] =
      Atom[DynamicConfig.GmosNorth](atomId1, none, acqSteps)
    val sciAtom: Atom[DynamicConfig.GmosNorth] =
      Atom[DynamicConfig.GmosNorth](
        Atom.Id.fromUuid(java.util.UUID.fromString("6fbe2ac4-5ba7-11ee-8c99-0242ac120002")),
        none,
        NonEmptyList.one:
          Step[DynamicConfig.GmosNorth](
            stepId(2),
            dynamicCfg1,
            scienceStepConfig,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
      )
    val s0: EngineState[IO]                    =
      (ODBSequencesLoader.loadSequenceMod[IO](
        none,
        OdbObservationData(
          obs,
          InstrumentExecutionConfig.GmosNorth(
            ExecutionConfig(
              staticCfg1,
              ExecutionSequence(acqAtom, List.empty, false).some,
              ExecutionSequence(sciAtom, List.empty, false).some
            )
          )
        ),
        EngineState.instrumentLoaded(Instrument.GmosNorth)
      ) >>>
        EngineState
          .sequenceStateAt[IO](seqObsId1)
          .modify(
            SequenceState.status.replace(SequenceStatus.Running.Init.withWaitingUserPrompt(true))
          ))
        .apply(EngineState.default[IO])
    for
      odb    <- TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, none, List(sciAtom))
      oe     <- observeEngineWithODB(odb, servicesWithTargetName(tcsTarget), settingsWithRealTcs)
      _      <- oe.proceedAfterPrompt(
                  seqObsId1,
                  user,
                  observer,
                  SequenceType.Science,
                  clientId,
                  runOverride
                )
      result <- oe.eventResultStream(s0).take(2).compile.last
    yield (result.map(_._1),
           result.flatMap((_, sf) => EngineState.sequenceStateAt[IO](seqObsId1).getOption(sf))
    )

  test("ObserveEngine proceedAfterPrompt should ask for confirmation if the target check fails"):
    proceedToScienceWithTcsTarget("proof1", RunOverride.Default).map: (out, seq) =>
      assert(seq.exists(_.status.isWaitingUserPrompt))
      assert(out match
        case Some(
              EventResult.UserCommandResponse(
                _,
                Outcome.Ok,
                Some(RequestConfirmation(UserPrompt.ChecksOverride(_, action, _), _))
              )
            ) =>
          action === UserPrompt.ChecksOverride.Action.ProceedToScience
        case _ => false)

  test("ObserveEngine proceedAfterPrompt should not check the target if science opens with gcal"):
    proceedToScienceWithTcsTarget("proof1", RunOverride.Default, GcalStepConfig).map: (_, seq) =>
      assert(seq.exists(!_.status.isWaitingUserPrompt))

  test("ObserveEngine proceedAfterPrompt should proceed if the target check passes"):
    proceedToScienceWithTcsTarget("proof", RunOverride.Default).map: (_, seq) =>
      assert(seq.exists(!_.status.isWaitingUserPrompt))

  test(
    "ObserveEngine proceedAfterPrompt should proceed if the target check fails but is overridden"
  ):
    proceedToScienceWithTcsTarget("proof1", RunOverride.Override).map: (_, seq) =>
      assert(seq.exists(!_.status.isWaitingUserPrompt))

  private val testConditionsSequenceData
    : (ODBObservation, NonEmptyList[Step[DynamicConfig.GmosNorth]]) = {

    val reqConditions = ConstraintSet(
      ImageQuality.Preset.PointThree,
      CloudExtinction.Preset.PointFive,
      SkyBackground.Dark,
      WaterVapor.Median,
      ElevationRange.ByHourAngle.Default
    )

    val stepList: NonEmptyList[Step[DynamicConfig.GmosNorth]] =
      NonEmptyList.one:
        Step[DynamicConfig.GmosNorth](
          stepId1,
          dynamicCfg1,
          StepConfig.Science,
          telescopeCfg1,
          StepEstimate.Zero,
          ObserveClass.Science,
          Breakpoint.Disabled
        )

    val obs = ODBObservation(
      id = seqObsId1,
      title = "Test Observation".refined,
      Timestamp.fromInstantTruncatedAndBounded(Instant.ofEpochSecond(31816800)).some,
      ODBObservation.Program(
        Program.Id(PosLong.unsafeFrom(123)),
        ProgramType.Science,
        None,
        ODBObservation.Program.Goa(NonNegInt.unsafeFrom(0)),
        List.empty
      ),
      defaultTargetEnvironment.some,
      reqConditions,
      ODBObservation.SchedulingConstraints(List.empty)
    )

    (obs, stepList)
  }

  test("ObserveEngine start should start the sequence if it passes the conditions check") {
    val (obs, steps) = testConditionsSequenceData

    val acqAtom = Atom[DynamicConfig.GmosNorth](atomId1, none, steps)

    val s0 = (ODBSequencesLoader.loadSequenceMod[IO](
      None,
      OdbObservationData(
        obs,
        InstrumentExecutionConfig.GmosNorth(
          ExecutionConfig(staticCfg1, ExecutionSequence(acqAtom, List.empty, false).some, none)
        )
      ),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState.conditions
        .andThen(CurrentConditions.iq)
        .replace(ImageQuality.Preset.PointThree.toImageQuality.some) >>>
      EngineState.conditions.andThen(CurrentConditions.wv).replace(WaterVapor.Median.some) >>>
      EngineState.conditions.andThen(CurrentConditions.sb).replace(SkyBackground.Dark.some) >>>
      EngineState.conditions
        .andThen(CurrentConditions.ce)
        .replace(CloudExtinction.Preset.PointFive.toCloudExtinction.some))
      .apply(EngineState.default[IO])

    (for {
      odb           <- TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, acqAtom.some, List.empty)
      observeEngine <- observeEngineWithODB(odb)
      sf            <- advanceOne(
                         observeEngine,
                         s0,
                         observeEngine.startSequence(
                           seqObsId1,
                           user,
                           observer,
                           clientId,
                           RunOverride.Default
                         )
                       )
    } yield sf.flatMap(EngineState.sequenceStateAt[IO](seqObsId1).getOption)).map { s =>
      assert(s.exists(_.status.isRunning))
      assert(s.flatMap(_.loadedStep).exists(_.id === stepId1))
    }
  }

  test("ObserveEngine start should not start the sequence if it fails the conditions check") {
    val (obs, steps) = testConditionsSequenceData

    val acqAtom = Atom[DynamicConfig.GmosNorth](atomId1, none, steps)

    val s0 = (ODBSequencesLoader.loadSequenceMod[IO](
      None,
      OdbObservationData(
        obs,
        InstrumentExecutionConfig.GmosNorth(
          ExecutionConfig(staticCfg1, ExecutionSequence(acqAtom, List.empty, false).some, none)
        )
      ),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState.conditions
        .andThen(CurrentConditions.iq)
        .replace(ImageQuality.Preset.OnePointZero.toImageQuality.some) >>>
      EngineState.conditions.andThen(CurrentConditions.wv).replace(WaterVapor.Dry.some) >>>
      EngineState.conditions.andThen(CurrentConditions.sb).replace(SkyBackground.Darkest.some) >>>
      EngineState.conditions
        .andThen(CurrentConditions.ce)
        .replace(CloudExtinction.Preset.OnePointZero.toCloudExtinction.some))
      .apply(EngineState.default[IO])

    for {
      odb           <- TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, acqAtom.some, List.empty)
      observeEngine <- observeEngineWithODB(odb)
      result        <-
        observeEngine.startSequence(
          seqObsId1,
          user,
          observer,
          clientId,
          RunOverride.Default
        ) *>
          observeEngine.eventResultStream(s0).take(1).compile.last
    } yield result
      .map { case (out, sf) =>
        assert(EngineState.sequenceStateAt[IO](seqObsId1).getOption(sf).exists(_.status.isIdle))
        assert(out match {
          case EventResult.UserCommandResponse(
                _,
                Outcome.Ok,
                Some(RequestConfirmation(UserPrompt.ChecksOverride(_, action, _), _))
              ) =>
            action === UserPrompt.ChecksOverride.Action.StartSequence
          case _ => false
        })
      }
      .getOrElse(fail("Running ObserveEngine produced no output"))
  }

  private def startWithPoorConditions(
    role: CalibrationRole
  ): IO[(Option[EventResult], Option[SequenceState[IO]])] = {
    val (obs, steps) = testConditionsSequenceData

    val acqAtom = Atom[DynamicConfig.GmosNorth](
      atomId1,
      none,
      steps.map(_.copy(observeClass = ObserveClass.DayCal))
    )

    val s0 = (ODBSequencesLoader.loadSequenceMod[IO](
      None,
      OdbObservationData(
        obs.copy(calibrationRole = role.some),
        InstrumentExecutionConfig.GmosNorth(
          ExecutionConfig(staticCfg1, ExecutionSequence(acqAtom, List.empty, false).some, none)
        )
      ),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState.conditions
        .andThen(CurrentConditions.iq)
        .replace(ImageQuality.Preset.OnePointZero.toImageQuality.some) >>>
      EngineState.conditions.andThen(CurrentConditions.wv).replace(WaterVapor.Dry.some) >>>
      EngineState.conditions.andThen(CurrentConditions.sb).replace(SkyBackground.Darkest.some) >>>
      EngineState.conditions
        .andThen(CurrentConditions.ce)
        .replace(CloudExtinction.Preset.OnePointZero.toCloudExtinction.some))
      .apply(EngineState.default[IO])

    for {
      odb           <- TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, acqAtom.some, List.empty)
      observeEngine <- observeEngineWithODB(odb)
      result        <-
        observeEngine.startSequence(
          seqObsId1,
          user,
          observer,
          clientId,
          RunOverride.Default
        ) *>
          observeEngine.eventResultStream(s0).take(1).compile.last
    } yield (
      result.map(_._1),
      result.flatMap((_, sf) => EngineState.sequenceStateAt[IO](seqObsId1).getOption(sf))
    )
  }

  private def isChecksPrompt(out: Option[EventResult]): Boolean =
    out match
      case Some(
            EventResult.UserCommandResponse(
              _,
              Outcome.Ok,
              Some(RequestConfirmation(UserPrompt.ChecksOverride(_, _, _), _))
            )
          ) =>
        true
      case _ => false

  test("ObserveEngine start should skip the conditions check for a daytime calibration") {
    startWithPoorConditions(CalibrationRole.DaytimeCalibration).map { (out, seq) =>
      assert(!isChecksPrompt(out))
      assert(seq.exists(!_.status.isIdle))
    }
  }

  test("ObserveEngine start should check the conditions for a twilight") {
    startWithPoorConditions(CalibrationRole.Twilight).map { (out, seq) =>
      assert(isChecksPrompt(out))
      assert(seq.exists(_.status.isIdle))
    }
  }

  test("ObserveEngine start should start the sequence that fails conditions check if forced") {
    val (obs, steps) = testConditionsSequenceData

    val acqAtom = Atom[DynamicConfig.GmosNorth](atomId1, none, steps)

    val s0 = (ODBSequencesLoader.loadSequenceMod[IO](
      None,
      OdbObservationData(
        obs,
        InstrumentExecutionConfig.GmosNorth(
          ExecutionConfig(staticCfg1, ExecutionSequence(acqAtom, List.empty, false).some, none)
        )
      ),
      EngineState.instrumentLoaded(Instrument.GmosNorth)
    ) >>>
      EngineState.conditions
        .andThen(CurrentConditions.iq)
        .replace(ImageQuality.Preset.OnePointZero.toImageQuality.some) >>>
      EngineState.conditions.andThen(CurrentConditions.wv).replace(WaterVapor.Dry.some) >>>
      EngineState.conditions.andThen(CurrentConditions.sb).replace(SkyBackground.Darkest.some) >>>
      EngineState.conditions
        .andThen(CurrentConditions.ce)
        .replace(CloudExtinction.Preset.OnePointZero.toCloudExtinction.some))
      .apply(EngineState.default[IO])

    for {
      odb           <- TestOdbProxy.buildGmosNorth[IO](seqObsId1, staticCfg1, acqAtom.some, List.empty)
      observeEngine <- observeEngineWithODB(odb)
      sf            <-
        advanceN(
          observeEngine,
          s0,
          observeEngine
            .startSequence(seqObsId1, user, observer, clientId, RunOverride.Override),
          3
        )
    } yield {
      assert(
        sf.flatMap(EngineState.sequenceStateAt[IO](seqObsId1).getOption)
          .exists(_.status.isRunning)
      )
      assert(
        sf.flatMap(EngineState.sequenceStateAt[IO](seqObsId1).getOption)
          .flatMap(_.loadedStep)
          .exists(_.id === stepId1)
      )
    }
  }

  test("ObserveEngine proceedAfterPrompt should load the next step and restart the execution") {
    val acquisitionStepCount = 2
    val scienceAtomCount     = 2
    val scienceStepCount     = 2
    val firstScienceStepId   = acquisitionStepCount * 2 + 1

    val acquisitionSteps = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(1),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      ),
      List
        .range(2, acquisitionStepCount + 1)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )
    val scienceSteps     = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(firstScienceStepId),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      ),
      List
        .range(firstScienceStepId + 1, firstScienceStepId + scienceStepCount)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )

    for {
      acqAtomId            <- IO.randomUUID.map(Atom.Id.fromUuid)
      atomIds              <- List
                                .fill(scienceAtomCount)(IO.randomUUID)
                                .parSequence
                                .map(_.map(Atom.Id.fromUuid))
      odb                  <- TestOdbProxy.buildGmosNorth[IO](
                                seqObsId1,
                                staticCfg1,
                                Atom[DynamicConfig.GmosNorth](acqAtomId, none, acquisitionSteps).some,
                                atomIds.map(i => Atom[DynamicConfig.GmosNorth](i, none, scienceSteps))
                              )
      (eng, observeEngine) <- bothEngines(defaultServices.map(_.copy(odb = odb)))
      eo                    = EngineObserver(observeEngine)
      _                    <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosNorth, seqObsId1, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId1, clientId))
                ) =>
              true
          }
        )
      _                    <- eng.offer:
                                Event.modifyState[IO]:
                                  EngineHandle
                                    .modifySequenceState[IO](seqObsId1):
                                      SequenceState.status.replace:
                                        SequenceStatus.Running.Init.withWaitingUserPrompt(true)
                                    .as(SeqEvent.NullSeqEvent)
      r                    <-
        eo.executeAndWaitResult(
          _.proceedAfterPrompt(seqObsId1,
                               user,
                               observer,
                               SequenceType.Acquisition,
                               clientId,
                               RunOverride.Default
          ),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.AcquisitionCompleted(seqObsId1))
                ) =>
              true
          }
        )
      s                    <-
        eo.executeAndWaitResult(
          _.proceedAfterPrompt(seqObsId1,
                               user,
                               observer,
                               SequenceType.Science,
                               clientId,
                               RunOverride.Default
          ),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.SequenceCompleted(seqObsId1))
                ) =>
              true
          }
        )
    } yield {
      r.sequences
        .get(seqObsId1)
        .map(_.seq.status)
        .map(s => assertEquals(s, SequenceStatus.Running.Init.withWaitingUserPrompt(true)))
        .getOrElse(fail("Sequence id not loaded"))
      s.sequences
        .get(seqObsId1)
        .map(_.seq.status)
        .map(s => assertEquals(s, SequenceStatus.Completed))
        .getOrElse(fail("Sequence id not loaded"))
    }
  }

  test(
    "ObserveEngine proceedAfterPrompt should run an acquisition step that has a breakpoint"
  ) {
    val acquisitionStepCount = 2
    val scienceAtomCount     = 2
    val scienceStepCount     = 2
    val firstScienceStepId   = acquisitionStepCount * 2 + 1

    // The first acquisition step carries a breakpoint, the same as the ODB does for every
    // GMOS IFU acquisition step (including the one reloaded when the observer asks for
    // another acquisition image). It must still run immediately, without requiring a Run
    // click, because the observer explicitly requested it at the "proceed to science?" prompt.
    val acquisitionSteps = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(1),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Enabled
      ),
      List
        .range(2, acquisitionStepCount + 1)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )
    val scienceSteps     = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(firstScienceStepId),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      ),
      List
        .range(firstScienceStepId + 1, firstScienceStepId + scienceStepCount)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )

    for {
      acqAtomId            <- IO.randomUUID.map(Atom.Id.fromUuid)
      atomIds              <- List
                                .fill(scienceAtomCount)(IO.randomUUID)
                                .parSequence
                                .map(_.map(Atom.Id.fromUuid))
      odb                  <- TestOdbProxy.buildGmosNorth[IO](
                                seqObsId1,
                                staticCfg1,
                                Atom[DynamicConfig.GmosNorth](acqAtomId, none, acquisitionSteps).some,
                                atomIds.map(i => Atom[DynamicConfig.GmosNorth](i, none, scienceSteps))
                              )
      (eng, observeEngine) <- bothEngines(defaultServices.map(_.copy(odb = odb)))
      eo                    = EngineObserver(observeEngine)
      _                    <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosNorth, seqObsId1, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId1, clientId))
                ) =>
              true
          }
        )
      _                    <- eng.offer:
                                Event.modifyState[IO]:
                                  EngineHandle
                                    .modifySequenceState[IO](seqObsId1):
                                      SequenceState.status.replace:
                                        SequenceStatus.Running.Init.withWaitingUserPrompt(true)
                                    .as(SeqEvent.NullSeqEvent)
      r                    <-
        eo.executeAndWaitResult(
          _.proceedAfterPrompt(seqObsId1,
                               user,
                               observer,
                               SequenceType.Acquisition,
                               clientId,
                               RunOverride.Default
          ),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.AcquisitionCompleted(seqObsId1))
                ) =>
              true
          }
        )
    } yield r.sequences
      .get(seqObsId1)
      .map(_.seq.status)
      .map { s =>
        assertNotEquals(s, SequenceStatus.Idle)
        assertEquals(s, SequenceStatus.Running.Init.withWaitingUserPrompt(true))
      }
      .getOrElse(fail("Sequence id not loaded"))
  }

  test("ObserveEngine should automatically load new science steps and atoms") {
    val atomCount = 2
    val stepCount = 3

    val steps = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(1 + stepCount),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      ),
      List
        .range(2, stepCount + 1)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i + stepCount),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )

    for {
      atomIds        <- List
                          .fill(atomCount)(IO.randomUUID)
                          .parSequence
                          .map(_.map(Atom.Id.fromUuid))
      odb            <- TestOdbProxy.buildGmosNorth[IO](
                          seqObsId1,
                          staticCfg1,
                          none,
                          atomIds.map(i => Atom[DynamicConfig.GmosNorth](i, none, steps))
                        )
      services       <- defaultServices.map(_.copy(odb = odb))
      observeEngine  <-
        ObserveEngine.build(Site.GS, services, defaultSettings, ExecutionEnvironment.Development)
      eo              = EngineObserver(observeEngine)
      _              <-
        eo.executeAndWaitResult(
          _.loadSequence(Instrument.GmosNorth, seqObsId1, observer, user, clientId),
          {
            case EventResult.UserCommandResponse(
                  _,
                  _,
                  Some(SeqEvent.LoadSequence(seqObsId1, clientId))
                ) =>
              true
          }
        )
      executedSteps  <- IO.ref(0)
      r              <-
        eo.executeAndWaitResult(
          _.startSequence(seqObsId1, user, observer, clientId, RunOverride.Override),
          { case EventResult.UserCommandResponse(_, _, Some(SeqEvent.SequenceCompleted(_))) =>
            true
          },
          tap = {
            case (EventResult.EngineUpdate(EngineEvent.StepComplete(obsId), Outcome.Ok), _)
                if obsId == seqObsId1 =>
              executedSteps.update(_ + 1).void
          }
        )
      completedSteps <- executedSteps.get
    } yield assertEquals(completedSteps, stepCount)
  }

  def assertStep(l: List[TestOdbProxy.OdbEvent]): List[TestOdbProxy.OdbEvent] = {
    def isDatasetStartExposure(ev: TestOdbProxy.OdbEvent): Boolean = ev match {
      case TestOdbProxy.DatasetStartExposure(obsId, _) => obsId === seqObsId1
      case _                                           => false
    }

    def isDatasetEndWrite(ev: TestOdbProxy.OdbEvent): Boolean = ev match {
      case TestOdbProxy.DatasetEndWrite(obsId, _) => obsId === seqObsId1
      case _                                      => false
    }

    val chk = List(
      (ev: TestOdbProxy.OdbEvent) => assertEquals(ev, TestOdbProxy.StepStartStep(seqObsId1)),
      (ev: TestOdbProxy.OdbEvent) => assertEquals(ev, TestOdbProxy.StepStartConfigure(seqObsId1)),
      (ev: TestOdbProxy.OdbEvent) => assertEquals(ev, TestOdbProxy.StepEndConfigure(seqObsId1)),
      (ev: TestOdbProxy.OdbEvent) => assertEquals(ev, TestOdbProxy.StepStartObserve(seqObsId1)),
      (ev: TestOdbProxy.OdbEvent) => assert(isDatasetStartExposure(ev)),
      (ev: TestOdbProxy.OdbEvent) => assert(isDatasetEndWrite(ev)),
      (ev: TestOdbProxy.OdbEvent) => assertEquals(ev, TestOdbProxy.StepEndObserve(seqObsId1)),
      (ev: TestOdbProxy.OdbEvent) => assertEquals(ev, TestOdbProxy.StepEndStep(seqObsId1))
    )

    assert(l.length >= chk.length)
    chk.zip(l).foreach { case (f, x) => f(x) }
    l.drop(chk.length)
  }

  def assertAtom(
    l:             List[TestOdbProxy.OdbEvent],
    atomStepCount: Int
  ): List[TestOdbProxy.OdbEvent] = {
    val ss = (1 until atomStepCount).foldLeft(assertStep(l)) { case (b, _) =>
      assertStep(b)
    }

    ss
  }

  test("ObserveEngine start should run the sequence and produce the ODB events") {
    val atomCount = 2
    val stepCount = 2

    val firstEvents = List(
      TestOdbProxy.VisitStart(seqObsId1),
      TestOdbProxy.SequenceStart(seqObsId1)
    )

    def steps(k: Int) = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(1 + k),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      ),
      List
        .range(2, stepCount + 1)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i + k),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )

    for {
      atomIds       <- List
                         .fill(atomCount)(IO.delay(java.util.UUID.randomUUID()))
                         .parSequence
                         .map(_.map(Atom.Id.fromUuid))
      odb           <-
        TestOdbProxy.buildGmosNorth[IO](
          seqObsId1,
          staticCfg1,
          none,
          atomIds.zipWithIndex.map((i, k) => Atom[DynamicConfig.GmosNorth](i, none, steps(2 * k)))
        )
      services      <- defaultServices.map(_.copy(odb = odb))
      oseq          <- odb.read(seqObsId1)
      seqo          <- generateStepGen(oseq, services)
      s0             = ODBSequencesLoader
                         .loadSequenceMod[IO](
                           None,
                           oseq,
                           EngineState.instrumentLoaded(Instrument.GmosNorth)
                         )
                         .apply(EngineState.default[IO])
      observeEngine <-
        ObserveEngine.build(Site.GS, services, defaultSettings, ExecutionEnvironment.Development)
      eo             = EngineObserver(observeEngine, s0)
      _             <- eo.executeAndWaitState(
                         _.startSequence(seqObsId1, user, observer, clientId, RunOverride.Override),
                         _.sequences.get(seqObsId1).forall(x => isFinished(x.seq.status))
                       )
      res           <- odb.outCapture
    } yield {
      assertEquals(res.take(firstEvents.length), firstEvents)
      val rest = (1 until atomCount).foldLeft(
        assertAtom(res.drop(firstEvents.length), stepCount)
      ) { case (b, _) =>
        assertAtom(b, stepCount)
      }
      assertEquals(rest.length, 0)
    }
  }

  test(
    "ObserveEngine should run the sequence and load new events, executing the last data provided by the ODB"
  ) {
    val atomCount = 2
    val stepCount = 2

    val firstEvents = List(
      TestOdbProxy.VisitStart(seqObsId1),
      TestOdbProxy.SequenceStart(seqObsId1)
    )

    def steps(k: Int) = NonEmptyList(
      Step[DynamicConfig.GmosNorth](
        stepId(1 + k),
        dynamicCfg1,
        stepCfg1,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      ),
      List
        .range(2, stepCount + 1)
        .map(i =>
          Step[DynamicConfig.GmosNorth](
            stepId(i + k),
            dynamicCfg1,
            stepCfg1,
            telescopeCfg1,
            StepEstimate.Zero,
            ObserveClass.Science,
            Breakpoint.Disabled
          )
        )
    )

    // Ugly flag but it would be quite complicated to avoid it
    var addStep = true
    for {
      atomIds       <- List
                         .fill(atomCount)(IO.delay(java.util.UUID.randomUUID()))
                         .parSequence
                         .map(_.map(Atom.Id.fromUuid))
      odb           <-
        TestOdbProxy.buildGmosNorth[IO](
          seqObsId1,
          staticCfg1,
          none,
          atomIds.zipWithIndex.map((i, k) => Atom[DynamicConfig.GmosNorth](i, none, steps(2 * k))),
          None,
          s =>
            if (addStep) {
              // Only once we add an extra setp at the beggining of the atom
              addStep = false
              s.copy(science =
                s.science.map(s =>
                  if (atomIds.headOption.exists(_ === s.id))
                    s.copy(steps = steps(5).head :: s.steps)
                  else s
                )
              )
            } else s
        )
      services      <- defaultServices.map(_.copy(odb = odb))
      oseq          <- odb.read(seqObsId1)
      seqo          <- generateStepGen(oseq, services)
      s0             = ODBSequencesLoader
                         .loadSequenceMod[IO](
                           None,
                           oseq,
                           EngineState.instrumentLoaded(Instrument.GmosNorth)
                         )
                         .apply(EngineState.default[IO])
      observeEngine <-
        ObserveEngine.build(Site.GS, services, defaultSettings, ExecutionEnvironment.Development)
      eo             = EngineObserver(observeEngine, s0)
      _             <- eo.executeAndWaitState(
                         _.startSequence(seqObsId1, user, observer, clientId, RunOverride.Override),
                         _.sequences.get(seqObsId1).forall(x => isFinished(x.seq.status))
                       )
      res           <- odb.outCapture
    } yield {
      assertEquals(res.take(firstEvents.length), firstEvents)
      val rest = (1 until atomCount).foldLeft {
        assertAtom(res.drop(firstEvents.length), 3)
      } { case (b, _) =>
        assertAtom(b, 2)
      }
      assertEquals(rest.length, 0)
    }
  }

  private val restartDone: PartialFunction[(EventResult, EngineState[IO]), Boolean] =
    case (EventResult.UserCommandResponse(_, _, Some(SeqEvent.NullSeqEvent)), _)     => true
    case (EventResult.UserCommandResponse(_, _, Some(SeqEvent.NotifyUser(_, _))), _) => true

  test("ObserveEngine requestRestart runs shutdown when the engine is idle") {
    for
      (_, oe) <- bothEngines()
      flag    <- Ref.of[IO, Boolean](false)
      eo       = EngineObserver(oe)
      _       <- eo.executeAndWait(_.requestRestart(user, clientId, flag.set(true)), restartDone)
      ran     <- flag.get
    yield assert(ran, "shutdown should have run")
  }

  test("ObserveEngine requestRestart is refused while a sequence is running") {
    val s0: EngineState[IO] =
      EngineState
        .atSequence[IO](seqObsId1)
        .andThen(SequenceData.seq[IO])
        .andThen(SequenceState.status[IO])
        .replace(SequenceStatus.Running.Init)(
          loadDefaultSequence(seqObsId1).apply(EngineState.default[IO])
        )
    for
      (_, oe) <- bothEngines()
      flag    <- Ref.of[IO, Boolean](false)
      eo       = EngineObserver(oe, s0)
      res     <- eo.executeAndWait(_.requestRestart(user, clientId, flag.set(true)), restartDone)
      ran     <- flag.get
    yield
      assert(!ran, "shutdown must not run while a sequence is running")
      res._1 match
        case EventResult.UserCommandResponse(
              _,
              _,
              Some(SeqEvent.NotifyUser(Notification.RestartRefused(reasons), cid))
            ) =>
          assertEquals(cid, clientId)
          assertEquals(reasons, NonEmptyList.one(s"Sequence $seqObsId1 is running"))
        case other => fail(s"Unexpected result: $other")
  }

  private val unloadDone: PartialFunction[(EventResult, EngineState[IO]), Boolean] =
    case (EventResult.UserCommandResponse(_, _, Some(_)), _) => true

  private def unloadState(status: SequenceStatus): EngineState[IO] =
    (loadDefaultSequence(seqObsId1) >>>
      ODBSequencesLoader.loadSequenceMod[IO](
        None,
        gmosSouthOdbData(seqObsId2),
        EngineState.instrumentLoaded[IO](Instrument.GmosSouth)
      ) >>>
      EngineState.sequenceStateAt[IO](seqObsId1).modify(_.copy(status = status)))
      .apply(EngineState.default[IO])

  private def runUnload(
    s0:    EngineState[IO],
    obsId: Observation.Id
  ): IO[(EventResult, EngineState[IO])] =
    for
      (_, oe) <- bothEngines()
      res     <-
        EngineObserver(oe, s0).executeAndWait(_.unloadSequence(obsId, user, clientId), unloadDone)
    yield res

  test("ObserveEngine unloadSequence empties the slot of an idle observation") {
    val s0: EngineState[IO] = unloadState(SequenceStatus.Idle)
    runUnload(s0, seqObsId1).map: (res, sf) =>
      assertEquals(sf.selected.gmosNorth, none)
      assertEquals(sf.selected.gmosSouth.map(_.obsId), seqObsId2.some)
      res match
        case EventResult.UserCommandResponse(_, _, Some(SeqEvent.UnloadSequence(id))) =>
          assertEquals(id, seqObsId1)
        case other                                                                    => fail(s"Unexpected result: $other")
  }

  test("ObserveEngine unloadSequence is refused while the sequence is running") {
    val s0: EngineState[IO] = unloadState(SequenceStatus.Running.Init)
    runUnload(s0, seqObsId1).map: (res, sf) =>
      assertEquals(sf.selected.gmosNorth.map(_.obsId), seqObsId1.some)
      assertEquals(sf.selected.gmosSouth.map(_.obsId), seqObsId2.some)
      res match
        case EventResult.UserCommandResponse(
              _,
              _,
              Some(SeqEvent.NotifyUser(Notification.SequenceNotIdle(id, "unload"), cid))
            ) =>
          assertEquals(id, seqObsId1)
          assertEquals(cid, clientId)
        case other => fail(s"Unexpected result: $other")
  }

  test("ObserveEngine unloadSequence is allowed while the sequence waits at the user prompt") {
    val s0: EngineState[IO] =
      unloadState(
        SequenceStatus.Running.Init
          .copy(waitingUserPrompt = SequenceStatus.IsWaitingUserPrompt.Yes)
      )
    runUnload(s0, seqObsId1).map: (res, sf) =>
      assertEquals(sf.selected.gmosNorth, none)
      assertEquals(sf.selected.gmosSouth.map(_.obsId), seqObsId2.some)
      res match
        case EventResult.UserCommandResponse(_, _, Some(SeqEvent.UnloadSequence(id))) =>
          assertEquals(id, seqObsId1)
        case other                                                                    => fail(s"Unexpected result: $other")
  }

  test("ObserveEngine unloadSequence changes nothing for an observation that is not loaded") {
    val s0: EngineState[IO] = unloadState(SequenceStatus.Idle)
    runUnload(s0, seqObsId3).map: (res, sf) =>
      assertEquals(sf.selected.gmosNorth.map(_.obsId), seqObsId1.some)
      assertEquals(sf.selected.gmosSouth.map(_.obsId), seqObsId2.some)
      res match
        case EventResult.UserCommandResponse(_, _, Some(SeqEvent.NullSeqEvent)) => ()
        case other                                                              => fail(s"Unexpected result: $other")
  }
}
