// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.gmos

import cats.data.NonEmptyList
import cats.data.NonEmptySet
import cats.effect.IO
import cats.effect.Ref
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import fs2.concurrent.SignallingRef
import lucuma.core.enums.Breakpoint
import lucuma.core.enums.ExecutionEnvironment
import lucuma.core.enums.GcalContinuum
import lucuma.core.enums.GcalDiffuser
import lucuma.core.enums.GcalFilter
import lucuma.core.enums.GcalShutter
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.Site
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Offset
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.refined.auto.*
import lucuma.core.syntax.all.*
import lucuma.core.util.TimeSpan
import observe.common.test.*
import observe.model.ActionType
import observe.model.ClientId
import observe.model.CurrentConditions
import observe.model.Observer
import observe.model.SequenceStatus
import observe.model.enums.NodAndShuffleStage
import observe.model.enums.NodAndShuffleStage.*
import observe.model.enums.RunOverride
import observe.server.EngineState
import observe.server.ODBSequencesLoader
import observe.server.ObserveEngine
import observe.server.ObserveEngineImpl
import observe.server.TestCommon
import observe.server.engine.Engine
import observe.server.engine.user
import observe.server.odb.TestOdbProxy
import observe.server.tcs.TcsController.InstrumentOffset
import observe.server.tcs.TcsController.Subsystem
import observe.server.tcs.TcsNorthController
import observe.server.tcs.TcsNorthController.TcsNorthConfig
import observe.server.tcs.toOffset

import java.util.UUID
import scala.concurrent.duration.*

/** Runs the steps of a nod and shuffle sequence in the simulator, recording the telescope nods. */
class GmosNodAndShuffleRunSuite extends TestCommon:
  import TestCommon.*

  private case class Nod(stage: NodAndShuffleStage, offset: Offset, guided: Boolean)

  private val clientId: ClientId = ClientId(UUID.randomUUID())
  private val observer: Observer = Observer("Joe".refined)

  private val offsetA: Offset = Offset(0.arcsec.p, 0.arcsec.q)
  private val offsetB: Offset = Offset(0.arcsec.p, 15.arcsec.q)

  // Nod to sky: guided on the object, frozen on sky.
  private val nodAndShuffleStatic: StaticConfig.GmosNorth =
    staticCfg1.copy(nodAndShuffle =
      GmosNodAndShuffle(
        TelescopeConfig(offsetA, StepGuideState.Enabled, OffsetPurpose.Object),
        TelescopeConfig(offsetB, StepGuideState.Disabled, OffsetPurpose.Sky),
        UseElectronicOffsetting.False,
        PosInt.unsafeFrom(1392),
        PosInt.unsafeFrom(3)
      ).some
    )

  private def singleStep(
    stepConfig:   StepConfig,
    observeClass: ObserveClass,
    id:           Step.Id = stepId(1)
  ): Atom[DynamicConfig.GmosNorth] =
    Atom(
      Atom.Id.fromUuid(UUID.randomUUID()),
      none,
      NonEmptyList.one(
        Step(
          id,
          DynamicConfig.GmosNorth.exposure.replace(TimeSpan.unsafeFromMicroseconds(60_000_000L))(
            dynamicCfg1
          ),
          stepConfig,
          telescopeCfg1,
          StepEstimate.Zero,
          observeClass,
          Breakpoint.Disabled
        )
      )
    )

  private def recordingTcs(nods: SignallingRef[IO, Vector[Nod]]): TcsNorthController[IO] =
    new TcsNorthController[IO]:
      override def applyConfig(
        subsystems: NonEmptySet[Subsystem],
        tc:         TcsNorthConfig
      ): IO[Unit] = IO.unit

      override def notifyObserveStart: IO[Unit] = IO.unit

      override def notifyObserveEnd: IO[Unit] = IO.unit

      override def nod(
        subsystems: NonEmptySet[Subsystem],
        tcsConfig:  TcsNorthConfig
      )(stage: NodAndShuffleStage, offset: InstrumentOffset, guided: Boolean): IO[Unit] =
        nods.update(_ :+ Nod(stage, offset.toOffset, guided))

  /** What a test does to a running sequence: act on the engine and wait for its states. */
  private case class Driver(
    engine: ObserveEngine[IO],
    odb:    TestOdbProxy[IO],
    nods:   SignallingRef[IO, Vector[Nod]],
    states: SignallingRef[IO, Option[EngineState[IO]]]
  ):
    def await(until: EngineState[IO] => Boolean): IO[Unit] =
      states.discrete.unNone.filter(until).head.compile.drain

    def awaitNods(count: Int): IO[Unit] =
      nods.discrete.filter(_.length >= count).head.compile.drain

    val awaitFirstNod: IO[Unit] = awaitNods(1)

    val awaitFinished: IO[Unit] =
      await(_.sequences.get(seqObsId1).exists(sequence => isFinished(sequence.seq.status)))

    val awaitPaused: IO[Unit] =
      await:
        _.sequences
          .get(seqObsId1)
          .exists:
            _.seq.currentExecution.execution
              .exists(action => action.kind === ActionType.Observe && action.state.runState.paused)

  /** Starts a one step sequence and, once `script` is done, gives its status and its nods. */
  private def runWith(
    acquisition:   Option[Atom[DynamicConfig.GmosNorth]],
    science:       List[Atom[DynamicConfig.GmosNorth]],
    stepStopDelay: FiniteDuration = Duration.Zero
  )(script: Driver => IO[Unit]): IO[(Option[SequenceStatus], Vector[Nod])] =
    TestControl.executeEmbed:
      for
        nods     <- SignallingRef.of[IO, Vector[Nod]](Vector.empty)
        odb      <-
          TestOdbProxy.buildGmosNorth[IO](
            seqObsId1,
            nodAndShuffleStatic,
            acquisition,
            science,
            stepStopDelay = stepStopDelay
          )
        gmos     <- GmosControllerSim.north[IO]
        services <- defaultServices.map:
                      _.copy(odb = odb, gmosNorth = gmos, tcsNorth = recordingTcs(nods))
        oseq     <- odb.read(seqObsId1)
        s0        = ODBSequencesLoader
                      .loadSequenceMod[IO](
                        None,
                        oseq,
                        EngineState.instrumentLoaded(Instrument.GmosNorth)
                      )
                      .apply(EngineState.default[IO])
        rc       <- Ref.of[IO, CurrentConditions](CurrentConditions.Default)
        tr       <-
          ObserveEngine.createTranslator(Site.GN, services, rc, ExecutionEnvironment.Development)
        eng      <- Engine.build[IO](ObserveEngine.onStepComplete[IO](services.odb, tr))
        oe        = new ObserveEngineImpl[IO](eng, services, defaultSettings, tr, rc)
        states   <- SignallingRef.of[IO, Option[EngineState[IO]]](none)
        _        <- oe
                      .eventResultStream(s0)
                      .evalTap(oe.notifyODB(_).void)
                      .evalMap((_, s) => states.set(s.some))
                      .compile
                      .drain
                      .background
                      .use: _ =>
                        oe.startSequence(seqObsId1, user, observer, clientId, RunOverride.Override) *>
                          script(Driver(oe, odb, nods, states))
        last     <- states.get
        made     <- nods.get
      yield (last.flatMap(_.sequences.get(seqObsId1)).map(_.seq.status), made)

  /** Runs a one step sequence to its end, giving its final status and the nods it made. */
  private def run(
    acquisition: Option[Atom[DynamicConfig.GmosNorth]],
    science:     List[Atom[DynamicConfig.GmosNorth]]
  ): IO[(Option[SequenceStatus], Vector[Nod])] =
    runWith(acquisition, science)(_.awaitFinished)

  private val scienceStep: List[Atom[DynamicConfig.GmosNorth]] =
    List(singleStep(StepConfig.Science, ObserveClass.Science))

  private val cycleStages: Vector[NodAndShuffleStage] = Vector(StageB, StageA, StageA, StageB)

  test("a science step nods B, A, A, B in each cycle, guiding as each position says"):
    run(none, List(singleStep(StepConfig.Science, ObserveClass.Science))).map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      val cycle: Vector[Nod] =
        Vector(
          Nod(StageB, offsetB, guided = false),
          Nod(StageA, offsetA, guided = true),
          Nod(StageA, offsetA, guided = true),
          Nod(StageB, offsetB, guided = false)
        )
      assertEquals(nods, cycle ++ cycle ++ cycle)

  test("a nod and shuffle dark does not nod"):
    run(none, List(singleStep(StepConfig.Dark, ObserveClass.NightCal))).map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      assertEquals(nods, Vector.empty)

  private val flat: StepConfig =
    StepConfig.Gcal(
      StepConfig.Gcal.Lamp.fromContinuum(GcalContinuum.QuartzHalogen5W),
      GcalFilter.None,
      GcalDiffuser.Visible,
      GcalShutter.Open
    )

  // Seqexec refused the flats and arcs of a nod and shuffle sequence.
  test("a flat of a nod and shuffle sequence runs as a plain exposure"):
    run(none, List(singleStep(flat, ObserveClass.NightCal))).map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      assertEquals(nods, Vector.empty)

  test("a pause at the end of the cycle waits for the four nods of the cycle"):
    runWith(none, scienceStep): driver =>
      driver.awaitFirstNod *>
        driver.engine.pauseExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitPaused
    .map: (_, nods) =>
      assertEquals(nods.map(_.stage), cycleStages)

  test("resuming after a pause at the end of the cycle goes on with the next cycle"):
    runWith(none, scienceStep): driver =>
      driver.awaitFirstNod *>
        driver.engine.pauseExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitPaused *>
        driver.engine.resumeExposure(seqObsId1, observer, user) *>
        driver.awaitFinished
    .map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      assertEquals(nods.map(_.stage), cycleStages ++ cycleStages ++ cycleStages)

  test("a stop at the end of the cycle ends the step after the four nods of the cycle"):
    runWith(none, scienceStep): driver =>
      driver.awaitFirstNod *>
        driver.engine.stopExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitFinished
    .map: (_, nods) =>
      assertEquals(nods.map(_.stage), cycleStages)

  test("resuming after an immediate pause goes on with the nod it was in"):
    runWith(none, scienceStep): driver =>
      driver.awaitFirstNod *>
        driver.engine.pauseExposure(seqObsId1, observer, user, graceful = false) *>
        driver.awaitPaused *>
        driver.engine.resumeExposure(seqObsId1, observer, user) *>
        driver.awaitFinished
    .map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      // The nod it was paused in may be made again on resuming.
      assert(nods.map(_.stage).endsWith(cycleStages ++ cycleStages ++ cycleStages), nods)
      assert(nods.length <= 3 * cycleStages.length + 1, nods)

  test("a stop at the end of the cycle also waits after the step was paused and resumed"):
    runWith(none, scienceStep): driver =>
      driver.awaitFirstNod *>
        driver.engine.pauseExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitPaused *>
        driver.engine.resumeExposure(seqObsId1, observer, user) *>
        // The second nod of the second cycle.
        driver.awaitNods(6) *>
        driver.engine.stopExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitFinished
    .map: (_, nods) =>
      assertEquals(nods.map(_.stage), cycleStages ++ cycleStages)

  test("the ODB is told of a stop at the end of the cycle when it happens, not when it is asked"):
    Ref
      .of[IO, List[TestOdbProxy.OdbEvent]](Nil)
      .flatMap: beforeCycleEnd =>
        runWith(none, scienceStep): driver =>
          driver.awaitFirstNod *>
            driver.engine.stopExposure(seqObsId1, observer, user, graceful = true) *>
            driver.awaitNods(3) *>
            driver.odb.outCapture.flatMap(beforeCycleEnd.set) *>
            driver.awaitFinished *>
            driver.odb.outCapture.flatMap: atEnd =>
              beforeCycleEnd.get.map: before =>
                assert(!before.contains(TestOdbProxy.StepStop(seqObsId1)), before)
                assertEquals(atEnd.count(_ == TestOdbProxy.StepStop(seqObsId1)), 1, atEnd)
        .void

  test("the ODB is told of a stop at the end of the cycle asked while the step is paused"):
    runWith(none, scienceStep): driver =>
      driver.awaitFirstNod *>
        driver.engine.pauseExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitPaused *>
        driver.engine.stopExposure(seqObsId1, observer, user, graceful = true) *>
        driver.awaitFinished *>
        driver.odb.outCapture.map: events =>
          assertEquals(events.count(_ == TestOdbProxy.StepStop(seqObsId1)), 1, events)
          assert(
            events.indexOf(TestOdbProxy.StepStop(seqObsId1)) <
              events.indexOf(TestOdbProxy.StepEndStep(seqObsId1)),
            events
          )
    .void

  test("a stop asked while a pause is under way ends the step, even with a slow ODB"):
    runWith(none, scienceStep, stepStopDelay = 1.second): driver =>
      driver.awaitFirstNod *>
        // Into the exposure, where the simulator pauses at once.
        IO.sleep(2000.millis) *>
        driver.engine.pauseExposure(seqObsId1, observer, user, graceful = false) *>
        driver.engine.stopExposure(seqObsId1, observer, user, graceful = false) *>
        // The pause ends while the ODB is being told of the stop.
        driver.awaitPaused *>
        driver.awaitFinished *>
        driver.odb.outCapture.map: events =>
          assertEquals(events.count(_ == TestOdbProxy.StepStop(seqObsId1)), 1, events)
    .void

  test("a stop does not reach the next step when its step ends while the ODB is told"):
    val flats: List[Atom[DynamicConfig.GmosNorth]] =
      List(stepId(1), stepId(2)).map(singleStep(flat, ObserveClass.NightCal, _))
    runWith(none, flats, stepStopDelay = 4000.millis): driver =>
      driver.await:
        _.sequences
          .get(seqObsId1)
          .exists:
            _.seq.currentExecution.execution
              .exists(action => action.kind === ActionType.Observe && action.state.runState.started)
      *>
        // Into the readout that ends the 60 seconds exposure.
        IO.sleep(63000.millis) *>
        driver.engine.stopExposure(seqObsId1, observer, user, graceful = false) *>
        driver.awaitFinished
    .map: (status, _) =>
      assertEquals(status, SequenceStatus.Completed.some)
