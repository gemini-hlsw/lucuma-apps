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
        PosInt.unsafeFrom(2)
      ).some
    )

  private def singleStep(
    stepConfig:   StepConfig,
    observeClass: ObserveClass
  ): Atom[DynamicConfig.GmosNorth] =
    Atom(
      Atom.Id.fromUuid(UUID.randomUUID()),
      none,
      NonEmptyList.one(
        Step(
          stepId(1),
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

  private def recordingTcs(nods: Ref[IO, Vector[Nod]]): TcsNorthController[IO] =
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

  /** Runs a one step sequence to its end, giving its final status and the nods it made. */
  private def run(
    acquisition: Option[Atom[DynamicConfig.GmosNorth]],
    science:     List[Atom[DynamicConfig.GmosNorth]]
  ): IO[(Option[SequenceStatus], Vector[Nod])] =
    TestControl.executeEmbed:
      for
        nods     <- Ref.of[IO, Vector[Nod]](Vector.empty)
        odb      <-
          TestOdbProxy.buildGmosNorth[IO](seqObsId1, nodAndShuffleStatic, acquisition, science)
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
        states   <- SignallingRef.of[IO, Option[SequenceStatus]](none)
        status   <- oe
                      .eventResultStream(s0)
                      .evalTap(oe.notifyODB(_).void)
                      .evalMap((_, s) => states.set(s.sequences.get(seqObsId1).map(_.seq.status)))
                      .compile
                      .drain
                      .background
                      .use: _ =>
                        oe.startSequence(seqObsId1, user, observer, clientId, RunOverride.Override) *>
                          states.discrete.filter(_.exists(isFinished)).head.compile.lastOrError
        made     <- nods.get
      yield (status, made)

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
      assertEquals(nods, cycle ++ cycle)

  test("a nod and shuffle dark does not nod"):
    run(none, List(singleStep(StepConfig.Dark, ObserveClass.NightCal))).map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      assertEquals(nods, Vector.empty)

  // Seqexec refused the flats and arcs of a nod and shuffle sequence.
  test("a flat of a nod and shuffle sequence runs as a plain exposure"):
    val flat: StepConfig =
      StepConfig.Gcal(
        StepConfig.Gcal.Lamp.fromContinuum(GcalContinuum.QuartzHalogen5W),
        GcalFilter.None,
        GcalDiffuser.Visible,
        GcalShutter.Open
      )
    run(none, List(singleStep(flat, ObserveClass.NightCal))).map: (status, nods) =>
      assertEquals(status, SequenceStatus.Completed.some)
      assertEquals(nods, Vector.empty)
