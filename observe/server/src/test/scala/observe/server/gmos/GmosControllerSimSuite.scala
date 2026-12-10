// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.gmos

import cats.effect.IO
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.Instrument
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Offset
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.util.TimeSpan
import observe.model.ObserveStage
import observe.model.dhs.ImageFileId
import observe.server.CustomMasks
import observe.server.InstrumentHandler.ElapsedTime
import observe.server.NsProgress
import observe.server.Progress
import observe.server.StepKind
import observe.server.TestCommon.*
import observe.server.TestCommon.given
import observe.server.gmos.GmosController.GmosConfig
import observe.server.gmos.GmosController.GmosSite
import observe.server.gmos.GmosNorth.given

import scala.concurrent.duration.*

/**
 * The simulated GMOS follows the detector controller: it counts the completed nods, as in
 * `AExpCount` and `BExpCount`, and reports nod and shuffle progress of the nod under way.
 */
class GmosControllerSimSuite extends munit.CatsEffectSuite:

  private val nodExposure: TimeSpan = TimeSpan.unsafeFromMicroseconds(10_000_000L)

  private val config: GmosConfig[GmosSite.North.type] =
    Gmos
      .buildConfig[IO, GmosSite.North.type](
        StepKind.NodAndShuffle(Instrument.GmosNorth),
        staticCfg1.copy(nodAndShuffle =
          GmosNodAndShuffle(
            TelescopeConfig(Offset.Zero, StepGuideState.Enabled, OffsetPurpose.Object),
            TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Sky),
            UseElectronicOffsetting.False,
            PosInt.unsafeFrom(1392),
            PosInt.unsafeFrom(2)
          ).some
        ): StaticConfig.GmosNorth,
        dynamicCfg1,
        CustomMasks.Empty
      )
      .toOption
      .get

  private val fileId: ImageFileId = ImageFileId("N20261210S0001")

  private def nodOf(progress: Progress): Option[(Int, Int)] =
    progress match
      case NsProgress(sub = sub) => (sub.cycle.value, sub.stageIndex.value).some
      case _                     => none

  private def firstProgress(gmos: GmosController[IO, GmosSite.North.type]): IO[Progress] =
    gmos.observeProgress(nodExposure, ElapsedTime(TimeSpan.Zero)).head.compile.lastOrError

  test("the first nod reports nod and shuffle progress"):
    TestControl.executeEmbed:
      for
        gmos     <- GmosControllerSim.north[IO]
        _        <- gmos.applyConfig(config)
        progress <- firstProgress(gmos)
      yield assertEquals(nodOf(progress), (0, 0).some)

  test("the first nod counts down its exposure"):
    TestControl.executeEmbed:
      for
        gmos     <- GmosControllerSim.north[IO]
        _        <- gmos.applyConfig(config)
        progress <- gmos
                      .observeProgress(nodExposure, ElapsedTime(TimeSpan.Zero))
                      .take(2)
                      .compile
                      .toList
      yield assertEquals(
        progress.map(p => (p.stage, nodOf(p))),
        List((ObserveStage.Preparing, (0, 0).some), (ObserveStage.Exposure, (0, 0).some))
      )

  test("a nod's progress names the nod under way"):
    TestControl.executeEmbed:
      for
        gmos     <- GmosControllerSim.north[IO]
        _        <- gmos.applyConfig(config)
        _        <- gmos.observe(fileId, nodExposure)
        // As Observe does, the progress starts before the second nod does.
        progress <- gmos
                      .observeProgress(nodExposure, ElapsedTime(TimeSpan.Zero))
                      .drop(1)
                      .head
                      .compile
                      .lastOrError
                      .both(IO.sleep(10.millis) *> gmos.resumePaused(nodExposure))
                      .map(_._1)
      yield assertEquals(nodOf(progress), (0, 1).some)

  test("the count of nods is of those completed"):
    TestControl.executeEmbed:
      for
        gmos  <- GmosControllerSim.north[IO]
        _     <- gmos.applyConfig(config)
        _     <- gmos.observe(fileId, nodExposure)
        _     <- gmos.resumePaused(nodExposure).replicateA_(3)
        count <- gmos.nsCount
      yield assertEquals(count, 4)
