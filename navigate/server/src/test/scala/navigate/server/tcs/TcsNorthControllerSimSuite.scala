// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.IO
import cats.syntax.all.*
import lucuma.core.enums.ComaOption
import lucuma.core.enums.MountGuideOption
import lucuma.core.enums.TipTiltSource
import lucuma.core.model.M1GuideConfig
import lucuma.core.model.M2GuideConfig
import lucuma.core.model.TelescopeGuideConfig
import munit.CatsEffectSuite
import navigate.model.AltairGuideConfig
import navigate.model.AltairGuideMode
import navigate.model.AltairGuideState

class TcsNorthControllerSimSuite extends CatsEffectSuite {

  private val telescopeGuide = TelescopeGuideConfig(
    MountGuideOption.MountGuideOn,
    M1GuideConfig.M1GuideOff,
    M2GuideConfig.M2GuideOn(ComaOption.ComaOff, Set(TipTiltSource.PWFS1)),
    none,
    none
  )

  private def altairState(sim: TcsNorthControllerSim[IO]): IO[Option[AltairGuideState]] =
    sim.getGuideState.map(_.altair)

  test("The Altair state is the default until the guide is enabled with Altair") {
    for {
      sim <- TcsNorthControllerSim.build[IO]
      s0  <- altairState(sim)
      _   <- sim.enableGuide(telescopeGuide, none)
      s1  <- altairState(sim)
    } yield {
      assertEquals(s0, AltairGuideState.default.some)
      assertEquals(s1, AltairGuideState.default.some)
    }
  }

  test("The last Altair guide state is kept, and the AO loop is opened when disabling") {
    for {
      sim <- TcsNorthControllerSim.build[IO]
      _   <- sim.enableGuide(telescopeGuide,
                             AltairGuideConfig(correct = true, AltairGuideMode.Ngs(true)).some
             )
      s1  <- altairState(sim)
      // Enabling without Altair parameters does not touch the Altair state
      _   <- sim.enableGuide(telescopeGuide, none)
      s2  <- altairState(sim)
      _   <- sim.disableGuide
      s3  <- altairState(sim)
      _   <- sim.altairDisableGuide
      s4  <- altairState(sim)
    } yield {
      val closed = AltairGuideState.default
        .copy(aoLoopClosed = true, aoLoopSettled = true, oiBlend = true)
      assertEquals(s1, closed.some)
      assertEquals(s2, closed.some)
      assertEquals(s3, closed.some)
      assertEquals(s4, closed.copy(aoLoopClosed = false, aoLoopSettled = false).some)
    }
  }

  test("The laser mode parameters are reflected in the Altair state") {
    for {
      sim <- TcsNorthControllerSim.build[IO]
      _   <- sim.enableGuide(
               telescopeGuide,
               AltairGuideConfig(correct = false, AltairGuideMode.LgsP1(true)).some
             )
      s   <- altairState(sim)
    } yield assertEquals(
      s,
      AltairGuideState.default.copy(laserMode = true, lgsP1Source = true).some
    )
  }
}
