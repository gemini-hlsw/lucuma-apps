// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.IO
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.std.Dispatcher
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.FieldLens
import lucuma.core.util.TimeSpan
import monocle.syntax.all.focus
import munit.CatsEffectSuite
import navigate.epics.TestChannel
import navigate.model.AltairConfig
import navigate.model.AltairGuideConfig
import navigate.model.AltairGuideMode
import navigate.model.AltairSfoGuideConfig
import navigate.model.AltairTtgsGuideConfig
import navigate.server.acm.CadDirective
import navigate.server.acm.CarState
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import scala.concurrent.duration.*

class AltairControllerSuite extends CatsEffectSuite {
  private given Logger[IO] = Slf4jLogger.getLoggerFromName[IO]("navigate-engine")

  private def config(mode: AltairMode): AltairConfig =
    AltairTestConfig(mode, FieldLens.In.some, AltairNdFilter.In)

  // Runs the test on a virtual clock, so the waits don't take real time
  private def altairTest(name: String, mirrorLoop: Boolean = true)(
    body: (
      AltairController[IO],
      Ref[IO, TestTcsEpicsSystem.State],
      Ref[IO, TestAltairEpicsSystem.State]
    ) => IO[Any]
  )(using munit.Location): Unit =
    altairScsTest(name, mirrorLoop)((ctrl, tcs, ao, _) => body(ctrl, tcs, ao))

  /**
   * Altair closes its loop when the TCS applies the `aoCorrect` command, and opens it when the
   * state is off, which takes a little while. Without this, the loop never changes.
   */
  private def aoLoopFollowsCorrect(
    tcs: Ref[IO, TestTcsEpicsSystem.State],
    ao:  Ref[IO, TestAltairEpicsSystem.State]
  ): IO[Nothing] =
    (IO.sleep(300.milliseconds) *>
      tcs.get.flatMap(s =>
        s.aoCorrect.value.traverse_(c => ao.update(_.copy(aoLoopRunning = c === "ON")))
      )).foreverM

  private def altairScsTest(name: String, mirrorLoop: Boolean = true)(
    body: (
      AltairController[IO],
      Ref[IO, TestTcsEpicsSystem.State],
      Ref[IO, TestAltairEpicsSystem.State],
      Ref[IO, TestScsEpicsSystem.State]
    ) => IO[Any]
  )(using munit.Location): Unit =
    test(name)(
      TestControl.executeEmbed(
        Dispatcher.parallel[IO](await = true).use { d =>
          given Dispatcher[IO] = d
          for {
            tcs  <- Ref.of[IO, TestTcsEpicsSystem.State](TestTcsEpicsSystem.defaultState)
            ao   <- Ref.of[IO, TestAltairEpicsSystem.State](TestAltairEpicsSystem.defaultState)
            scs  <- Ref.of[IO, TestScsEpicsSystem.State](TestScsEpicsSystem.defaultState)
            ctrl <- AltairController.fromEpics[IO](TestAltairEpicsSystem.build(ao),
                                                   TestTcsEpicsSystem.build(tcs),
                                                   TestScsEpicsSystem.build(scs),
                                                   5.seconds
                    )
            _    <- (if (mirrorLoop) aoLoopFollowsCorrect(tcs, ao).background else Resource.unit[IO])
                      .surround(body(ctrl, tcs, ao, scs))
          } yield ()
        }
      )
    )

  private def assertRejected(r: IO[?]): IO[Unit] =
    r.attempt.map(e => assert(e.left.exists(_.isInstanceOf[AltairController.AltairException]), e))

  altairTest("Follow is refused if Altair has not been configured") { (ctrl, tcs, _) =>
    for {
      _ <- assertRejected(ctrl.follow(true))
      s <- tcs.get
    } yield assertEquals(s.aoFollow.value, none)
  }

  altairTest("Follow and unfollow in NGS") { (ctrl, tcs, _) =>
    for {
      _  <- ctrl.configure(config(AltairMode.Ngs).some)
      _  <- ctrl.follow(true)
      s1 <- tcs.get
      _  <- ctrl.follow(false)
      s2 <- tcs.get
    } yield {
      assert(s1.aoFollow.connected)
      assertEquals(s1.aoFollow.value, "On".some)
      assertEquals(s2.aoFollow.value, "Off".some)
    }
  }

  altairTest("Follow in LGS") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      _ <- ctrl.follow(true)
      s <- tcs.get
    } yield assertEquals(s.aoFollow.value, "On".some)
  }

  altairTest("NGS does not set the sensor up again if it already is") { (ctrl, _, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      s <- ao.get
    } yield {
      assertEquals(s.useLaserWfs, none)
      assertEquals(s.initWfs, none)
    }
  }

  altairTest("Force sets the sensor up again even if it already is") { (ctrl, _, ao) =>
    for {
      _ <- ctrl.configure(AltairTestConfig(AltairMode.Ngs, none, AltairNdFilter.Out, true).some)
      s <- ao.get
    } yield {
      assertEquals(s.useLaserWfs, false.some)
      assertEquals(s.initWfs, false.some)
    }
  }

  altairTest("Configuring selects the beam splitter after the neutral density filter") {
    (ctrl, _, ao) =>
      for {
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        s <- ao.get
      } yield {
        assertEquals(s.beamSplitter, AltairTestConfig.beamSplitter.some)
        assertEquals(s.commands, List("calibrationSourceOff", "ngsNdFilter", "beamSplitter"))
      }
  }

  altairTest("Waiting for the control matrix fails if Altair rejected it") { (ctrl, tcs, ao) =>
    for {
      _ <- ao.update(_.copy(matrixPrepState = CarState.ERROR, matrixPrepMess = "x out of range"))
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      e <- ctrl.awaitControlMatrix.attempt
      s <- tcs.get
      a <- ao.get
    } yield {
      assert(
        e.left.exists(x =>
          x.isInstanceOf[AltairController.AltairException] &&
            x.getMessage.contains("x out of range")
        ),
        e
      )
      // Configuring does not fail, everything was applied
      assertEquals(a.commands, List("calibrationSourceOff", "ngsNdFilter", "beamSplitter"))
      assertEquals(s.targetFilter.shortcircuit.value, "Open".some)
    }
  }

  altairTest("Waiting for the control matrix waits while Altair prepares it") { (ctrl, _, ao) =>
    for {
      _  <- ctrl.configure(config(AltairMode.Ngs).some)
      _  <- ao.update(_.copy(matrixPrepState = CarState.BUSY))
      f  <- ctrl.awaitControlMatrix.start
      _  <- IO.sleep(30.seconds)
      r1 <- f.join.timeoutTo(1.second, IO.pure(none[Any]))
      _  <- ao.update(_.copy(matrixPrepState = CarState.IDLE))
      r2 <- f.joinWithNever
    } yield {
      assertEquals(r1, none)
      assertEquals(r2, ())
    }
  }

  altairTest("Waiting for the control matrix fails if Altair never finishes") { (ctrl, _, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ao.update(_.copy(matrixPrepState = CarState.BUSY))
      _ <- assertRejected(ctrl.awaitControlMatrix)
    } yield ()
  }

  altairTest("Waiting for the control matrix does nothing if Altair is not used") { (ctrl, _, ao) =>
    for {
      _ <- ao.update(_.copy(matrixPrepState = CarState.ERROR))
      _ <- ctrl.configure(none)
      _ <- ctrl.awaitControlMatrix
    } yield ()
  }

  private val ngsGuide: AltairGuideConfig =
    AltairGuideConfig(true, AltairGuideMode.Ngs(false))

  private val lgsGuide: AltairGuideConfig =
    AltairGuideConfig(
      true,
      AltairGuideMode.Lgs(
        AltairTtgsGuideConfig(15.5.some).some,
        AltairSfoGuideConfig(TimeSpan.unsafeFromMicroseconds(2000).some).some
      )
    )

  private val lgsDerivedGuide: AltairGuideConfig =
    AltairGuideConfig(
      true,
      AltairGuideMode.Lgs(AltairTtgsGuideConfig(none).some, AltairSfoGuideConfig(none).some)
    )

  private val lgsP1Guide: AltairGuideConfig =
    AltairGuideConfig(true, AltairGuideMode.LgsP1(true))

  altairTest("Enabling the guide fails if Altair has not been configured") { (ctrl, _, _) =>
    assertRejected(ctrl.enableGuide(ngsGuide, IO.unit))
  }

  altairTest("Enabling the guide in NGS mode accepts the NGS parameters") { (ctrl, _, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ctrl.enableGuide(ngsGuide, IO.unit)
      _ <- ctrl.startLgsCorrections(ngsGuide)
    } yield ()
  }

  altairTest("Enabling the guide in LGS mode accepts the LGS parameters") { (ctrl, _, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      _ <- ctrl.enableGuide(lgsGuide, IO.unit)
      _ <- ctrl.startLgsCorrections(lgsGuide)
    } yield ()
  }

  altairTest("Enabling the guide in LGS mode derives what is left out from the guide star") {
    (ctrl, _, _) =>
      for {
        _ <- ctrl.configure(config(AltairMode.Lgs).some)
        _ <- ctrl.enableGuide(lgsDerivedGuide, IO.unit)
        _ <- ctrl.startLgsCorrections(lgsDerivedGuide)
      } yield ()
  }

  altairTest("Enabling the guide in LGS with P1 mode accepts the LGS with P1 parameters") {
    (ctrl, _, _) =>
      for {
        _ <- ctrl.configure(config(AltairMode.LgsP1).some)
        _ <- ctrl.enableGuide(lgsP1Guide, IO.unit)
        _ <- ctrl.startLgsCorrections(lgsP1Guide)
      } yield ()
  }

  altairTest("The guide parameters must be for the configured Altair mode") { (ctrl, _, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- assertRejected(ctrl.enableGuide(lgsGuide, IO.unit))
      _ <- assertRejected(ctrl.startLgsCorrections(lgsP1Guide))
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      _ <- assertRejected(ctrl.enableGuide(ngsGuide, IO.unit))
    } yield ()
  }

  private val ngsGuideOff: AltairGuideConfig =
    AltairGuideConfig(false, AltairGuideMode.Ngs(false))

  altairTest("Enabling the guide in NGS stops the guiding, flattens and closes the loop") {
    (ctrl, tcs, ao) =>
      for {
        _       <- ctrl.configure(config(AltairMode.Ngs).some)
        _       <- tcs.update(_.copy(aoFlatten = TestChannel.State.default))
        seen    <- Ref.of[IO, List[(Option[String], Option[String])]](Nil)
        stop     = tcs.get.flatMap(s => seen.update(_ :+ ((s.aoCorrect.value, s.aoFlatten.value))))
        _       <- ctrl.enableGuide(ngsGuide, stop)
        stopped <- seen.get
        st      <- tcs.get
        as      <- ao.get
      } yield {
        // The guiding was stopped before the mirror was flattened and the loop closed
        assertEquals(stopped, List((none[String], none[String])))
        assertEquals(st.aoFlatten.value, "1".some)
        assertEquals(st.aoCorrect.value, "ON".some)
        assertEquals(st.aoCorrectMatrix.value, "0".some)
        assertEquals(st.aoCorrectGains.value, "0".some)
        assert(as.aoLoopRunning)
      }
  }

  altairTest("Enabling the guide in NGS leaves the loop alone if it is already closed") {
    (ctrl, tcs, ao) =>
      for {
        _    <- ctrl.configure(config(AltairMode.Ngs).some)
        _    <- ao.update(_.copy(aoLoopRunning = true))
        seen <- Ref.of[IO, Int](0)
        _    <- ctrl.enableGuide(ngsGuide, seen.update(_ + 1))
        n    <- seen.get
        s    <- tcs.get
      } yield {
        assertEquals(n, 0)
        assertEquals(s.aoCorrect.value, none)
      }
  }

  altairTest("Enabling the guide in NGS without correcting opens the loop if it is closed") {
    (ctrl, tcs, ao) =>
      for {
        _    <- ctrl.configure(config(AltairMode.Ngs).some)
        _    <- ao.update(_.copy(aoLoopRunning = true))
        _    <- tcs.update(_.copy(aoFlatten = TestChannel.State.default))
        seen <- Ref.of[IO, Int](0)
        _    <- ctrl.enableGuide(ngsGuideOff, seen.update(_ + 1))
        n    <- seen.get
        s    <- tcs.get
        as   <- ao.get
      } yield {
        assertEquals(n, 0)
        assertEquals(s.aoCorrect.value, "OFF".some)
        assertEquals(s.aoFlatten.value, "1".some)
        assert(!as.aoLoopRunning)
      }
  }

  altairTest("Enabling the guide in NGS without correcting does nothing if the loop is open") {
    (ctrl, tcs, _) =>
      for {
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        _ <- ctrl.enableGuide(ngsGuideOff, IO.unit)
        s <- tcs.get
      } yield assertEquals(s.aoCorrect.value, none)
  }

  private def ms(v: Long): TimeSpan = TimeSpan.unsafeFromMicroseconds(v * 1000L)

  altairTest("Closing the loop prepares the control matrix with the magnitude of the AO exposure") {
    (ctrl, tcs, _) =>
      for {
        _    <- ctrl.configure(config(AltairMode.Ngs).some)
        seen <- Ref.of[IO, List[Option[String]]](Nil)
        stop  = tcs.get.flatMap(s => seen.update(_ :+ s.aoCmMagnitude.value))
        _    <- ctrl.enableGuide(ngsGuide.copy(aoExposure = ms(10).some), stop)
        s    <- tcs.get
        st   <- seen.get
      } yield {
        // The matrix was prepared before the guiding was stopped, and the rest of its parameters
        // are the ones of the configuration
        assertEquals(st, List("14.0".some))
        assertEquals(s.aoCmMagnitude.value, "14.0".some)
        assertEquals(s.aoCmSeeing.value, AltairTestConfig.seeing.toString.some)
        assertEquals(s.aoCmWindSpeed.value, AltairTestConfig.windSpeed.toString.some)
        assertEquals(s.aoCorrect.value, "ON".some)
      }
  }

  altairTest("Closing the loop derives the AO exposure from the magnitude if it is not given") {
    (ctrl, tcs, ao) =>
      List(
        (14.0, "14.0"), // an exposure that TCC has for the magnitude
        (13.5, "11.0"), // TCC only has them for whole magnitudes, the others get the shortest
        (18.0, "11.0")
      ).traverse_ { (magnitude, expected) =>
        for {
          _ <- ao.update(_.copy(aoLoopRunning = false))
          _ <- ctrl.configure(config(AltairMode.Ngs).copy(guideStarMagnitude = magnitude).some)
          _ <- ctrl.enableGuide(ngsGuide, IO.unit)
          s <- tcs.get
        } yield assertEquals(s.aoCmMagnitude.value, expected.some, s"magnitude $magnitude")
      }
  }

  altairTest("The control matrix is not prepared again if the loop is already closed") {
    (ctrl, tcs, ao) =>
      for {
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        _ <- ao.update(_.copy(aoLoopRunning = true))
        _ <- ctrl.enableGuide(ngsGuide.copy(aoExposure = ms(20).some), IO.unit)
        s <- tcs.get
      } yield assertEquals(s.aoCmMagnitude.value, AltairTestConfig.guideStarMagnitude.toString.some)
  }

  altairTest("Closing the loop fails if the control matrix preparation failed") { (ctrl, tcs, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ao.update(_.copy(matrixPrepState = CarState.ERROR, matrixPrepMess = "bad"))
      _ <- assertRejected(ctrl.enableGuide(ngsGuide, IO.unit))
      s <- tcs.get
    } yield assertEquals(s.aoCorrect.value, none)
  }

  altairTest("Closing the loop fails if it does not close in time", mirrorLoop = false) {
    (ctrl, _, _) =>
      for {
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        _ <- assertRejected(ctrl.enableGuide(ngsGuide, IO.unit))
      } yield ()
  }

  altairTest("Closing the loop fails if the mirror does not flatten in time") { (ctrl, _, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ao.update(_.copy(flattenBusy = true))
      _ <- assertRejected(ctrl.enableGuide(ngsGuide, IO.unit))
    } yield ()
  }

  altairTest("The loop is not closed in LGS yet") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      _ <- ctrl.enableGuide(lgsGuide, IO.unit)
      s <- tcs.get
    } yield assertEquals(s.aoCorrect.value, none)
  }

  altairTest("Disabling the guide opens the loop in NGS and flattens the mirror") {
    (ctrl, tcs, ao) =>
      for {
        _  <- ctrl.configure(config(AltairMode.Ngs).some)
        _  <- ao.update(_.copy(aoLoopRunning = true))
        _  <- tcs.update(_.copy(aoFlatten = TestChannel.State.default))
        _  <- ctrl.disableGuide
        s  <- tcs.get
        as <- ao.get
      } yield {
        assertEquals(s.aoCorrect.value, "OFF".some)
        assertEquals(s.aoFlatten.value, "1".some)
        assert(!as.aoLoopRunning)
      }
  }

  altairTest("Disabling the guide does nothing if the loop is open") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- tcs.update(_.copy(aoFlatten = TestChannel.State.default))
      _ <- ctrl.disableGuide
      s <- tcs.get
    } yield {
      assertEquals(s.aoCorrect.value, none)
      assertEquals(s.aoFlatten.value, none)
    }
  }

  altairTest("Disabling the guide leaves Altair alone if the observation does not use it") {
    (ctrl, tcs, ao) =>
      for {
        _  <- ctrl.configure(config(AltairMode.Ngs).some)
        _  <- ctrl.configure(none)
        _  <- ao.update(_.copy(aoLoopRunning = true))
        _  <- ctrl.disableGuide
        s  <- tcs.get
        as <- ao.get
      } yield {
        assertEquals(s.aoCorrect.value, none)
        assert(as.aoLoopRunning)
      }
  }

  altairTest("Disabling the guide leaves the loop closed if the mode is not NGS or not known") {
    (ctrl, tcs, ao) =>
      for {
        _  <- ao.update(_.copy(aoLoopRunning = true))
        _  <- ctrl.disableGuide
        s1 <- tcs.get
        _  <- ctrl.configure(config(AltairMode.Lgs).some)
        _  <- ctrl.disableGuide
        s2 <- tcs.get
      } yield {
        assertEquals(s1.aoCorrect.value, none)
        assertEquals(s2.aoCorrect.value, none)
      }
  }

  altairScsTest("The M2 deadband is set, also when Altair is not used") { (ctrl, _, ao, scs) =>
    for {
      _  <- ctrl.configure(none)
      s1 <- scs.get
      s2 <- ao.get
      _  <- ctrl.configure(config(AltairMode.Ngs).some)
      s3 <- scs.get
    } yield {
      assertEquals(s1.deadband.value, "50.0".some)
      assertEquals(s1.deadbandDir.value, CadDirective.START.some)
      assertEquals(s2.commands, Nil)
      assertEquals(s3.deadband.value, "50.0".some)
    }
  }

  altairTest("Altair enables the target filter with the settings that limit the offset speed") {
    (ctrl, tcs, _) =>
      for {
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        s <- tcs.get
      } yield {
        assertEquals(s.targetFilter.bandwidth.value, "200.0".some)
        assertEquals(s.targetFilter.maxVelocity.value, "2.0".some)
        assertEquals(s.targetFilter.grabRadius.value, "0.1".some)
        assertEquals(s.targetFilter.shortcircuit.value, "Open".some)
      }
  }

  altairTest("LGS with P1 disables the target filter") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ctrl.configure(config(AltairMode.LgsP1).some)
      s <- tcs.get
    } yield assertEquals(s.targetFilter.shortcircuit.value, "Closed".some)
  }

  altairTest("Restoring the target filter enables it again in NGS") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- tcs.update(_.focus(_.targetFilter.shortcircuit.value).replace("Closed".some))
      _ <- ctrl.restoreTargetFilter
      s <- tcs.get
    } yield assertEquals(s.targetFilter.shortcircuit.value, "Open".some)
  }

  altairTest("Restoring the target filter keeps it disabled in LGS with P1") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.LgsP1).some)
      _ <- tcs.update(_.focus(_.targetFilter.shortcircuit.value).replace("Open".some))
      _ <- ctrl.restoreTargetFilter
      s <- tcs.get
    } yield assertEquals(s.targetFilter.shortcircuit.value, "Closed".some)
  }

  altairTest("Restoring the target filter does nothing if Altair is not in use") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(none)
      _ <- ctrl.restoreTargetFilter
      s <- tcs.get
    } yield assertEquals(s.targetFilter.shortcircuit.value, none)
  }

  altairTest("The target filter is not touched when Altair is not used") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(none)
      s <- tcs.get
    } yield assertEquals(s.targetFilter.shortcircuit.value, none)
  }

  altairTest("The mirror is flattened when Altair is configured, and not otherwise") {
    (ctrl, tcs, _) =>
      for {
        _  <- ctrl.configure(none)
        s1 <- tcs.get
        _  <- ctrl.configure(config(AltairMode.Ngs).some)
        s2 <- tcs.get
      } yield {
        assertEquals(s1.aoFlatten.value, none)
        assertEquals(s2.aoFlatten.value, "1".some)
      }
  }

  altairTest("NGS prepares the control matrix with the guide star position and the parameters") {
    (ctrl, tcs, _) =>
      for {
        _ <- tcs.update(_.focus(_.aoDemandX.value).replace(1.5.some))
        _ <- tcs.update(_.focus(_.aoDemandY.value).replace((-2.5).some))
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        s <- tcs.get
      } yield {
        assertEquals(s.aoCmX.value, "1.5".some)
        assertEquals(s.aoCmY.value, "-2.5".some)
        assertEquals(s.aoCmSeeing.value, AltairTestConfig.seeing.toString.some)
        assertEquals(s.aoCmMagnitude.value, AltairTestConfig.guideStarMagnitude.toString.some)
        assertEquals(s.aoCmWindSpeed.value, AltairTestConfig.windSpeed.toString.some)
      }
  }

  altairTest("LGS prepares the control matrix with the guide star at the center") { (ctrl, tcs, _) =>
    for {
      _ <- tcs.update(_.focus(_.aoDemandX.value).replace(1.5.some))
      _ <- tcs.update(_.focus(_.aoDemandY.value).replace((-2.5).some))
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      s <- tcs.get
    } yield {
      assertEquals(s.aoCmX.value, "0.0".some)
      assertEquals(s.aoCmY.value, "0.0".some)
    }
  }

  altairTest("Configuring moves the ADC for the demanded rotator position and zenith distance") {
    (ctrl, tcs, _) =>
      for {
        _ <- tcs.update(_.focus(_.demandRotator.value).replace((-90.0).some))
        _ <- tcs.update(_.focus(_.demandElevation.value).replace("60:30:00.0".some))
        _ <- ctrl.configure(config(AltairMode.Ngs).some)
        s <- tcs.get
      } yield {
        assertEquals(s.aoDeployAdc.value, "IN".some)
        // The rotator position is never negative, and the wavelength goes in nanometers
        assertEquals(s.aoAdcRotator.value, "270.0".some)
        assertEquals(s.aoAdcZenithDist.value, "29.5".some)
        assertEquals(s.aoAdcWavelength.value, "500.0".some)
        assertEquals(s.aoAdcAdjust.value, "ON".some)
      }
  }

  altairTest("The ADC is taken out and not adjusted if the configuration says so") {
    (ctrl, tcs, _) =>
      for {
        _ <- ctrl.configure(
               config(AltairMode.Ngs).copy(deployAdc = false, adjustAdc = false).some
             )
        s <- tcs.get
      } yield {
        assertEquals(s.aoDeployAdc.value, "OUT".some)
        assertEquals(s.aoAdcAdjust.value, "OFF".some)
      }
  }

  altairTest("Nothing is applied to the TCS when there is no Altair configuration") {
    (ctrl, tcs, ao) =>
      for {
        _  <- ctrl.configure(none)
        s  <- tcs.get
        as <- ao.get
      } yield {
        assertEquals(s.aoCmX.value, none)
        assertEquals(s.aoDeployAdc.value, none)
        assertEquals(as.commands, Nil)
      }
  }

  // REL-4159: the probe must never be commanded in LGS with P1, in either direction
  altairTest("Follow is refused in LGS with P1, in both directions") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.LgsP1).some)
      _ <- assertRejected(ctrl.follow(true))
      _ <- assertRejected(ctrl.follow(false))
      s <- tcs.get
    } yield assertEquals(s.aoFollow.value, none)
  }

  altairTest("Follow is refused after Altair stops being used") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ctrl.configure(none)
      _ <- assertRejected(ctrl.follow(true))
      s <- tcs.get
    } yield assertEquals(s.aoFollow.value, none)
  }

  altairTest("Unpark turns on the mirror voltage and opens the shutters") { (ctrl, tcs, ao) =>
    for {
      _  <- ctrl.unpark
      s  <- tcs.get
      as <- ao.get
    } yield {
      assertEquals(as.commands, List("deformableMirrorVoltageOn"))
      assert(s.aoEntShutter.connected)
      assert(s.aoExitShutter.connected)
      assertEquals(s.aoEntShutter.value, "Open".some)
      assertEquals(s.aoExitShutter.value, "Open".some)
    }
  }

  altairTest("Unpark does not need Altair to be configured, or in any mode") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      _ <- ctrl.unpark
      s <- tcs.get
    } yield assertEquals(s.aoEntShutter.value, "Open".some)
  }

  altairTest("Park in NGS stops following and parks") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ctrl.park
      s <- tcs.get
    } yield {
      assertEquals(s.aoFollow.value, "Off".some)
      assert(s.aoPark.connected)
      assertEquals(s.aoPark.value, "1".some)
    }
  }

  altairTest("Park waits for the probe to stop") { (ctrl, tcs, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ao.update(_.copy(wfsPositionBusy = true))
      _ <- (IO.sleep(3.seconds) *> ao.update(_.copy(wfsPositionBusy = false))).start
      _ <- ctrl.park
      s <- tcs.get
    } yield assertEquals(s.aoPark.value, "1".some)
  }

  altairTest("Park fails, without parking, if the probe does not stop") { (ctrl, tcs, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ao.update(_.copy(wfsPositionBusy = true))
      _ <- assertRejected(ctrl.park)
      s <- tcs.get
    } yield assertEquals(s.aoPark.value, none)
  }

  altairTest("Park fails, without parking, if Altair does not go idle") { (ctrl, tcs, ao) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Ngs).some)
      _ <- ao.update(_.copy(busy = true))
      _ <- assertRejected(ctrl.park)
      s <- tcs.get
    } yield assertEquals(s.aoPark.value, none)
  }

  altairTest("Park is not supported yet in LGS") { (ctrl, tcs, _) =>
    for {
      _ <- ctrl.configure(config(AltairMode.Lgs).some)
      _ <- assertRejected(ctrl.park)
      s <- tcs.get
    } yield {
      assertEquals(s.aoFollow.value, none)
      assertEquals(s.aoPark.value, none)
    }
  }

  altairTest("Park is refused if Altair has not been configured") { (ctrl, tcs, _) =>
    for {
      _ <- assertRejected(ctrl.park)
      s <- tcs.get
    } yield assertEquals(s.aoPark.value, none)
  }
}
