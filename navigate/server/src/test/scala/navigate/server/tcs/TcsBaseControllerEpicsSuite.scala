// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.IO
import cats.effect.Ref
import cats.effect.std.Dispatcher
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import lucuma.core.enums
import lucuma.core.enums.AltairMode
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.ComaOption
import lucuma.core.enums.FieldLens
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.Instrument
import lucuma.core.enums.M1Source
import lucuma.core.enums.MountGuideOption
import lucuma.core.enums.Site
import lucuma.core.enums.TipTiltSource
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Epoch
import lucuma.core.math.HourAngle
import lucuma.core.math.Offset
import lucuma.core.math.Parallax
import lucuma.core.math.ProperMotion
import lucuma.core.math.RadialVelocity
import lucuma.core.math.Wavelength
import lucuma.core.model.Ephemeris
import lucuma.core.model.GuideConfig
import lucuma.core.model.IntPercent
import lucuma.core.model.M1GuideConfig
import lucuma.core.model.M2GuideConfig
import lucuma.core.model.M2GuideConfig.M2GuideOn
import lucuma.core.model.ProbeGuide
import lucuma.core.model.ProgramReference
import lucuma.core.model.TelescopeGuideConfig
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.navigate.LightSource
import monocle.Focus
import monocle.Getter
import monocle.Lens
import monocle.syntax.all.*
import mouse.boolean.given
import munit.CatsEffectSuite
import navigate.epics.TestChannel
import navigate.model.AcMechsState
import navigate.model.AcWindow
import navigate.model.AltairConfig
import navigate.model.AltairGuideConfig
import navigate.model.AltairGuideMode
import navigate.model.AltairGuideState
import navigate.model.AutoparkAowfs
import navigate.model.AutoparkGems
import navigate.model.AutoparkOiwfs
import navigate.model.AutoparkPwfs1
import navigate.model.AutoparkPwfs2
import navigate.model.BafflesConfig
import navigate.model.Distance
import navigate.model.EnclosureState
import navigate.model.FocalPlaneOffset
import navigate.model.FocalPlaneOffset.DeltaX
import navigate.model.FocalPlaneOffset.DeltaY
import navigate.model.GuideState
import navigate.model.GuiderConfig
import navigate.model.GuidersQualityValues
import navigate.model.HandsetAdjustment
import navigate.model.InstrumentSpecifics
import navigate.model.LightPath
import navigate.model.MechSystemState
import navigate.model.Origin
import navigate.model.PwfsMechsState
import navigate.model.ResetPointing
import navigate.model.RestoreM1Figure
import navigate.model.RotatorAngle
import navigate.model.RotatorAngle.*
import navigate.model.RotatorTrackConfig
import navigate.model.RotatorTrackingMode
import navigate.model.ShortcircuitMountFilter
import navigate.model.ShortcircuitTargetFilter
import navigate.model.SlewOptions
import navigate.model.StopGuide
import navigate.model.Target
import navigate.model.Target.EphemerisTarget
import navigate.model.Target.SiderealTarget
import navigate.model.TcsConfig
import navigate.model.TelescopeState
import navigate.model.TrackingConfig
import navigate.model.ZeroChopThrow
import navigate.model.ZeroGuideOffset
import navigate.model.ZeroInstrumentOffset
import navigate.model.ZeroMountDiffTrack
import navigate.model.ZeroMountOffset
import navigate.model.ZeroSourceDiffTrack
import navigate.model.ZeroSourceOffset
import navigate.model.enums.AcFilter
import navigate.model.enums.AcLens
import navigate.model.enums.AcNdFilter
import navigate.model.enums.CentralBafflePosition
import navigate.model.enums.DeployableBafflePosition
import navigate.model.enums.DomeMode
import navigate.model.enums.FollowStatus
import navigate.model.enums.FollowStatus.Following
import navigate.model.enums.FollowStatus.NotFollowing
import navigate.model.enums.LightSink
import navigate.model.enums.OiwfsWavelength
import navigate.model.enums.ParkStatus
import navigate.model.enums.ParkStatus.NotParked
import navigate.model.enums.ParkStatus.Parked
import navigate.model.enums.PwfsFieldStop
import navigate.model.enums.PwfsFilter
import navigate.model.enums.QlMode
import navigate.model.enums.ShutterMode
import navigate.model.enums.VirtualTelescope
import navigate.server.ApplyCommandResult
import navigate.server.acm.CadDirective
import navigate.server.acm.Encoder.*
import navigate.server.epicsdata
import navigate.server.epicsdata.BinaryOnOff
import navigate.server.epicsdata.BinaryOnOffCapitalized
import navigate.server.epicsdata.BinaryYesNo
import navigate.server.tcs.EpicsSystems.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.FiniteDuration
import scala.concurrent.duration.SECONDS

import TcsBaseController.*
import TcsBaseControllerEpics.WfsGuideStates
import TestTcsEpicsSystem.EnclosureStateChannelsState
import TestTcsEpicsSystem.GuideConfigState
import TestTcsEpicsSystem.FocalPlaneOffsetCommandState
import TestTcsEpicsSystem.ProbeState
import TestTcsEpicsSystem.ProbeTrackingState
import TestTcsEpicsSystem.ProbeTrackingStateState
import TestTcsEpicsSystem.State
import TestTcsEpicsSystem.TargetChannelsState
import TestTcsEpicsSystem.WfsChannelState
import TestTcsEpicsSystem.WfsObserveChannelState
import encoders.given

class TcsBaseControllerEpicsSuite extends CatsEffectSuite {

  private val DefaultTimeout: FiniteDuration = FiniteDuration(1, TimeUnit.SECONDS)

  private val Tolerance: Double = 1e-6

  private def compareDouble(a: Double, b: Double): Boolean = Math.abs(a - b) < Tolerance

  private given Logger[IO] = Slf4jLogger.getLoggerFromName[IO]("navigate-engine")

  // Runs the test on a virtual clock, so the controller's settle times, timeouts and fixed waits
  // don't take real time, with a Dispatcher scoped to the test.
  private def epicsTest(
    name: String
  )(body: Dispatcher[IO] ?=> IO[Any])(using munit.Location): Unit =
    test(name)(
      TestControl.executeEmbed(Dispatcher.parallel[IO](await = true).use(d => body(using d).void))
    )

  epicsTest("Mount commands") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.mcsPark
      _         <- ctr.mcsFollow(enable = true)
      rs        <- st.tcs.get
    } yield {
      assert(rs.telescopeParkDir.connected)
      assertEquals(rs.telescopeParkDir.value.get, CadDirective.MARK)
      assert(rs.mountFollow.connected)
      assertEquals(rs.mountFollow.value.get, BinaryOnOff.On.tag)
    }
  }

  epicsTest("SCS commands") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.scsFollow(enable = true)
      rs        <- st.tcs.get
    } yield {
      assert(rs.m2Follow.connected)
      assertEquals(rs.m2Follow.value.get, BinaryOnOff.On.tag)
    }
  }

  epicsTest("Rotator commands") {
    val testAngle = RotatorAngle.fromDoubleDegrees(123.456)

    for {
      (st, ctr) <- createController()
      _         <- ctr.rotPark
      _         <- ctr.rotFollow(enable = true)
      _         <- ctr.rotStop(useBrakes = true)
      _         <- ctr.rotMove(testAngle)
      rs        <- st.tcs.get
    } yield {
      assert(rs.rotParkDir.connected)
      assertEquals(rs.rotParkDir.value.get, CadDirective.MARK)
      assert(rs.rotFollow.connected)
      assertEquals(Enumerated[BinaryOnOff].unsafeFromTag(rs.rotFollow.value.get), BinaryOnOff.On)
      assert(rs.rotStopBrake.connected)
      assertEquals(Enumerated[BinaryYesNo].unsafeFromTag(rs.rotStopBrake.value.get),
                   BinaryYesNo.Yes
      )
      assert(rs.rotMoveAngle.connected)
      assert(compareDouble(rs.rotMoveAngle.value.get.toDouble, testAngle.toDoubleDegrees))
    }

  }

  epicsTest("Enclosure commands") {
    val testHeight   = 12345.6
    val testVentEast = 0.3
    val testVentWest = 0.2
    val shutterMode  = ShutterMode.Tracking(Distance.fromBigDecimalMillimeters(testHeight))

    for {
      (st, ctr) <- createController()
      _         <- ctr.ecsEnableDome(DomeMode.MinVibration)
      _         <- ctr.ecsEnableShutters(shutterMode)
      _         <- ctr.ecsMoveEastVentGate(IntPercent.unsafeFrom((testVentEast * 100.0).toInt))
      // The east vent gate reaches its position, so the west gate move must keep it there
      _         <- st.ecs.update(
                     _.focus(_.eastVentGatePos).replace(TestChannel.State.of(testVentEast * 100.0))
                   )
      _         <- ctr.ecsMoveWestVentGate(IntPercent.unsafeFrom((testVentWest * 100.0).toInt))
      rs        <- st.tcs.get
    } yield {
      assert(rs.enclosure.ecsDomeMode.connected)
      assert(rs.enclosure.ecsShutterMode.connected)
      assert(rs.enclosure.ecsSlitHeight.connected)
      assert(rs.enclosure.ecsDomeEnable.connected)
      assert(rs.enclosure.ecsShutterEnable.connected)
      assert(rs.enclosure.ecsVentGateEast.connected)
      assert(rs.enclosure.ecsVentGateWest.connected)
      assertEquals(rs.enclosure.ecsDomeMode.value.flatMap(Enumerated[DomeMode].fromTag),
                   DomeMode.MinVibration.some
      )
      assertEquals(rs.enclosure.ecsShutterMode.value, shutterMode.tag.some)
      assert(rs.enclosure.ecsSlitHeight.value.exists(x => compareDouble(x.toDouble, testHeight)))
      assertEquals(rs.enclosure.ecsDomeEnable.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.enclosure.ecsShutterEnable.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assert(
        rs.enclosure.ecsVentGateEast.value.exists(x => compareDouble(x.toDouble, testVentEast))
      )
      assert(
        rs.enclosure.ecsVentGateWest.value.exists(x => compareDouble(x.toDouble, testVentWest))
      )
    }
  }

  private def gnConfig(
    altair: Option[AltairConfig],
    aowfs:  Option[GuiderConfig],
    pwfs2:  Option[GuiderConfig]
  ): TcsConfig = {
    val target = SiderealTarget(
      objectName = "base",
      wavelength = Wavelength.fromIntPicometers(400 * 1000),
      coordinates = Coordinates.Zero,
      epoch = Epoch.J2000,
      properMotion = none,
      radialVelocity = none,
      parallax = none
    )

    TcsConfig(
      target,
      InstrumentSpecifics(Angle.Angle0, Distance.Zero, "gnirs", Origin(Angle.Angle0, Angle.Angle0)),
      None,
      pwfs2,
      None,
      RotatorTrackConfig(Angle.Angle0, RotatorTrackingMode.Tracking),
      LightSink.Gnirs,
      None,
      None,
      altair,
      aowfs
    )
  }

  // A slew with Altair, at GN. The AO star goes in the PWFS2 parameters if Altair is in NGS mode.
  private def altairSlew(
    altair: Option[AltairConfig],
    aowfs:  Option[GuiderConfig],
    pwfs2:  Option[GuiderConfig]
  )(using
    Dispatcher[IO]
  ): IO[(StateRefs[IO], TestTcsEpicsSystem.State, TestAltairEpicsSystem.State)] = {
    val noOptions = SlewOptions(
      ZeroChopThrow(false),
      ZeroSourceOffset(false),
      ZeroSourceDiffTrack(false),
      ZeroMountOffset(false),
      ZeroMountDiffTrack(false),
      ShortcircuitTargetFilter(false),
      ShortcircuitMountFilter(false),
      ResetPointing(false),
      StopGuide(false),
      ZeroGuideOffset(false),
      ZeroInstrumentOffset(false),
      AutoparkPwfs1(false),
      AutoparkPwfs2(false),
      AutoparkOiwfs(false),
      AutoparkGems(false),
      AutoparkAowfs(false),
      RestoreM1Figure(false)
    )

    for {
      (st, ctr) <- createController(Site.GN)
      _         <- st.ags.update(
                     _.focus(_.gnirsPort.value)
                       .replace(3.some)
                       .focus(_.aoParked.value)
                       .replace(1.some)
                       .focus(_.p2Parked.value)
                       .replace(1.some)
                       .focus(_.sfParked.value)
                       .replace(1.some)
                   )
      _         <- ctr.slew(
                     noOptions,
                     gnConfig(altair, aowfs, pwfs2)
                   )
      tcs       <- st.tcs.get
      ao        <- st.altair.get
    } yield (st, tcs, ao)
  }

  private def aoStar(name: String, ra: String): SiderealTarget = SiderealTarget(
    objectName = name,
    wavelength = Wavelength.fromIntPicometers(800 * 1000),
    coordinates =
      Coordinates.fromHmsDms.getOption(s"$ra +00:00:01.000000").getOrElse(Coordinates.Zero),
    epoch = Epoch.J2000,
    properMotion = none,
    radialVelocity = none,
    parallax = none
  )

  private val ngsAltair =
    AltairTestConfig(AltairMode.Ngs, FieldLens.In.some, AltairNdFilter.In)

  private def aoNgsConfig: TcsConfig =
    gnConfig(ngsAltair.some,
             GuiderConfig(aoStar("aoStar", "00:00:00.000000"), TrackingConfig.noTracking).some,
             none
    )

  epicsTest("TCS config sets the AO flag on with Altair and off without it") {
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- ctr.tcsConfig(aoNgsConfig)(GuideConfig.defaultGuideConfig)
      on        <- st.tcs.get.map(_.useAo.value)
      _         <- ctr.tcsConfig(gnConfig(none, none, none))(GuideConfig.defaultGuideConfig)
      off       <- st.tcs.get.map(_.useAo.value)
    } yield {
      assertEquals(on, "Yes".some)
      assertEquals(off, "No".some)
    }
  }

  epicsTest("TCS config at GS sets the AO flag off") {
    for {
      (st, ctr) <- createController(Site.GS)
      _         <- ctr.tcsConfig(gnConfig(none, none, none))(GuideConfig.defaultGuideConfig)
      s         <- st.tcs.get
    } yield assertEquals(s.useAo.value, "No".some)
  }

  epicsTest("Slew without Altair clears the AO flag left on by a previous configuration") {
    val noOptions = SlewOptions(
      ZeroChopThrow(false),
      ZeroSourceOffset(false),
      ZeroSourceDiffTrack(false),
      ZeroMountOffset(false),
      ZeroMountDiffTrack(false),
      ShortcircuitTargetFilter(false),
      ShortcircuitMountFilter(false),
      ResetPointing(false),
      StopGuide(false),
      ZeroGuideOffset(false),
      ZeroInstrumentOffset(false),
      AutoparkPwfs1(false),
      AutoparkPwfs2(false),
      AutoparkOiwfs(false),
      AutoparkGems(false),
      AutoparkAowfs(false),
      RestoreM1Figure(false)
    )
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- st.ags.update(_.focus(_.gnirsPort.value).replace(3.some))
      _         <- ctr.slew(noOptions, aoNgsConfig)
      on        <- st.tcs.get.map(_.useAo.value)
      _         <- ctr.slew(noOptions, gnConfig(none, none, none))
      off       <- st.tcs.get.map(_.useAo.value)
    } yield {
      assertEquals(on, "Yes".some)
      assertEquals(off, "No".some)
    }
  }

  epicsTest("Slew sets the file where the M1 figure is saved, AO or non AO") {
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- st.ags.update(_.focus(_.gnirsPort.value).replace(3.some))
      _         <- ctr.slew(SlewOptions.default, aoNgsConfig)
      ao        <- st.tcs.get.map(_.m1Cmds.saveModelFile.value)
      _         <- ctr.slew(SlewOptions.default, gnConfig(none, none, none))
      nonAo     <- st.tcs.get.map(_.m1Cmds.saveModelFile.value)
    } yield {
      assertEquals(ao, "AO".some)
      assertEquals(nonAo, "non-AO".some)
    }
  }

  epicsTest("Slew at GS sets the M1 figure to be saved as non AO") {
    for {
      (st, ctr) <- createController(Site.GS)
      _         <- st.ags.update(_.focus(_.gnirsPort.value).replace(3.some))
      _         <- ctr.slew(SlewOptions.default, gnConfig(none, none, none))
      s         <- st.tcs.get
    } yield assertEquals(s.m1Cmds.saveModelFile.value, "non-AO".some)
  }

  epicsTest("TCS config and restore target do not change the M1 models") {
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- ctr.tcsConfig(aoNgsConfig)(GuideConfig.defaultGuideConfig)
      _         <- ctr.restoreTarget(gnConfig(none, none, none))
      s         <- st.tcs.get
    } yield {
      assertEquals(s.m1Cmds.saveModelFile.value, none)
      assertEquals(s.m1Cmds.loadModelFile.value, none)
    }
  }

  // Runs a slew with the given saved M1 model in the TCS, and returns the model that was restored
  private def slewRestoring(
    config:  TcsConfig,
    restore: Boolean,
    name:    String,
    valid:   String
  )(using Dispatcher[IO]): IO[(Option[String], Option[String])] =
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- st.ags.update(_.focus(_.gnirsPort.value).replace(3.some))
      _         <- st.tcs.update(
                     _.focus(_.m1Cmds.savedModelName.value)
                       .replace(name.some)
                       .focus(_.m1Cmds.savedModelValid.value)
                       .replace(valid.some)
                   )
      _         <- ctr.slew(SlewOptions.default.copy(restoreM1Figure = RestoreM1Figure(restore)), config)
      s         <- st.tcs.get
    } yield (s.m1Cmds.loadModelFile.value, s.m1Cmds.saveModelFile.value)

  epicsTest("Slew restores the non AO figure if the option is set") {
    slewRestoring(gnConfig(none, none, none), true, "AO", "Valid").map { (loaded, saved) =>
      assertEquals(loaded, "non-AO".some)
      assertEquals(saved, "non-AO".some)
    }
  }

  epicsTest("Slew does not restore the figure if the option is not set") {
    slewRestoring(gnConfig(none, none, none), false, "AO", "Valid").map { (loaded, saved) =>
      assertEquals(loaded, none)
      assertEquals(saved, "non-AO".some)
    }
  }

  epicsTest("Slew does not restore the figure if the saved model is already non AO") {
    slewRestoring(gnConfig(none, none, none), true, "non-AO", "Valid").map((loaded, _) =>
      assertEquals(loaded, none)
    )
  }

  epicsTest("Slew does not restore the figure if the saved model is not valid") {
    slewRestoring(gnConfig(none, none, none), true, "AO", "Invalid").map((loaded, _) =>
      assertEquals(loaded, none)
    )
  }

  epicsTest("Slew with Altair does not restore the figure, and saves it as AO") {
    slewRestoring(aoNgsConfig, true, "non-AO", "Valid").map { (loaded, saved) =>
      assertEquals(loaded, none)
      assertEquals(saved, "AO".some)
    }
  }

  epicsTest("Restore target sets the AO flag as the configuration says") {
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- ctr.restoreTarget(aoNgsConfig)
      on        <- st.tcs.get.map(_.useAo.value)
      _         <- ctr.restoreTarget(gnConfig(none, none, none))
      off       <- st.tcs.get.map(_.useAo.value)
    } yield {
      assertEquals(on, "Yes".some)
      assertEquals(off, "No".some)
    }
  }

  epicsTest("Slew with Altair in NGS mode uses the AO star as PWFS2 target") {
    val aoTracking    = TrackingConfig(true, false, true, false)
    val pwfs2Tracking = TrackingConfig(false, true, false, true)
    val altair        = AltairTestConfig(AltairMode.Ngs, FieldLens.In.some, AltairNdFilter.In)

    altairSlew(
      altair.some,
      GuiderConfig(aoStar("aoStar", "00:00:00.000000"), aoTracking).some,
      GuiderConfig(aoStar("pwfs2Star", "01:00:00.000000"), pwfs2Tracking).some
    ).map { case (_, tcs, ao) =>
      assertEquals(tcs.useAo.value, "Yes".some)
      assertEquals(tcs.aoFieldLens.value, "FLENS".some)
      assertEquals(tcs.aoFieldLensPrepare.value, "1".some)
      // The light goes through the AO system
      assertEquals(tcs.aoFoldMech.position.value, "IN".some)
      assertEquals(tcs.pwfs2Target.objectName.value, "aoStar".some)
      // The wavelength of the AO star is the fixed one of TCC (GAOS), not the one of a PWFS2 filter
      assertEquals(tcs.wavelPwfs2.value.flatMap(_.toDoubleOption), 0.7.some)
      assertEquals(
        tcs.pwfs2Tracking.nodAchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
        BinaryOnOff.On.some
      )
      assertEquals(
        tcs.pwfs2Tracking.nodAchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
        BinaryOnOff.Off.some
      )
      assertEquals(ao.ngsNdFilter, AltairNdFilter.In.some)
      assertEquals(ao.lgsNdFilter, none)
      // It is already in NGS
      assertEquals(ao.commands, List("calibrationSourceOff", "ngsNdFilter", "beamSplitter"))
    }
  }

  epicsTest(
    "Slew with Altair in NGS mode on auto uses the field lens for the guide star separation"
  ) {
    val altair =
      AltairTestConfig(AltairMode.Ngs, none, AltairNdFilter.Out)

    // 1 hour from the base, far more than the 1 arcsecond threshold
    altairSlew(altair.some,
               GuiderConfig(aoStar("far", "01:00:00.000000"), TrackingConfig.noTracking).some,
               none
    ).map { case (_, tcs, _) =>
      assertEquals(tcs.aoFieldLens.value, "FLENS".some)
    } *>
      // Almost on the base
      altairSlew(altair.some,
                 GuiderConfig(aoStar("near", "00:00:00.000000"), TrackingConfig.noTracking).some,
                 none
      ).map { case (_, tcs, _) =>
        assertEquals(tcs.aoFieldLens.value, "PARK".some)
        assertEquals(tcs.aoFieldLensPrepare.value, "0".some)
      }
  }

  epicsTest("Slew with Altair in LGS mode uses the AO star, when given, instead of the PWFS2 one") {
    val altair =
      AltairTestConfig(AltairMode.Lgs, none, AltairNdFilter.Out)

    altairSlew(
      altair.some,
      GuiderConfig(aoStar("aoStar", "00:00:00.000000"),
                   TrackingConfig(true, true, true, true)
      ).some,
      GuiderConfig(aoStar("pwfs2Star", "01:00:00.000000"), TrackingConfig.noTracking).some
    ).map { case (_, tcs, ao) =>
      assertEquals(tcs.useAo.value, "Yes".some)
      assertEquals(tcs.aoFieldLens.value, "FLENS".some)
      assertEquals(tcs.pwfs2Target.objectName.value, "aoStar".some)
      assertEquals(ao.useLaserWfs, true.some)
      assertEquals(ao.initWfs, true.some)
      assertEquals(ao.lgsNdFilter, AltairNdFilter.Out.some)
      assertEquals(ao.ngsNdFilter, none)
      assertEquals(
        ao.commands,
        List("useLaserWfs", "initWfs", "calibrationSourceOff", "lgsNdFilter", "beamSplitter")
      )
    }
  }

  epicsTest("Slew with Altair in LGS mode without AO star turns the AO tracking off") {
    val altair =
      AltairTestConfig(AltairMode.Lgs, none, AltairNdFilter.Out)

    altairSlew(
      altair.some,
      none,
      GuiderConfig(aoStar("pwfs2Star", "01:00:00.000000"),
                   TrackingConfig(true, true, true, true)
      ).some
    ).map { case (_, tcs, _) =>
      assertEquals(tcs.useAo.value, "Yes".some)
      assertNotEquals(tcs.pwfs2Target.objectName.value, "pwfs2Star".some)
      assertEquals(
        tcs.pwfs2Tracking.nodAchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
        BinaryOnOff.Off.some
      )
    }
  }

  epicsTest("Slew without Altair clears the AO flag and leaves Altair alone") {
    altairSlew(none, none, none).map { case (_, tcs, ao) =>
      assertEquals(tcs.useAo.value, "No".some)
      assertNotEquals(tcs.aoFoldMech.position.value, "IN".some)
      assertEquals(ao.commands, Nil)
    }
  }

  epicsTest("Slew command") {
    val targetRa  = "17:01:00.000000"
    val targetDec = "-21:10:59.999999"

    val target = SiderealTarget(
      objectName = "dummy",
      wavelength = Wavelength.fromIntPicometers(400 * 1000),
      coordinates =
        Coordinates.fromHmsDms.getOption(s"$targetRa $targetDec").getOrElse(Coordinates.Zero),
      epoch = Epoch.J2000,
      properMotion = ProperMotion(ProperMotion.μasyRA(1000), ProperMotion.μasyDec(2000)).some,
      radialVelocity = RadialVelocity.fromMetersPerSecond.getOption(BigDecimal.decimal(3000)),
      parallax = Parallax.fromMicroarcseconds(4000).some
    )

    val pwfs1Target = SiderealTarget(
      objectName = "pwfs1Dummy",
      wavelength = Wavelength.fromIntPicometers(550 * 1000),
      coordinates =
        Coordinates.fromHmsDms.getOption("17:00:58.75 -21:10:00.5").getOrElse(Coordinates.Zero),
      epoch = Epoch.J2000,
      properMotion = none,
      radialVelocity = none,
      parallax = none
    )

    val pwfs2Target = EphemerisTarget(
      objectName = "pwfs2Dummy",
      wavelength = Wavelength.fromIntPicometers(800 * 1000),
      ephemerisKey = Ephemeris.Key.AsteroidNew("S/1990 A45")
    )

    val oiwfsTarget = SiderealTarget(
      objectName = "oiwfsDummy",
      wavelength = Wavelength.fromIntPicometers(600 * 1000),
      coordinates = Coordinates.fromHmsDms
        .getOption("17:00:59.999999 -21:10:00.000001")
        .getOrElse(Coordinates.Zero),
      epoch = Epoch.J2000,
      properMotion = none,
      radialVelocity = none,
      parallax = none
    )

    def checkTracking(obtained: ProbeTrackingState, expected: TrackingConfig): Unit = {
      assert(obtained.nodAchopA.connected)
      assert(obtained.nodAchopB.connected)
      assert(obtained.nodBchopA.connected)
      assert(obtained.nodBchopB.connected)
      assertEquals(obtained.nodAchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   expected.nodAchopA.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      assertEquals(obtained.nodAchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   expected.nodAchopB.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      assertEquals(obtained.nodBchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   expected.nodBchopA.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      assertEquals(obtained.nodBchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   expected.nodBchopB.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
    }

    val wfsTracking = TrackingConfig(true, false, false, true)

    val programLabel = ProgramReference.fromString.getOption("G-2025B-0001-Q")
    val slewOptions  = SlewOptions(
      ZeroChopThrow(true),
      ZeroSourceOffset(false),
      ZeroSourceDiffTrack(true),
      ZeroMountOffset(false),
      ZeroMountDiffTrack(true),
      ShortcircuitTargetFilter(false),
      ShortcircuitMountFilter(true),
      ResetPointing(false),
      StopGuide(true),
      ZeroGuideOffset(false),
      ZeroInstrumentOffset(true),
      AutoparkPwfs1(false),
      AutoparkPwfs2(true),
      AutoparkOiwfs(false),
      AutoparkGems(true),
      AutoparkAowfs(false),
      RestoreM1Figure(false)
    )

    val instrumentSpecifics: InstrumentSpecifics = InstrumentSpecifics(
      iaa = Angle.fromDoubleDegrees(123.45),
      focusOffset = Distance.fromLongMicrometers(2344),
      agName = "gmos",
      origin = Origin(Angle.fromMicroarcseconds(4567), Angle.fromMicroarcseconds(-8901))
    )
    val m2Baffles                                =
      BafflesConfig.ManualConfig(CentralBafflePosition.Open, DeployableBafflePosition.Visible)

    for {
      (st, ctr) <- createController()
      _         <- ctr.slew(
                     slewOptions,
                     TcsConfig(
                       target,
                       instrumentSpecifics,
                       GuiderConfig(pwfs1Target, wfsTracking).some,
                       GuiderConfig(pwfs2Target, wfsTracking).some,
                       GuiderConfig(oiwfsTarget, wfsTracking).some,
                       RotatorTrackConfig(Angle.Angle90, RotatorTrackingMode.Tracking),
                       LightSink.GmosNorth,
                       m2Baffles.some,
                       programLabel,
                       None,
                       None
                     )
                   )
      rs        <- st.tcs.get
    } yield {
      assertEquals(rs.programId.value, programLabel.map(_.label))
      // Targets
      checkTarget(rs.sourceA, target)
      checkTarget(rs.pwfs1Target, pwfs1Target)
      checkTarget(rs.oiwfsTarget, oiwfsTarget)
      assert(rs.pwfs2Target.objectName.connected)
      assert(rs.pwfs2Target.ephemerisFile.connected)
      assert(rs.wavelPwfs2.connected)
      assertEquals(rs.pwfs2Target.objectName.value, pwfs2Target.objectName.some)
      assertEquals(rs.pwfs2Target.ephemerisFile.value, "AsteroidNew_S%2F1990+A45.eph".some)

      // WFS probe tracking
      checkTracking(rs.pwfs1Tracking, wfsTracking)
      checkTracking(rs.pwfs2Tracking, wfsTracking)
      checkTracking(rs.oiwfsTracking, wfsTracking)

      rs.wavelSourceA.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No Source A wavelength set"))(v =>
          assertEqualsDouble(
            v,
            target.wavelength.map(_.toMicrometers.value.value.toDouble).getOrElse(0.0),
            1e-6
          )
        )
      rs.wavelOiwfs.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No OIWFS wavelength set"))(v =>
          assertEqualsDouble(v,
                             OiwfsWavelength.GmosOiwfs.wavel.toMicrometers.value.value.toDouble,
                             1e-6
          )
        )

      // Slew Options
      assert(rs.slew.zeroChopThrow.connected)
      assert(rs.slew.zeroSourceOffset.connected)
      assert(rs.slew.zeroSourceDiffTrack.connected)
      assert(rs.slew.zeroMountOffset.connected)
      assert(rs.slew.zeroMountDiffTrack.connected)
      assert(rs.slew.shortcircuitTargetFilter.connected)
      assert(rs.slew.shortcircuitMountFilter.connected)
      assert(rs.slew.resetPointing.connected)
      assert(rs.slew.stopGuide.connected)
      assert(rs.slew.zeroGuideOffset.connected)
      assert(rs.slew.zeroInstrumentOffset.connected)
      assert(rs.slew.autoparkPwfs1.connected)
      assert(rs.slew.autoparkPwfs2.connected)
      assert(rs.slew.autoparkOiwfs.connected)
      assert(rs.slew.autoparkGems.connected)
      assert(rs.slew.autoparkAowfs.connected)
      assertEquals(rs.slew.zeroChopThrow.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.zeroSourceOffset.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.zeroSourceDiffTrack.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.zeroMountOffset.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.zeroMountDiffTrack.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(
        rs.slew.shortcircuitTargetFilter.value.flatMap(Enumerated[BinaryOnOff].fromTag),
        BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.shortcircuitMountFilter.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.resetPointing.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.stopGuide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.zeroGuideOffset.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.zeroInstrumentOffset.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.autoparkPwfs1.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.autoparkPwfs2.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.autoparkOiwfs.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assertEquals(rs.slew.autoparkGems.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(rs.slew.autoparkAowfs.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )

      // Instrument Specifics
      assert(
        rs.rotator.iaa.value.exists(x =>
          compareDouble(x.toDouble, instrumentSpecifics.iaa.toDoubleDegrees)
        )
      )
      assert(
        rs.focusOffset.value.exists(x =>
          compareDouble(x.toDouble, instrumentSpecifics.focusOffset.toMillimeters.value.toDouble)
        )
      )
      assert(
        rs.origin.xa.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.x.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.xb.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.x.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.xc.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.x.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.ya.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.y.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.yb.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.y.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.yc.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.y.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )

      // Rotator configuration
      assert(rs.rotator.ipa.connected)
      assert(rs.rotator.system.connected)
      assert(rs.rotator.equinox.connected)
      assert(
        rs.rotator.ipa.value.exists(x => compareDouble(x.toDouble, Angle.Angle90.toDoubleDegrees))
      )
      assert(rs.rotator.system.value.exists(_ === SystemDefault))
      assert(rs.rotator.equinox.value.exists(_ === EquinoxDefault))

      // OIWFS selection
      assert(rs.oiwfsSelect.oiwfsName.connected)
      assert(rs.oiwfsSelect.output.connected)
      assert(rs.oiwfsSelect.oiwfsName.value.exists(_ === "GMOS"))
      assert(rs.oiwfsSelect.output.value.exists(_ === "WFS"))

      // M2 baffles
      assert(rs.m2Baffles.deployBaffle.connected)
      assertEquals(rs.m2Baffles.deployBaffle.value, m2Baffles.deployable.encode[String].some)
      assert(rs.m2Baffles.centralBaffle.connected)
      assertEquals(rs.m2Baffles.centralBaffle.value, m2Baffles.central.encode[String].some)

      // Focus offset
      assert(rs.focusOffset.connected)
      assertEquals(rs.focusOffset.value.flatMap(_.toDoubleOption),
                   instrumentSpecifics.focusOffset.toMillimeters.value.toDouble.some
      )
      assert(rs.focusOffsetB.connected)
      assertEquals(rs.focusOffsetB.value.flatMap(_.toDoubleOption), 0.0.some)

    }
  }

  epicsTest("InstrumentSpecifics command") {
    val instrumentSpecifics: InstrumentSpecifics = InstrumentSpecifics(
      iaa = Angle.fromDoubleDegrees(123.45),
      focusOffset = Distance.fromLongMicrometers(2344),
      agName = "gmos",
      origin = Origin(Angle.fromMicroarcseconds(4567), Angle.fromMicroarcseconds(-8901))
    )

    for {
      (st, ctr) <- createController()
      _         <- ctr.instrumentSpecifics(instrumentSpecifics)
      rs        <- st.tcs.get
    } yield {
      assert(
        rs.rotator.iaa.value.exists(x =>
          compareDouble(x.toDouble, instrumentSpecifics.iaa.toDoubleDegrees)
        )
      )
      assert(
        rs.focusOffset.value.exists(x =>
          compareDouble(x.toDouble, instrumentSpecifics.focusOffset.toMillimeters.value.toDouble)
        )
      )
      assert(
        rs.origin.xa.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.x.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.xb.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.x.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.xc.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.x.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.ya.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.y.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.yb.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.y.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
      assert(
        rs.origin.yc.value.exists(x =>
          compareDouble(
            x.toDouble,
            instrumentSpecifics.origin.y.toLengthInFocalPlane.toMillimeters.value.toDouble
          )
        )
      )
    }
  }

  private def checkTarget(obtained: TargetChannelsState, expected: SiderealTarget): Unit = {
    assert(obtained.objectName.connected)
    assert(obtained.brightness.connected)
    assert(obtained.coord1.connected)
    assert(obtained.coord2.connected)
    assert(obtained.properMotion1.connected)
    assert(obtained.properMotion2.connected)
    assert(obtained.epoch.connected)
    assert(obtained.equinox.connected)
    assert(obtained.parallax.connected)
    assert(obtained.radialVelocity.connected)
    assert(obtained.coordSystem.connected)
    assert(obtained.ephemerisFile.connected)
    assertEquals(obtained.objectName.value, expected.objectName.some)
    assertEquals(
      obtained.coord1.value,
      Some(HourAngle.fromStringHMS.reverseGet(expected.coordinates.ra.toHourAngle))
    )
    assertEquals(
      obtained.coord2.value,
      Some(Angle.fromStringSignedDMS.reverseGet(expected.coordinates.dec.toAngle))
    )
    assert(
      obtained.epoch.value.exists(x => compareDouble(x.toDouble, expected.epoch.epochYear))
    )
    assertEquals(obtained.coordSystem.value, SystemDefault.some)
    assertEquals(obtained.ephemerisFile.value, "".some)

    // Proper motion
    assert(
      obtained.properMotion1.value.exists(x =>
        compareDouble(x.toDouble * 1000.0 * 15.0 * Math.cos(expected.coordinates.dec.toRadians),
                      expected.properMotion.map(_.ra.masy.value.toDouble).orEmpty
        )
      )
    )
    assert(
      obtained.properMotion2.value.exists(x =>
        compareDouble(x.toDouble * 1000.0,
                      expected.properMotion.map(_.dec.masy.value.toDouble).orEmpty
        )
      )
    )
    assert(
      obtained.parallax.value.exists(x =>
        compareDouble(x.toDouble * 1000.0, expected.parallax.map(_.mas.value.toDouble).orEmpty)
      )
    )
    assert(
      obtained.radialVelocity.value.exists(x =>
        compareDouble(x.toDouble,
                      expected.radialVelocity.map(_.toDoubleKilometersPerSecond).orEmpty
        )
      )
    )
  }

  private def testTarget(
    applyCmdL: Getter[TcsBaseController[IO], Target => IO[ApplyCommandResult]],
    l:         Getter[State, TargetChannelsState]
  )(using Dispatcher[IO]): IO[Unit] = {
    val target = SiderealTarget(
      objectName = "Dummy",
      wavelength = none,
      coordinates = Coordinates.unsafeFromRadians(-0.123, 0.321),
      epoch = Epoch.J2000,
      properMotion = ProperMotion(ProperMotion.μasyRA(1000), ProperMotion.μasyDec(2000)).some,
      radialVelocity = RadialVelocity.kilometerspersecond.getOption(30),
      parallax = Parallax.fromMicroarcseconds(500).some
    )

    for {
      (st, ctr) <- createController()
      _         <- applyCmdL.get(ctr)(target)
      rs        <- st.tcs.get
    } yield checkTarget(l.get(rs), target)
  }

  epicsTest("pwfs1Target command") {
    testTarget(Getter[TcsBaseController[IO], Target => IO[ApplyCommandResult]](_.pwfs1Target),
               Getter[State, TargetChannelsState](_.pwfs1Target)
    )
  }

  epicsTest("pwfs2Target command") {
    testTarget(Getter[TcsBaseController[IO], Target => IO[ApplyCommandResult]](_.pwfs2Target),
               Getter[State, TargetChannelsState](_.pwfs2Target)
    )
  }

  epicsTest("oiwfsTarget command") {
    testTarget(Getter[TcsBaseController[IO], Target => IO[ApplyCommandResult]](_.oiwfsTarget),
               Getter[State, TargetChannelsState](_.oiwfsTarget)
    )
  }

  private def testTracking(
    cmdL:   Getter[TcsBaseController[IO], TrackingConfig => IO[ApplyCommandResult]],
    l:      Getter[State, ProbeTrackingState],
    others: List[Getter[State, ProbeTrackingState]]
  )(using Dispatcher[IO]): IO[Unit] = {
    val trackingConfig = TrackingConfig(true, false, false, true)

    for {
      (st, ctr) <- createController()
      _         <- cmdL.get(ctr)(trackingConfig)
      rs        <- st.tcs.get
    } yield {
      assert(l.get(rs).nodAchopA.connected)
      assert(l.get(rs).nodAchopB.connected)
      assert(l.get(rs).nodBchopA.connected)
      assert(l.get(rs).nodBchopB.connected)
      assertEquals(l.get(rs).nodAchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   trackingConfig.nodAchopA.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      assertEquals(l.get(rs).nodAchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   trackingConfig.nodAchopB.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      assertEquals(l.get(rs).nodBchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   trackingConfig.nodBchopA.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      assertEquals(l.get(rs).nodBchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   trackingConfig.nodBchopB.fold(BinaryOnOff.On, BinaryOnOff.Off).some
      )
      others.foreach(o => checkTracking(o.get(rs), TrackingConfig.noTracking))
    }
  }

  epicsTest("pwfs1 probe tracking command") {
    testTracking(
      Getter[TcsBaseController[IO], TrackingConfig => IO[ApplyCommandResult]](_.pwfs1ProbeTracking),
      Getter[State, ProbeTrackingState](_.pwfs1Tracking),
      List(Getter[State, ProbeTrackingState](_.pwfs2Tracking),
           Getter[State, ProbeTrackingState](_.oiwfsTracking)
      )
    )
  }

  epicsTest("pwfs2 probe tracking command") {
    testTracking(
      Getter[TcsBaseController[IO], TrackingConfig => IO[ApplyCommandResult]](_.pwfs2ProbeTracking),
      Getter[State, ProbeTrackingState](_.pwfs2Tracking),
      List(Getter[State, ProbeTrackingState](_.pwfs1Tracking),
           Getter[State, ProbeTrackingState](_.oiwfsTracking)
      )
    )
  }

  epicsTest("oiwfs probe tracking command") {
    testTracking(
      Getter[TcsBaseController[IO], TrackingConfig => IO[ApplyCommandResult]](_.oiwfsProbeTracking),
      Getter[State, ProbeTrackingState](_.oiwfsTracking),
      List(Getter[State, ProbeTrackingState](_.pwfs1Tracking),
           Getter[State, ProbeTrackingState](_.pwfs2Tracking)
      )
    )
  }

  private def testPark(
    cmdL: Getter[TcsBaseController[IO], IO[ApplyCommandResult]],
    l:    Getter[State, ProbeState]
  )(using Dispatcher[IO]): IO[Unit] =
    for {
      (st, ctr) <- createController()
      _         <- cmdL.get(ctr)
      rs        <- st.tcs.get
    } yield {
      assert(l.get(rs).parkDir.connected)
      assertEquals(l.get(rs).parkDir.value, CadDirective.MARK.some)
    }

  epicsTest("pwfs1 probe park command") {
    testPark(Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.pwfs1Park),
             Getter[State, ProbeState](_.pwfs1Probe)
    )
  }

  epicsTest("pwfs2 probe park command") {
    testPark(Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.pwfs2Park),
             Getter[State, ProbeState](_.pwfs2Probe)
    )
  }

  epicsTest("oiwfs probe park command") {
    testPark(Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.oiwfsPark),
             Getter[State, ProbeState](_.oiwfsProbe)
    )
  }

  private def testProbeFollow(
    cmdL: Getter[TcsBaseController[IO], Boolean => IO[ApplyCommandResult]],
    l:    Getter[State, ProbeState]
  )(using Dispatcher[IO]): IO[Unit] =
    for {
      (st, ctr) <- createController()
      _         <- cmdL.get(ctr)(true)
      r1        <- st.tcs.get
      _         <- cmdL.get(ctr)(false)
      r2        <- st.tcs.get
    } yield {
      assert(l.get(r1).follow.connected)
      assertEquals(l.get(r1).follow.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(l.get(r2).follow.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
    }

  epicsTest("pwfs1 probe follow command") {
    testProbeFollow(Getter[TcsBaseController[IO], Boolean => IO[ApplyCommandResult]](_.pwfs1Follow),
                    Getter[State, ProbeState](_.pwfs1Probe)
    )
  }

  epicsTest("pwfs2 probe follow command") {
    testProbeFollow(Getter[TcsBaseController[IO], Boolean => IO[ApplyCommandResult]](_.pwfs2Follow),
                    Getter[State, ProbeState](_.pwfs2Probe)
    )
  }

  epicsTest("oiwfs probe follow command") {
    testProbeFollow(Getter[TcsBaseController[IO], Boolean => IO[ApplyCommandResult]](_.oiwfsFollow),
                    Getter[State, ProbeState](_.oiwfsProbe)
    )
  }

  def setWfsTrackingState(
    r: Ref[IO, TestTcsEpicsSystem.State],
    l: Lens[TestTcsEpicsSystem.State, ProbeTrackingStateState]
  ): IO[Unit] = r.update(
    l.replace(
      ProbeTrackingStateState(
        TestChannel.State.of("On"),
        TestChannel.State.of("Off"),
        TestChannel.State.of("Off"),
        TestChannel.State.of("On")
      )
    )
  )

  private def probeEncode(gp: GuideProbe): String = gp match {
    case enums.GuideProbe.GmosOIWFS | enums.GuideProbe.Flamingos2OIWFS => "OIWFS"
    case a                                                             => a.tag.toUpperCase
  }

  private def checkGuide(obtained: State, expected: TelescopeGuideConfig): Unit = {
    assert(obtained.m1Guide.connected)
    assert(obtained.m1GuideConfig.source.connected)
    assert(obtained.m1GuideConfig.frames.connected)
    assert(obtained.m1GuideConfig.weighting.connected)
    assert(obtained.m1GuideConfig.filename.connected)
    assert(obtained.m2Guide.connected)
    assert(obtained.m2GuideConfig.source.connected)
    assert(obtained.m2GuideConfig.beam.connected)
    assert(obtained.m2GuideConfig.filter.connected)
    assert(obtained.m2GuideConfig.samplefreq.connected)
    assert(obtained.m2GuideConfig.reset.connected)
    assert(obtained.m2GuideMode.connected)
    assert(obtained.m2GuideReset.connected)
    assert(obtained.mountGuide.mode.connected)
    assert(obtained.mountGuide.source.connected)
    assert(obtained.probeGuideMode.state.connected)
    expected.m1Guide match {
      case M1GuideConfig.M1GuideOff        =>
        assertEquals(obtained.m1Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      case M1GuideConfig.M1GuideOn(source) =>
        assertEquals(obtained.m1Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
        assertEquals(obtained.m1GuideConfig.source.value, source.tag.toUpperCase.some)
    }
    assertEquals(obtained.m1GuideConfig.frames.value.flatMap(_.toIntOption), 1.some)
    assertEquals(obtained.m1GuideConfig.weighting.value, "none".some)
    assertEquals(obtained.m1GuideConfig.filename.value, "".some)
    expected.m2Guide match {
      case M2GuideConfig.M2GuideOff =>
        assertEquals(obtained.m2Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      case M2GuideOn(coma, sources) =>
        assertEquals(obtained.m2Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
        assertEquals(obtained.m2GuideConfig.source.value, sources.last.tag.toUpperCase.some)
        assertEquals(obtained.m2GuideConfig.beam.value, "A".some)
        assertEquals(obtained.m2GuideConfig.filter.value, "raw".some)
        assertEquals(obtained.m2GuideConfig.samplefreq.value.flatMap(_.toDoubleOption), 200.0.some)
        assertEquals(obtained.m2GuideConfig.reset.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
        assertEquals(obtained.m2GuideMode.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     (coma === ComaOption.ComaOn).fold(BinaryOnOff.On, BinaryOnOff.Off).some
        )
        assertEquals(obtained.m2GuideReset.value, CadDirective.MARK.some)
    }
    expected.mountGuide match {
      case MountGuideOption.MountGuideOff =>
        assertEquals(obtained.mountGuide.mode.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      case MountGuideOption.MountGuideOn  =>
        assertEquals(obtained.mountGuide.mode.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
        assertEquals(obtained.mountGuide.source.value, "SCS".some)
    }
    expected.probeGuide
      .map { case ProbeGuide(from, to) =>
        assertEquals(obtained.probeGuideMode.state.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
        assertEquals(obtained.probeGuideMode.from.value, probeEncode(from).some)
        assertEquals(obtained.probeGuideMode.to.value, probeEncode(to).some)
      }
      .getOrElse {
        assertEquals(obtained.probeGuideMode.state.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      }
  }

  private def checkPauseResumeGuide(obtained: State, expected: TelescopeGuideConfig): Unit = {
    assert(obtained.m1Guide.connected)
    assert(obtained.m2Guide.connected)
    assert(obtained.m2GuideMode.connected)
    assert(obtained.mountGuide.mode.connected)
    assert(obtained.probeGuideMode.state.connected)
    expected.m1Guide match {
      case M1GuideConfig.M1GuideOff        =>
        assertEquals(obtained.m1Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      case M1GuideConfig.M1GuideOn(source) =>
        assertEquals(obtained.m1Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
    }
    expected.m2Guide match {
      case M2GuideConfig.M2GuideOff =>
        assertEquals(obtained.m2Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      case M2GuideOn(coma, sources) =>
        assertEquals(obtained.m2Guide.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
        assertEquals(obtained.m2GuideMode.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     (coma === ComaOption.ComaOn).fold(BinaryOnOff.On, BinaryOnOff.Off).some
        )
    }
    expected.mountGuide match {
      case MountGuideOption.MountGuideOff =>
        assertEquals(obtained.mountGuide.mode.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      case MountGuideOption.MountGuideOn  =>
        assertEquals(obtained.mountGuide.mode.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
    }
    expected.probeGuide
      .map { case ProbeGuide(from, to) =>
        assertEquals(obtained.probeGuideMode.state.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.On.some
        )
      }
      .getOrElse {
        assertEquals(obtained.probeGuideMode.state.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                     BinaryOnOff.Off.some
        )
      }
  }

  private val noGuideConfig: TelescopeGuideConfig = TelescopeGuideConfig(
    mountGuide = MountGuideOption.MountGuideOff,
    m1Guide = M1GuideConfig.M1GuideOff,
    m2Guide = M2GuideConfig.M2GuideOff,
    dayTimeMode = Some(false),
    probeGuide = none
  )

  private def guideConfig(m2Source: TipTiltSource, m1Source: M1Source): TelescopeGuideConfig =
    TelescopeGuideConfig(
      mountGuide = MountGuideOption.MountGuideOn,
      m1Guide = M1GuideConfig.M1GuideOn(m1Source),
      m2Guide = M2GuideConfig.M2GuideOn(ComaOption.ComaOn, Set(m2Source)),
      dayTimeMode = Some(false),
      probeGuide = none
    )

  epicsTest("Enable and disable guiding with default gains") {
    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- ctr.enableGuide(guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS), none)
      r1        <- st.tcs.get
      p1_1      <- st.p1.get
      p2_1      <- st.p2.get
      oi_1      <- st.oiw.get
      _         <- ctr.disableGuide
      r2        <- st.tcs.get
    } yield {
      checkGuide(r1, guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS))
      assert(p1_1.reset.connected)
      assert(p2_1.reset.connected)
      assert(oi_1.reset.connected)
      assertEquals(p1_1.reset.value, 1.0.some)
      assertEquals(p2_1.reset.value, 1.0.some)
      assertEquals(oi_1.reset.value, 1.0.some)
      checkGuide(r2, noGuideConfig)
    }
  }

  epicsTest("Enable and disable guiding in day mode at GS") {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS).copy(dayTimeMode = true.some)

    for {
      (st, ctr) <- createController(Site.GS)
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- ctr.enableGuide(guideCfg, none)
      r1        <- st.tcs.get
      p1_1      <- st.p1.get
      p2_1      <- st.p2.get
      oi_1      <- st.oiw.get
      _         <- ctr.disableGuide
      r2        <- st.tcs.get
    } yield {
      checkGuide(r1, guideCfg)
      assert(p1_1.tipGain.connected)
      assert(p1_1.tiltGain.connected)
      assert(p1_1.focusGain.connected)
      assert(p2_1.tipGain.connected)
      assert(p2_1.tiltGain.connected)
      assert(p2_1.focusGain.connected)
      assert(oi_1.tipGain.connected)
      assert(oi_1.tiltGain.connected)
      assert(oi_1.focusGain.connected)
      assert(oi_1.scaleGain.connected)

      assertEquals(p1_1.tipGain.value, "0.0".some)
      assertEquals(p1_1.tiltGain.value, "0.0".some)
      assertEquals(p1_1.focusGain.value, "0.0".some)

      assertEquals(p2_1.tipGain.value, "0.0".some)
      assertEquals(p2_1.tiltGain.value, "0.0".some)
      assertEquals(p2_1.focusGain.value, "0.0".some)

      assertEquals(oi_1.tipGain.value, "0.0".some)
      assertEquals(oi_1.tiltGain.value, "0.0".some)
      assertEquals(oi_1.focusGain.value, "0.0".some)
      oi_1.scaleGain.value
        .flatMap(_.toDoubleOption)
        .map(v => assertEqualsDouble(v, TcsSouthControllerEpics.DefaultOiwfsScaleGain, 1e-6))
        .getOrElse(fail("No value set for gain scale"))
    }
  }

  epicsTest("Enable and disable guiding in day mode at GN") {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS).copy(dayTimeMode = true.some)

    for {
      (st, ctr) <- createController(Site.GN)
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- ctr.enableGuide(guideCfg, none)
      r1        <- st.tcs.get
      p1_1      <- st.p1.get
      p2_1      <- st.p2.get
      oi_1      <- st.oiw.get
      _         <- ctr.disableGuide
      r2        <- st.tcs.get
    } yield {
      checkGuide(r1, guideCfg)
      assert(p1_1.tipGain.connected)
      assert(p1_1.tiltGain.connected)
      assert(p1_1.focusGain.connected)
      assert(p2_1.tipGain.connected)
      assert(p2_1.tiltGain.connected)
      assert(p2_1.focusGain.connected)
      assert(oi_1.tipGain.connected)
      assert(oi_1.tiltGain.connected)
      assert(oi_1.focusGain.connected)
      assert(!oi_1.scaleGain.connected)

      assertEquals(p1_1.tipGain.value, "0.0".some)
      assertEquals(p1_1.tiltGain.value, "0.0".some)
      assertEquals(p1_1.focusGain.value, "0.0".some)

      assertEquals(p2_1.tipGain.value, "0.0".some)
      assertEquals(p2_1.tiltGain.value, "0.0".some)
      assertEquals(p2_1.focusGain.value, "0.0".some)

      assertEquals(oi_1.tipGain.value, "0.0".some)
      assertEquals(oi_1.tiltGain.value, "0.0".some)
      assertEquals(oi_1.focusGain.value, "0.0".some)
    }
  }

  private def testGuiding(
    m2Source: TipTiltSource,
    m1Source: M1Source,
    l:        Lens[State, ProbeTrackingStateState]
  )(using Dispatcher[IO]): IO[Unit] = for {
    (st, ctr) <- createController()
    _         <- setWfsTrackingState(st.tcs, l)
    _         <- ctr.enableGuide(guideConfig(m2Source, m1Source), none)
    r1        <- st.tcs.get
    _         <- ctr.disableGuide
    r2        <- st.tcs.get
  } yield {
    checkGuide(r1, guideConfig(m2Source, m1Source))
    checkGuide(r2, noGuideConfig)
  }

  epicsTest("Enable and disable OI guiding") {
    testGuiding(TipTiltSource.OIWFS, M1Source.OIWFS, Focus[State](_.oiwfsTrackingState))
  }

  epicsTest("Enable and disable P1 guiding") {
    testGuiding(TipTiltSource.PWFS1, M1Source.PWFS1, Focus[State](_.pwfs1TrackingState))
  }

  epicsTest("Enable and disable P2 guiding") {
    testGuiding(TipTiltSource.PWFS2, M1Source.PWFS2, Focus[State](_.pwfs2TrackingState))
  }

  epicsTest("Enable and disable Altair guiding") {
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs2TrackingState))
      _         <- ctr.enableGuide(guideConfig(TipTiltSource.GAOS, M1Source.GAOS), none)
      r1        <- st.tcs.get
      _         <- ctr.disableGuide
      r2        <- st.tcs.get
    } yield {
      checkGuide(r1, guideConfig(TipTiltSource.GAOS, M1Source.GAOS))
      // As TCC does, the guide output is AO when Altair is a source of tip/tilt
      assertEquals(r1.oiwfsSelect.output.value, "AO".some)
      checkGuide(r2, noGuideConfig)
    }
  }

  epicsTest("Altair guiding is not configured without a nod/chop configuration") {
    for {
      (st, ctr) <- createController(Site.GN)
      _         <- ctr.enableGuide(guideConfig(TipTiltSource.GAOS, M1Source.GAOS), none)
      r1        <- st.tcs.get
    } yield {
      assertEquals(r1.m2GuideConfig.source.value, none)
      assertEquals(r1.oiwfsSelect.output.value, none)
    }
  }

  epicsTest("Enabling the guide with Altair restarts the sensors that the Altair setup stopped") {
    val period = TimeSpan.unsafeFromMicroseconds(5000)
    val altair = AltairGuideConfig(correct = true, AltairGuideMode.Ngs(false)).some

    for {
      (st, ctr, altr) <- createControllerWithAltair(Site.GN)
      _               <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _               <- st.tcs.update(_.focus(_.guideStatus).replace(defaultGuideState))
      // Stopping the sensors reads the state of their circular buffers and their exposure time
      _               <- st.oiw.update(_.focus(_.integrationTime.value).replace(0.005.some))
      _               <- List(st.p1, st.p2, st.oiw).traverse_(
                           _.update(
                             _.focus(_.circularBufferImageEnabled.value)
                               .replace("FALSE".some)
                               .focus(_.circularBufferAoEnabled.value)
                               .replace("FALSE".some)
                               .focus(_.circularBufferFgEnabled.value)
                               .replace("FALSE".some)
                           )
                         )
      _               <- altr.configure(ngsAltair.some)
      _               <- ctr.oiwfsObserve(period)
      // Altair stops the sensors, and the readout is what restarts them
      _               <- st.tcs.update(_.focus(_.oiwfs.observe).replace(WfsObserveChannelState.default))
      _               <- ctr.enableGuide(guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS), altair)
      r               <- st.tcs.get
    } yield {
      assertEquals(r.aoCorrect.value, "ON".some)
      assertEquals(r.oiwfs.observe.interval.value.flatMap(_.toDoubleOption),
                   period.toSeconds.toDouble.some
      )
    }
  }

  epicsTest("Disabling the guide opens the AO loop at GN, wherever it is disabled") {
    for {
      (st, ctr, altr) <- createControllerWithAltair(Site.GN)
      _               <- altr.configure(ngsAltair.some)
      _               <- st.altair.update(_.copy(aoLoopRunning = true))
      _               <- ctr.disableGuide
      r               <- st.tcs.get
    } yield {
      assertEquals(r.aoCorrect.value, "OFF".some)
      assertEquals(r.aoFlatten.value, "1".some)
    }
  }

  epicsTest("Set guide mode OIWFS to OIWFS") {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS).copy(
      probeGuide = ProbeGuide(GuideProbe.GmosOIWFS, GuideProbe.GmosOIWFS).some
    )

    for {
      (st, ctr) <- createController()
      _         <- ctr.enableGuide(guideCfg, none)
      r1        <- st.tcs.get
    } yield {
      assert(r1.probeGuideMode.state.connected)

      assertEquals(r1.probeGuideMode.state.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(r1.probeGuideMode.from.value, "OIWFS".some)
      assertEquals(r1.probeGuideMode.to.value, "OIWFS".some)
    }
  }

  epicsTest("Set guide mode PWFS1 to PWFS2") {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS).copy(
      probeGuide = ProbeGuide(GuideProbe.PWFS1, GuideProbe.PWFS2).some
    )

    for {
      (st, ctr) <- createController()
      _         <- ctr.enableGuide(guideCfg, none)
      r1        <- st.tcs.get
    } yield {
      assert(r1.probeGuideMode.state.connected)

      assertEquals(r1.probeGuideMode.state.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.On.some
      )
      assertEquals(r1.probeGuideMode.from.value, "PWFS1".some)
      assertEquals(r1.probeGuideMode.to.value, "PWFS2".some)
    }
  }

  private def testWfsStart(
    cmdL:   Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]],
    l:      Getter[State, WfsObserveChannelState],
    fnL:    Getter[StateRefs[IO], IO[TestChannel.State[String]]],
    prefix: String = ""
  )(using Dispatcher[IO]): IO[Unit] = {
    val testVal          = TimeSpan.unsafeFromMicroseconds(5000)
    val expectedFilename = s"data/${prefix}200Hz.fits"

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(defaultGuideState))
      _         <- cmdL.get(ctr)(testVal)
      rs        <- st.tcs.get
      fn        <- fnL.get(st)
    } yield {
      assert(l.get(rs).path.connected)
      assert(l.get(rs).label.connected)
      assert(l.get(rs).output.connected)
      assert(l.get(rs).options.connected)
      assert(l.get(rs).fileName.connected)
      assert(l.get(rs).interval.connected)
      assert(l.get(rs).numberOfExposures.connected)
      assertEquals(l.get(rs).interval.value.flatMap(_.toDoubleOption),
                   testVal.toSeconds.toDouble.some
      )
      assertEquals(l.get(rs).numberOfExposures.value.flatMap(_.toIntOption), (-1).some)
      l.get(rs)
        .interval
        .value
        .flatMap(_.toDoubleOption)
        .map(assertEqualsDouble(_, testVal.toSeconds.toDouble, 1e-6))
        .getOrElse(fail("No interval value set"))
      assertEquals(fn.value, expectedFilename.some)
    }
  }

  epicsTest("Start PWFS1 readout") {
    testWfsStart(
      Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.pwfs1Observe),
      Getter[State, WfsObserveChannelState](_.pwfs1.observe),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.tcs.get.map(_.pwfs1.signalProc)),
      "p1_"
    )
  }

  epicsTest("Start PWFS2 readout") {
    testWfsStart(
      Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.pwfs2Observe),
      Getter[State, WfsObserveChannelState](_.pwfs2.observe),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.tcs.get.map(_.pwfs2.signalProc)),
      "p2_"
    )
  }

  epicsTest("Start OIWFS readout") {
    testWfsStart(
      Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.oiwfsObserve),
      Getter[State, WfsObserveChannelState](_.oiwfs.observe),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.oi.get.map(_.darkFilename))
    )
  }

  private def testWfsStop(
    cmdL: Getter[TcsBaseController[IO], IO[ApplyCommandResult]],
    l:    Getter[State, WfsChannelState]
  )(using Dispatcher[IO]): IO[Unit] =
    for {
      (st, ctr) <- createController()
      _         <- cmdL.get(ctr)
      rs        <- st.tcs.get
    } yield {
      assert(l.get(rs).stop.connected)
      assertEquals(l.get(rs).stop.value, CadDirective.MARK.some)
    }

  epicsTest("Stop PWFS1 readout") {
    testWfsStop(Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.pwfs1StopObserve),
                Getter[State, WfsChannelState](_.pwfs1)
    )
  }

  epicsTest("Stop PWFS2 readout") {
    testWfsStop(Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.pwfs2StopObserve),
                Getter[State, WfsChannelState](_.pwfs2)
    )
  }

  epicsTest("Stop OIWFS readout") {
    testWfsStop(Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.oiwfsStopObserve),
                Getter[State, WfsChannelState](_.oiwfs)
    )
  }

  epicsTest("Start HRWFS exposures") {
    val testVal = TimeSpan.unsafeFromMicroseconds(12345)

    for {
      (st, ctr) <- createController()
      _         <- ctr.hrwfsObserve(testVal)
      rs        <- st.ac.get
    } yield {
      assert(rs.expTime.connected)
      assert(rs.dhsStream.connected)
      assert(rs.dhsOption.connected)
      assert(rs.frameCount.connected)
      assert(rs.expTime.connected)
      assertEquals(rs.expTime.value.flatMap(_.toDoubleOption), testVal.toSeconds.toDouble.some)
      assertEquals(rs.frameCount.value.flatMap(_.toIntOption), (-1).some)
    }
  }

  epicsTest("Stop HRWFS exposures") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.hrwfsStopObserve
      rs        <- st.ac.get
    } yield {
      assert(rs.stopDir.connected)
      assertEquals(rs.stopDir.value, CadDirective.MARK.some)
    }
  }

  private val defaultGuideState = GuideConfigState.default

  private val guideWithP1State = defaultGuideState.copy(
    pwfs1Integrating = TestChannel.State.of(BinaryYesNo.Yes),
    m2State = TestChannel.State.of(BinaryOnOff.On),
    absorbTipTilt = TestChannel.State.of(1),
    m2ComaCorrection = TestChannel.State.of(BinaryOnOff.On),
    m1State = TestChannel.State.of(BinaryOnOff.On),
    m1Source = TestChannel.State.of("PWFS1"),
    m2P1Guide = TestChannel.State.of("RAW A-AUTO B-OFF C-OFF")
  )

  private val guideWithP2State = defaultGuideState.copy(
    pwfs2Integrating = TestChannel.State.of(BinaryYesNo.Yes),
    m2State = TestChannel.State.of(BinaryOnOff.On),
    absorbTipTilt = TestChannel.State.of(1),
    m2ComaCorrection = TestChannel.State.of(BinaryOnOff.On),
    m1State = TestChannel.State.of(BinaryOnOff.On),
    m1Source = TestChannel.State.of("PWFS2"),
    m2P2Guide = TestChannel.State.of("RAW A-AUTO B-OFF C-OFF")
  )

  private val guideWithOiState = defaultGuideState.copy(
    oiwfsIntegrating = TestChannel.State.of(BinaryYesNo.Yes),
    m2State = TestChannel.State.of(BinaryOnOff.On),
    absorbTipTilt = TestChannel.State.of(1),
    m2ComaCorrection = TestChannel.State.of(BinaryOnOff.On),
    m1State = TestChannel.State.of(BinaryOnOff.On),
    m1Source = TestChannel.State.of("OIWFS"),
    m2OiGuide = TestChannel.State.of("RAW A-AUTO B-OFF C-OFF")
  )

  epicsTest("Read guide state") {
    val testGuide = GuideState(
      MountGuideOption.MountGuideOn,
      M1GuideConfig.M1GuideOn(M1Source.OIWFS),
      M2GuideConfig.M2GuideOn(ComaOption.ComaOn, Set(TipTiltSource.OIWFS)),
      none,
      false,
      false,
      true,
      false,
      none
    )

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithOiState))
      g         <- ctr.getGuideState
      r1        <- st.tcs.get
    } yield {
      assert(r1.guideStatus.m2State.connected)
      assert(r1.guideStatus.absorbTipTilt.connected)
      assert(r1.guideStatus.m2ComaCorrection.connected)
      assert(r1.guideStatus.m1State.connected)
      assert(r1.guideStatus.m1Source.connected)
      assert(r1.guideStatus.m2OiGuide.connected)
      assertEquals(g, testGuide)
    }
  }

  epicsTest("Read guide state with the Altair state at GN") {
    for {
      (st, ctr, altr) <- createControllerWithAltair(Site.GN)
      _               <- altr.configure(ngsAltair.some)
      d               <- ctr.getGuideState
      _               <- st.altair.update(
                           _.copy(
                             aoLoopRunning = true,
                             aoLoopSettled = true,
                             usingLaserWfs = true,
                             strapOn = true,
                             sfoOn = true,
                             strapLoopClosed = true,
                             sfoLoopClosed = false,
                             oiBlend = false,
                             lgsP1Source = true,
                             lgsOiSource = false
                           )
                         )
      g               <- ctr.getGuideState
    } yield {
      assertEquals(d.altair, AltairGuideState.default.some)
      assertEquals(
        g.altair,
        AltairGuideState(
          aoLoopClosed = true,
          aoLoopSettled = true,
          laserMode = true,
          strapOn = true,
          sfoOn = true,
          strapLoopClosed = true,
          sfoLoopClosed = false,
          oiBlend = false,
          lgsP1Source = true,
          lgsOiSource = false
        ).some
      )
    }
  }

  epicsTest("The guide state has no Altair state if the observation does not use Altair") {
    for {
      (st, ctr, altr) <- createControllerWithAltair(Site.GN)
      _               <- st.altair.update(_.copy(aoLoopRunning = true))
      g1              <- ctr.getGuideState
      _               <- altr.configure(ngsAltair.some)
      _               <- altr.configure(none)
      g2              <- ctr.getGuideState
    } yield {
      assertEquals(g1.altair, none)
      assertEquals(g2.altair, none)
    }
  }

  epicsTest("The Altair state is given without SFO if the SFO status cannot be read") {
    for {
      (st, ctr, altr) <- createControllerWithAltair(Site.GN)
      _               <- altr.configure(ngsAltair.some)
      _               <- st.altair.update(_.copy(sfoUnreachable = true, sfoOn = true))
      ngs             <- ctr.getGuideState
      _               <- st.altair.update(_.copy(usingLaserWfs = true))
      laser           <- ctr.getGuideState
    } yield {
      assertEquals(ngs.altair, AltairGuideState.default.some)
      assertEquals(laser.altair, AltairGuideState.default.copy(laserMode = true).some)
    }
  }

  epicsTest("The guide state has no Altair state at GS") {
    createController(Site.GS).flatMap { case (_, ctr) =>
      ctr.getGuideState.map(g => assertEquals(g.altair, none))
    }
  }

  epicsTest("Read telescope state") {
    val testTelState = TelescopeState(
      mount = MechSystemState(NotParked, Following),
      scs = MechSystemState(NotParked, Following),
      crcs = MechSystemState(NotParked, Following),
      pwfs1 = MechSystemState(Parked, NotFollowing),
      pwfs2 = MechSystemState(Parked, NotFollowing),
      oiwfs = MechSystemState(NotParked, Following),
      altair = MechSystemState(Parked, NotFollowing),
      enclosure = EnclosureState(DomeMode.MinVibration.some,
                                 ShutterMode.Tracking(Distance.fromBigDecimalMeters(1.5)).some,
                                 IntPercent.unsafeFrom(25),
                                 IntPercent.unsafeFrom(30)
      )
    )

    for {
      (st, ctr) <- createController()
      _         <- st.mcs.update(_.focus(_.follow).replace(TestChannel.State.of("ON")))
      _         <- st.scs.update(_.focus(_.follow).replace(TestChannel.State.of("YES")))
      _         <- st.crcs.update(_.focus(_.follow).replace(TestChannel.State.of("ON")))
      _         <- st.ags.update(
                     _.copy(oiParked = TestChannel.State.of(0), oiFollow = TestChannel.State.of("ON"))
                   )
      _         <- st.tcs.update(
                     _.focus(_.enclosureState).replace(
                       EnclosureStateChannelsState(
                         TestChannel.State.of(testTelState.enclosure.dome.map(_.tag).getOrElse("")),
                         TestChannel.State.of(testTelState.enclosure.shutters.map(_.tag).getOrElse("")),
                         TestChannel.State.of(
                           testTelState.enclosure.shutters
                             .collect { case ShutterMode.Tracking(v) =>
                               v.toMillimeters.value.toDouble.toString
                             }
                             .getOrElse("")
                         ),
                         TestChannel.State.of(testTelState.enclosure.dome.isDefined.fold(1, 0)),
                         TestChannel.State.of(testTelState.enclosure.shutters.isDefined.fold(1, 0))
                       )
                     )
                   )
      _         <- st.ecs.update(_ =>
                     TestEcsEpicsSystem.State(
                       TestChannel.State.of(0),
                       TestChannel.State.of(testTelState.enclosure.eastVentGateOpen.value.toDouble),
                       TestChannel.State.of(testTelState.enclosure.westVentGateOpen.value.toDouble)
                     )
                   )
      s         <- ctr.getTelescopeState
      r0        <- st.mcs.get
      r1        <- st.scs.get
      r2        <- st.crcs.get
      r3        <- st.ags.get
    } yield {
      assert(r0.follow.connected)
      assert(r1.follow.connected)
      assert(r2.follow.connected)
      assert(r3.p1Parked.connected)
      assert(r3.p1Follow.connected)
      assert(r3.p2Parked.connected)
      assert(r3.p2Follow.connected)
      assert(r3.oiParked.connected)
      assert(r3.oiFollow.connected)
      assertEquals(s, testTelState)
    }
  }

  epicsTest("Read the Altair state in the telescope state at GN") {
    for {
      (st, ctr) <- createController(Site.GN)
      s0        <- ctr.getTelescopeState
      _         <- st.altair.update(_.copy(parked = ParkStatus.NotParked, follow = FollowStatus.Following))
      s1        <- ctr.getTelescopeState
      _         <- st.altair.update(_.copy(parked = ParkStatus.Parked, follow = FollowStatus.NotFollowing))
      s2        <- ctr.getTelescopeState
    } yield {
      assertEquals(s0.altair, MechSystemState(Parked, NotFollowing))
      assertEquals(s1.altair, MechSystemState(NotParked, Following))
      assertEquals(s2.altair, MechSystemState(Parked, NotFollowing))
    }
  }

  epicsTest("An unreachable Altair does not prevent reading the telescope and guide states") {
    for {
      (st, ctr, altr) <- createControllerWithAltair(Site.GN)
      _               <- altr.configure(ngsAltair.some)
      _               <- st.altair.update(_.copy(unreachable = true))
      t               <- ctr.getTelescopeState
      g               <- ctr.getGuideState
    } yield {
      assertEquals(t.altair, MechSystemState(Parked, NotFollowing))
      assertEquals(g.altair, none)
    }
  }

  epicsTest("Read guide quality values") {
    val testGuideQuality = GuidersQualityValues(
      GuidersQualityValues.GuiderQuality(1000, false),
      GuidersQualityValues.GuiderQuality(500, true),
      GuidersQualityValues.GuiderQuality(1500, false)
    )
    for {
      (st, ctr) <- createController()
      _         <- st.p1.update(
                     _.copy(
                       flux = TestChannel.State.of(testGuideQuality.pwfs1.flux),
                       centroid = TestChannel.State.of(1)
                     )
                   )
      _         <- st.p2.update(
                     _.copy(
                       flux = TestChannel.State.of(testGuideQuality.pwfs2.flux),
                       centroid = TestChannel.State.of(0)
                     )
                   )
      _         <- st.oiw.update(
                     _.copy(
                       flux = TestChannel.State.of(testGuideQuality.oiwfs.flux),
                       centroid = TestChannel.State.of(65536)
                     )
                   )
      g         <- ctr.getGuideQuality
      rp1       <- st.p1.get
      rp2       <- st.p2.get
      roi       <- st.oiw.get
    } yield {
      assert(rp1.flux.connected)
      assert(rp1.centroid.connected)
      assert(rp2.flux.connected)
      assert(rp2.centroid.connected)
      assert(roi.flux.connected)
      assert(roi.centroid.connected)
      assertEquals(g, testGuideQuality)
    }
  }

  private def testAutoQl(
    obsCmdL:       Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]],
    stpCmdL:       Getter[TcsBaseController[IO], IO[ApplyCommandResult]],
    obStL:         Getter[State, WfsObserveChannelState],
    z2m2L:         Getter[StateRefs[IO], IO[TestChannel.State[String]]],
    guideCfgState: GuideConfigState
  )(using Dispatcher[IO]): IO[Unit] = {
    val testExpTime = TimeSpan.unsafeFromMicroseconds(12345)
    val guideCfg    = TelescopeGuideConfig(
      mountGuide = MountGuideOption.MountGuideOn,
      m1Guide = M1GuideConfig.M1GuideOn(M1Source.OIWFS),
      m2Guide = M2GuideOn(ComaOption.ComaOn,
                          Set(TipTiltSource.PWFS1, TipTiltSource.PWFS2, TipTiltSource.OIWFS)
      ),
      dayTimeMode = Some(false),
      probeGuide = none
    )

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(defaultGuideState))
      _         <- obsCmdL.get(ctr)(testExpTime)
      r00       <- st.tcs.get
      s00       <- z2m2L.get(st)
      _         <- ctr.enableGuide(guideCfg, none)
      r01       <- st.tcs.get
      s01       <- z2m2L.get(st)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideCfgState))
      _         <- stpCmdL.get(ctr)
      r02       <- st.tcs.get
      s02       <- z2m2L.get(st)
      _         <- ctr.disableGuide
      r03       <- st.tcs.get
      s03       <- z2m2L.get(st)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(defaultGuideState))
      _         <- ctr.enableGuide(guideCfg, none)
      r10       <- st.tcs.get
      s10       <- z2m2L.get(st)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideCfgState))
      _         <- obsCmdL.get(ctr)(testExpTime)
      r11       <- st.tcs.get
      s11       <- z2m2L.get(st)
      _         <- ctr.disableGuide
      r12       <- st.tcs.get
      s12       <- z2m2L.get(st)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(defaultGuideState))
      _         <- ctr.oiwfsStopObserve
      r13       <- st.tcs.get
      s13       <- z2m2L.get(st)
    } yield {
      assertEquals(obStL.get(r00).output.value, "QL".some)
      assertEquals(obStL.get(r00).options.value, "DHS".some)
      assertEquals(s00.value, "0".some)
      assertEquals(obStL.get(r01).output.value, "".some)
      assertEquals(obStL.get(r01).options.value, "NONE".some)
      assertEquals(s01.value, "1".some)
      assertEquals(obStL.get(r02).output.value, "".some)
      assertEquals(obStL.get(r02).options.value, "NONE".some)
      assertEquals(s02.value, "1".some)
      assertEquals(obStL.get(r03).output.value, "".some)
      assertEquals(obStL.get(r03).options.value, "NONE".some)
      assertEquals(s03.value, "1".some)
      assertEquals(obStL.get(r10).output.value, "".some)
      assertEquals(obStL.get(r10).options.value, "NONE".some)
      assertEquals(s10.value, "1".some)
      assertEquals(obStL.get(r11).output.value, "".some)
      assertEquals(obStL.get(r11).options.value, "NONE".some)
      assertEquals(s11.value, "1".some)
      assertEquals(obStL.get(r12).output.value, "QL".some)
      assertEquals(obStL.get(r12).options.value, "DHS".some)
      assertEquals(s12.value, "0".some)
      assertEquals(obStL.get(r13).output.value, "QL".some)
      assertEquals(obStL.get(r13).options.value, "DHS".some)
      assertEquals(s13.value, "0".some)
    }
  }

  epicsTest("Automatically set PWFS1 QL") {
    testAutoQl(
      Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.pwfs1Observe),
      Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.pwfs1StopObserve),
      Getter[State, WfsObserveChannelState](_.pwfs1.observe),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](
        _.tcs.get.map(_.pwfs1.closedLoop.zernikes2m2)
      ),
      guideWithP1State
    )
  }

  epicsTest("Automatically set PWFS2 QL") {
    testAutoQl(
      Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.pwfs2Observe),
      Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.pwfs2StopObserve),
      Getter[State, WfsObserveChannelState](_.pwfs2.observe),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](
        _.tcs.get.map(_.pwfs2.closedLoop.zernikes2m2)
      ),
      guideWithP2State
    )
  }

  epicsTest("Automatically set OIWFS QL") {
    testAutoQl(
      Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.oiwfsObserve),
      Getter[TcsBaseController[IO], IO[ApplyCommandResult]](_.oiwfsStopObserve),
      Getter[State, WfsObserveChannelState](_.oiwfs.observe),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.oi.get.map(_.z2m2)),
      guideWithOiState
    )
  }

  private def testFixedQl(
    qlModeL:       Getter[TcsBaseController[IO], QlMode => IO[ApplyCommandResult]],
    obsCmdL:       Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]],
    obStL:         Getter[State, WfsObserveChannelState],
    z2m2L:         Getter[StateRefs[IO], IO[TestChannel.State[String]]],
    guideCfgState: GuideConfigState,
    mode:          QlMode
  )(using Dispatcher[IO]): IO[Unit] = {
    val testExpTime = TimeSpan.unsafeFromMicroseconds(12345)
    val guideCfg    = TelescopeGuideConfig(
      mountGuide = MountGuideOption.MountGuideOn,
      m1Guide = M1GuideConfig.M1GuideOn(M1Source.OIWFS),
      m2Guide = M2GuideOn(ComaOption.ComaOn,
                          Set(TipTiltSource.PWFS1, TipTiltSource.PWFS2, TipTiltSource.OIWFS)
      ),
      dayTimeMode = Some(false),
      probeGuide = none
    )
    val (out, opt)  = (mode === QlMode.On).fold(("QL", "DHS"), ("", "NONE"))

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(defaultGuideState))
      _         <- qlModeL.get(ctr)(mode)
      _         <- obsCmdL.get(ctr)(testExpTime)
      r0        <- st.tcs.get
      s0        <- z2m2L.get(st)
      // The WFS is now running, and guiding starts with it using the same settings
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideCfgState))
      _         <- ctr.enableGuide(guideCfg, none)
      r1        <- st.tcs.get
      s1        <- z2m2L.get(st)
      _         <- ctr.disableGuide
      r2        <- st.tcs.get
      s2        <- z2m2L.get(st)
    } yield {
      assertEquals(obStL.get(r0).output.value, out.some)
      assertEquals(obStL.get(r0).options.value, opt.some)
      assertEquals(s0.value, "0".some)
      assertEquals(obStL.get(r1).output.value, out.some)
      assertEquals(obStL.get(r1).options.value, opt.some)
      assertEquals(s1.value, "1".some)
      assertEquals(obStL.get(r2).output.value, out.some)
      assertEquals(obStL.get(r2).options.value, opt.some)
      assertEquals(s2.value, "0".some)
    }
  }

  List(QlMode.Off, QlMode.On).foreach { mode =>
    epicsTest(s"Reconfigure PWFS1 signal processing when guiding starts with QL ${mode.tag}") {
      testFixedQl(
        Getter[TcsBaseController[IO], QlMode => IO[ApplyCommandResult]](_.pwfs1QlMode),
        Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.pwfs1Observe),
        Getter[State, WfsObserveChannelState](_.pwfs1.observe),
        Getter[StateRefs[IO], IO[TestChannel.State[String]]](
          _.tcs.get.map(_.pwfs1.closedLoop.zernikes2m2)
        ),
        guideWithP1State,
        mode
      )
    }

    epicsTest(s"Reconfigure PWFS2 signal processing when guiding starts with QL ${mode.tag}") {
      testFixedQl(
        Getter[TcsBaseController[IO], QlMode => IO[ApplyCommandResult]](_.pwfs2QlMode),
        Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.pwfs2Observe),
        Getter[State, WfsObserveChannelState](_.pwfs2.observe),
        Getter[StateRefs[IO], IO[TestChannel.State[String]]](
          _.tcs.get.map(_.pwfs2.closedLoop.zernikes2m2)
        ),
        guideWithP2State,
        mode
      )
    }

    epicsTest(s"Reconfigure OIWFS signal processing when guiding starts with QL ${mode.tag}") {
      testFixedQl(
        Getter[TcsBaseController[IO], QlMode => IO[ApplyCommandResult]](_.oiwfsQlMode),
        Getter[TcsBaseController[IO], TimeSpan => IO[ApplyCommandResult]](_.oiwfsObserve),
        Getter[State, WfsObserveChannelState](_.oiwfs.observe),
        Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.oi.get.map(_.z2m2)),
        guideWithOiState,
        mode
      )
    }
  }

  epicsTest("Set baffles") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.baffles(CentralBafflePosition.Open, DeployableBafflePosition.ThermalIr)
      r0        <- st.tcs.get
      _         <- ctr.baffles(CentralBafflePosition.Closed, DeployableBafflePosition.NearIr)
      r1        <- st.tcs.get
      _         <- ctr.baffles(CentralBafflePosition.Open, DeployableBafflePosition.Visible)
      r2        <- st.tcs.get
      _         <- ctr.baffles(CentralBafflePosition.Open, DeployableBafflePosition.Extended)
      r3        <- st.tcs.get
    } yield {
      assert(r0.m2Baffles.centralBaffle.connected)
      assert(r0.m2Baffles.deployBaffle.connected)
      assertEquals(r0.m2Baffles.centralBaffle.value, "Open".some)
      assertEquals(r0.m2Baffles.deployBaffle.value, "Retracted".some)
      assertEquals(r1.m2Baffles.centralBaffle.value, "Closed".some)
      assertEquals(r1.m2Baffles.deployBaffle.value, "Near IR".some)
      assertEquals(r2.m2Baffles.deployBaffle.value, "Visible".some)
      assertEquals(r3.m2Baffles.deployBaffle.value, "Extended".some)
    }
  }

  epicsTest("Park M1") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1Park
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.park.connected)
      assertEquals(r0.m1Cmds.park.value, "PARK".some)
    }
  }

  epicsTest("Unpark M1") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1Unpark
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.park.connected)
      assertEquals(r0.m1Cmds.park.value, "UNPARK".some)
    }
  }

  epicsTest("Zero M1 figure") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1ZeroFigure
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.zero.connected)
      assertEquals(r0.m1Cmds.zero.value, "FIGURE".some)
    }
  }

  epicsTest("Enable M1 updates") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1UpdateOn
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.figUpdates.connected)
      assert(r0.m1Cmds.aoEnable.connected)
      assertEquals(r0.m1Cmds.figUpdates.value, "On".some)
      assertEquals(r0.m1Cmds.aoEnable.value, BinaryOnOffCapitalized.On.some)
    }
  }

  epicsTest("Disable M1 updates") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1UpdateOff
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.aoEnable.connected)
      assertEquals(r0.m1Cmds.aoEnable.value, BinaryOnOffCapitalized.Off.some)
    }
  }

  epicsTest("Load M1 AO figure") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1LoadAoFigure
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.loadModelFile.connected)
      assertEquals(r0.m1Cmds.loadModelFile.value, "AO".some)
    }
  }

  epicsTest("Load M1 non-AO figure") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.m1LoadNonAoFigure
      r0        <- st.tcs.get
    } yield {
      assert(r0.m1Cmds.loadModelFile.connected)
      assertEquals(r0.m1Cmds.loadModelFile.value, "non-AO".some)
    }
  }

  epicsTest("Don't try to read GN instruments ports at GS") {
    for {
      x        <- createController(site = Site.GS)
      (st, ctr) = x
      _        <- Instrument.values.toList.map(ctr.getInstrumentPort).sequence
      r0       <- st.ags.get
    } yield {
      assert(r0.f2Port.connected)
      assert(r0.ghostPort.connected)
      assert(r0.gmosPort.connected)
      assert(r0.gsaoiPort.connected)
      assert(!r0.gnirsPort.connected)
      assert(!r0.gpiPort.connected)
      assert(!r0.igrins2Port.connected)
      assert(!r0.niriPort.connected)
      assert(r0.visitorPort.connected)
    }
  }

  epicsTest("Don't try to read GS instruments ports at GN") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- Instrument.values.toList.map(ctr.getInstrumentPort).sequence
      r0       <- st.ags.get
    } yield {
      assert(!r0.f2Port.connected)
      assert(!r0.ghostPort.connected)
      assert(r0.gmosPort.connected)
      assert(!r0.gsaoiPort.connected)
      assert(r0.gnirsPort.connected)
      assert(r0.gpiPort.connected)
      assert(r0.igrins2Port.connected)
      assert(r0.niriPort.connected)
      assert(r0.visitorPort.connected)
    }
  }

  epicsTest("Configure light path") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(0.some)
                      .focus(_.aoName.value)
                      .replace("IN".some)
                      .focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(1.some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.GmosNorth)
      r0       <- st.tcs.get
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      _        <- ctr.lightPath(LightSource.AO, LightSink.GmosNorth)
      r1       <- st.tcs.get
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(0.some)
                      .focus(_.aoName.value)
                      .replace("IN".some)
                      .focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      _        <- st.tcs.update(_.focus(_.aoFoldMech.parkDir.value).replace(CadDirective.CLEAR.some))
      _        <- ctr.lightPath(LightSource.GCAL, LightSink.GmosNorth)
      r2       <- st.tcs.get
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(0.some)
                      .focus(_.aoName.value)
                      .replace("IN".some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.AcqCamNorth)
      r3       <- st.tcs.get
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      _        <- ctr.lightPath(LightSource.AO, LightSink.AcqCamNorth)
      r4       <- st.tcs.get
    } yield {
      assert(r0.aoFoldMech.parkDir.connected)
      assert(r0.scienceFoldMech.position.connected)
      assert(!r0.hrwfsMech.parkDir.connected)
      assertEquals(r0.scienceFoldMech.position.value, "gmos3".some)
      assert(r1.aoFoldMech.position.connected)
      assertEquals(r1.aoFoldMech.position.value, "IN".some)
      assertEquals(r1.scienceFoldMech.position.value, "ao2gmos3".some)
      assertEquals(r2.aoFoldMech.parkDir.value, CadDirective.CLEAR.some)
      assertEquals(r2.scienceFoldMech.position.value, "gcal2gmos3".some)
      assert(r3.hrwfsMech.position.connected)
      assertEquals(r3.scienceFoldMech.parkDir.value, CadDirective.MARK.some)
      assertEquals(r3.hrwfsMech.position.value, "IN".some)
      assertEquals(r4.aoFoldMech.position.value, "IN".some)
      assertEquals(r4.scienceFoldMech.position.value, "ao2ac".some)
    }
  }

  epicsTest("Wait for PWFS2 to park before moving the AO fold") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(
                    _.focus(_.gmosPort.value)
                      .replace(3.some)
                      .focus(_.p2Parked.value)
                      .replace(0.some)
                      .focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      fiber    <- ctr.lightPath(LightSource.AO, LightSink.GmosNorth).start
      _        <- IO.sleep(FiniteDuration(5, SECONDS))
      before   <- st.tcs.get
      _        <- st.ags.update(_.focus(_.p2Parked.value).replace(1.some))
      _        <- fiber.joinWithNever
      after    <- st.tcs.get
    } yield {
      assertEquals(before.pwfs2Probe.parkDir.value, CadDirective.MARK.some)
      assertNotEquals(before.aoFoldMech.position.value, "IN".some)
      assertEquals(after.aoFoldMech.position.value, "IN".some)
    }
  }

  epicsTest("Keep waiting for PWFS2 to park if its status cannot be read for a while") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(
                    _.focus(_.gmosPort.value)
                      .replace(3.some)
                      .focus(_.p2Parked.value)
                      .replace(0.some)
                      .focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      fiber    <- ctr.lightPath(LightSource.AO, LightSink.GmosNorth).start
      _        <- IO.sleep(FiniteDuration(2, SECONDS))
      _        <- st.ags.update(_.focus(_.p2Parked.value).replace(none))
      _        <- IO.sleep(FiniteDuration(3, SECONDS))
      _        <- st.ags.update(_.focus(_.p2Parked.value).replace(1.some))
      _        <- fiber.joinWithNever
      after    <- st.tcs.get
    } yield assertEquals(after.aoFoldMech.position.value, "IN".some)
  }

  epicsTest("Fail if PWFS2 does not park before moving the AO fold") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(
                    _.focus(_.gmosPort.value)
                      .replace(3.some)
                      .focus(_.p2Parked.value)
                      .replace(0.some)
                      .focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      r        <- ctr.lightPath(LightSource.AO, LightSink.GmosNorth).attempt
      tcs      <- st.tcs.get
    } yield {
      assert(r.isLeft)
      assertNotEquals(tcs.aoFoldMech.position.value, "IN".some)
    }
  }

  epicsTest("Don't reconfigure light path") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                      .focus(_.sfName.value)
                      .replace("gmos3".some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.GmosSouth)
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(0.some)
                      .focus(_.aoName.value)
                      .replace("IN".some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                      .focus(_.sfName.value)
                      .replace("ao2gmos3".some)
                  )
      _        <- ctr.lightPath(LightSource.AO, LightSink.GmosSouth)
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(0.some)
                      .focus(_.aoName.value)
                      .replace("IN".some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                      .focus(_.sfName.value)
                      .replace("gcal2gmos3".some)
                  )
      _        <- ctr.lightPath(LightSource.GCAL, LightSink.GmosSouth)
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(1.some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.AcqCamSouth)
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(0.some)
                      .focus(_.aoName.value)
                      .replace("IN".some)
                      .focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                      .focus(_.sfName.value)
                      .replace("ao2ac".some)
                  )
      _        <- ctr.lightPath(LightSource.AO, LightSink.AcqCamSouth)
      r0       <- st.tcs.get
    } yield {
      assert(!r0.scienceFoldMech.position.connected)
      assert(!r0.scienceFoldMech.parkDir.connected)
      assert(!r0.hrwfsMech.position.connected)
      assert(!r0.hrwfsMech.parkDir.connected)
      assert(!r0.aoFoldMech.position.connected)
      assert(!r0.aoFoldMech.parkDir.connected)
    }
  }

  epicsTest("Light path special cases for Alopeke and Maroonx at GN") {
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _        <- st.ags.update(
                    _.focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.Alopeke)
      r0       <- st.tcs.get
      _        <- ctr.lightPath(LightSource.Sky, LightSink.MaroonX)
      r1       <- st.tcs.get
    } yield {
      assert(r0.scienceFoldMech.position.connected)
      assertEquals(r0.scienceFoldMech.position.value, "visitor2".some)
      assert(r1.scienceFoldMech.parkDir.connected)
      assert(r1.hrwfsMech.position.connected)
      assertEquals(r1.hrwfsMech.position.value, "OUT".some)
    }
  }

  epicsTest("Light path special cases for Zorro at GS") {
    for {
      x        <- createController(site = Site.GS)
      (st, ctr) = x
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _        <- st.ags.update(
                    _.focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                      .focus(_.sfParked.value)
                      .replace(0.some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.Zorro)
      r0       <- st.tcs.get
    } yield {
      assert(r0.scienceFoldMech.position.connected)
      assertEquals(r0.scienceFoldMech.position.value, "visitor2".some)
    }
  }

  epicsTest("SC-7053 Don't park HR pickoff mirror unless light goes to instrument in bottom port") {
    for {
      x        <- createController(site = Site.GS)
      (st, ctr) = x
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _        <- st.ags.update(
                    _.focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.GmosSouth)
      r0       <- st.tcs.get
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(1.some))
      _        <- st.ags.update(
                    _.focus(_.hwParked.value)
                      .replace(0.some)
                      .focus(_.hwName.value)
                      .replace("IN".some)
                  )
      _        <- ctr.lightPath(LightSource.Sky, LightSink.GmosSouth)
      r1       <- st.tcs.get
    } yield {
      assert(!r0.hrwfsMech.parkDir.connected)
      assert(r1.hrwfsMech.parkDir.connected)
      assertEquals(r1.hrwfsMech.parkDir.value, CadDirective.MARK.some)
    }
  }

  epicsTest("Apply acquisition offset") {
    val pOffset  = Angle.fromMicroarcseconds(4000000)
    val qOffset  = Angle.fromMicroarcseconds(-3000000)
    val expFrame = 2
    val expSize  = 5.0
    val expAngle = Angle.fromDoubleRadians(Math.atan2(4.0, 3.0)).toDoubleDegrees
    val expVt    = -(0x0002 | 0x0004 | 0x0008)

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithOiState))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.acquisitionAdj(Offset(Offset.P(pOffset), Offset.Q(qOffset)), none, none)(
                     GuideConfig(guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS), none)
                   )
      r1        <- st.tcs.get
    } yield {
      assert(r1.inPosition.connected)
      assert(r1.originAdjust.frame.connected)
      assert(r1.originAdjust.size.connected)
      assert(r1.originAdjust.angle.connected)
      assert(r1.originAdjust.vt.connected)
      r1.originAdjust.frame.value
        .flatMap(_.toIntOption)
        .map(x => assertEquals(x, expFrame))
        .getOrElse(fail("No value for parameter frame"))
      r1.originAdjust.size.value
        .flatMap(_.toDoubleOption)
        .map(x => assertEqualsDouble(x, expSize, 1e-6))
        .getOrElse(fail("No value for parameter size"))
      r1.originAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .map(x => assertEqualsDouble(x, expAngle, 1e-6))
        .getOrElse(fail("No value for parameter angle"))
      r1.originAdjust.vt.value
        .flatMap(_.toIntOption)
        .map(x => assertEquals(x, expVt))
        .getOrElse(fail("No value for parameter vt"))
      checkPauseResumeGuide(r1, guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS))
    }
  }

  private def testWfsSky(
    guideCfg:   TelescopeGuideConfig,
    wfsStL:     Lens[State, ProbeTrackingStateState],
    cmdL:       Getter[TcsBaseController[IO], TimeSpan => GuideConfig => IO[ApplyCommandResult]],
    dfn:        Getter[StateRefs[IO], IO[TestChannel.State[String]]],
    guideState: GuideConfigState,
    prefix:     String = ""
  )(using Dispatcher[IO]): IO[Unit] = {
    val expTime = TimeSpan.unsafeFromMicroseconds(50000)

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, wfsStL)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideState))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- cmdL.get(ctr)(expTime)(GuideConfig(guideCfg, none))
      r1        <- st.tcs.get
      sdf       <- dfn.get(st)
    } yield {
      assert(sdf.connected)
      assertEquals(sdf.value, s"${prefix}20Hz.fits".some)

      checkPauseResumeGuide(r1, guideCfg)

      assert(r1.targetFilter.shortcircuit.connected)
      assertEquals(r1.targetFilter.shortcircuit.value, "Closed".some)
      assert(r1.targetAdjust.size.connected)
      r1.targetAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, -60.0, 1e-6))
      assert(r1.targetAdjust.angle.connected)
      r1.targetAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v => assertEqualsDouble(v, 0.0, 1e-6))
    }
  }

  epicsTest("Take PWFS1 sky") {
    testWfsSky(
      guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1),
      Focus[State](_.pwfs1TrackingState),
      Getter[TcsBaseController[IO], TimeSpan => GuideConfig => IO[ApplyCommandResult]](_.pwfs1Sky),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.tcs.get.map(_.pwfs1.dark)),
      guideWithP1State,
      "p1_"
    )
  }

  epicsTest("Take PWFS2 sky") {
    testWfsSky(
      guideConfig(TipTiltSource.PWFS2, M1Source.PWFS2),
      Focus[State](_.pwfs2TrackingState),
      Getter[TcsBaseController[IO], TimeSpan => GuideConfig => IO[ApplyCommandResult]](_.pwfs2Sky),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.tcs.get.map(_.pwfs2.dark)),
      guideWithP2State,
      "p2_"
    )
  }

  epicsTest("Take OIWFS sky") {
    testWfsSky(
      guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS),
      Focus[State](_.oiwfsTrackingState),
      Getter[TcsBaseController[IO], TimeSpan => GuideConfig => IO[ApplyCommandResult]](_.oiwfsSky),
      Getter[StateRefs[IO], IO[TestChannel.State[String]]](_.oi.get.map(_.seqDarkFilename)),
      guideWithOiState
    )
  }

  epicsTest("Apply target correction") {
    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithOiState))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.targetAdjust(VirtualTelescope.SourceA,
                                    HandsetAdjustment.EquatorialAdjustment(Angle.fromDoubleArcseconds(-8.0),
                                                                           Angle.fromDoubleArcseconds(6.0)
                                    ),
                                    true
                   )(GuideConfig(guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS), none))
      r1        <- st.tcs.get
      _         <- ctr.targetAdjust(
                     VirtualTelescope.Oiwfs,
                     HandsetAdjustment.InstrumentAdjustment(
                       Offset(Offset.P(Angle.fromDoubleArcseconds(-3.0)),
                              Offset.Q(Angle.fromDoubleArcseconds(3.0))
                       )
                     ),
                     true
                   )(GuideConfig(guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS), none))
      r2        <- st.tcs.get
    } yield {
      checkPauseResumeGuide(r1, guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS))

      assert(r1.targetAdjust.frame.connected)
      assert(r1.targetAdjust.size.connected)
      assert(r1.targetAdjust.angle.connected)
      assert(r1.targetAdjust.vt.connected)
      assertEquals(r1.targetAdjust.frame.value.flatMap(_.toIntOption), 3.some)
      r1.targetAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 10.0, 1e-6))
      r1.targetAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v =>
          assertEqualsDouble(normalizeAnglePosDegree(v),
                             normalizeAnglePosDegree(Math.toDegrees(Math.atan2(-8.0, 6.0))),
                             1e-6
          )
        )
      assertEquals(r1.targetAdjust.vt.value.flatMap(_.toIntOption), (-2).some)
      assertEquals(r2.targetAdjust.frame.value.flatMap(_.toIntOption), 2.some)
      r2.targetAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 3.0 * Math.sqrt(2.0), 1e-6))
      r2.targetAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v => assertEqualsDouble(v, 225.0, 1e-6))
      assertEquals(r2.targetAdjust.vt.value.flatMap(_.toIntOption), (-64).some)
    }
  }

  epicsTest("Apply origin correction") {
    val guideCfg = TelescopeGuideConfig(
      mountGuide = MountGuideOption.MountGuideOn,
      m1Guide = M1GuideConfig.M1GuideOn(M1Source.OIWFS),
      m2Guide = M2GuideOn(ComaOption.ComaOn, Set(TipTiltSource.OIWFS)),
      dayTimeMode = Some(false),
      probeGuide = none
    )

    val expectedVTMask: Int = -(2 | 4 | 8)

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithOiState))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.originAdjust(HandsetAdjustment.EquatorialAdjustment(Angle.fromDoubleArcseconds(-8.0),
                                                                           Angle.fromDoubleArcseconds(6.0)
                                    ),
                                    true
                   )(GuideConfig(guideCfg, none))
      r1        <- st.tcs.get
      _         <- ctr.originAdjust(HandsetAdjustment.InstrumentAdjustment(
                                      Offset(Offset.P(Angle.fromDoubleArcseconds(-3.0)),
                                             Offset.Q(Angle.fromDoubleArcseconds(3.0))
                                      )
                                    ),
                                    true
                   )(GuideConfig(guideCfg, none))
      r2        <- st.tcs.get
    } yield {
      checkPauseResumeGuide(r2, guideCfg)

      assert(r1.originAdjust.frame.connected)
      assert(r1.originAdjust.size.connected)
      assert(r1.originAdjust.angle.connected)
      assert(r1.originAdjust.vt.connected)
      assertEquals(r1.originAdjust.frame.value.flatMap(_.toIntOption), 3.some)
      r1.originAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 10.0, 1e-6))
      r1.originAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v =>
          assertEqualsDouble(normalizeAnglePosDegree(v),
                             normalizeAnglePosDegree(Math.toDegrees(Math.atan2(-8.0, 6.0))),
                             1e-6
          )
        )
      assertEquals(r1.originAdjust.vt.value.flatMap(_.toIntOption), expectedVTMask.some)
      assertEquals(r2.originAdjust.frame.value.flatMap(_.toIntOption), 2.some)
      r2.originAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 3.0 * Math.sqrt(2.0), 1e-6))
      r2.originAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v => assertEqualsDouble(v, 225.0, 1e-6))
      assertEquals(r2.originAdjust.vt.value.flatMap(_.toIntOption), expectedVTMask.some)
    }
  }

  private def checkFocalPlaneOffset(
    obtained: FocalPlaneOffsetCommandState,
    expX:     Double,
    expY:     Double
  ): Unit = {
    obtained.offsetX.value
      .flatMap(_.toDoubleOption)
      .fold(fail("No X value set"))(v => assertEqualsDouble(v, expX, 1e-6))
    obtained.offsetY.value
      .flatMap(_.toDoubleOption)
      .fold(fail("No Y value set"))(v => assertEqualsDouble(v, expY, 1e-6))
  }

  private def checkTracking(obtained: ProbeTrackingState, expected: TrackingConfig): Unit = {
    assertEquals(obtained.nodAchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                 expected.nodAchopA.fold(BinaryOnOff.On, BinaryOnOff.Off).some
    )
    assertEquals(obtained.nodAchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                 expected.nodAchopB.fold(BinaryOnOff.On, BinaryOnOff.Off).some
    )
    assertEquals(obtained.nodBchopA.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                 expected.nodBchopA.fold(BinaryOnOff.On, BinaryOnOff.Off).some
    )
    assertEquals(obtained.nodBchopB.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                 expected.nodBchopB.fold(BinaryOnOff.On, BinaryOnOff.Off).some
    )
  }

  epicsTest("Offset command disables guiding and PWFS1 probe tracking when guiding is false") {
    val guideCfg    = guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1)
    val offsetP     = Angle.fromBigDecimalArcseconds(5.0)
    val offsetQ     = Angle.fromBigDecimalArcseconds(0.0)
    // Use the same Angle -> Distance conversion the production code uses, so the expected
    // value matches its internal rounding exactly.
    val expectedXmm =
      Angle.fromBigDecimalArcseconds(-5.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val expectedYmm =
      Angle.fromBigDecimalArcseconds(0.0).toLengthInFocalPlane.toMillimeters.value.toDouble

    for {
      (st, ctr) <- createController()
      // Initial state: PWFS1 is tracking (both the live tracking-status channels offset()
      // reads via getProbesGuideState, and the command echo channels). Also set the separate live
      // guide-status mirror (guideStatus, read by getGuideState) to "guiding", since that is
      // what offset() actually consults to decide whether to pause.
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _         <- ctr.pwfs1ProbeTracking(TrackingConfig.defaultTracking)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- st.tcs.update(_.focus(_.instrAA.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAX.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAY.value).replace(0.0.some))
      _         <- ctr.offset(Offset(Offset.P(offsetP), Offset.Q(offsetQ)), guiding = false)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.defaultTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.noTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield {
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandA, expectedXmm, expectedYmm)
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandB, expectedXmm, expectedYmm)
      checkTracking(r1.pwfs1Tracking, TrackingConfig.noTracking)
      checkTracking(r1.pwfs2Tracking, TrackingConfig.noTracking)
      checkTracking(r1.oiwfsTracking, TrackingConfig.noTracking)
      checkPauseResumeGuide(r1, noGuideConfig)
    }
  }

  epicsTest("Offset command restores guiding and PWFS1 probe tracking when guiding is true") {
    val guideCfg      = guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1)
    val offsetP       = Angle.fromBigDecimalArcseconds(5.0)
    val offsetQ       = Angle.fromBigDecimalArcseconds(0.0)
    // Use the same Angle -> Distance conversion the production code uses, so the expected
    // value matches its internal rounding exactly.
    val expectedXmm   =
      Angle.fromBigDecimalArcseconds(-5.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val expectedYmm   =
      Angle.fromBigDecimalArcseconds(0.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val rememberedCfg = TrackingConfig.defaultTracking

    for {
      (st, ctr) <- createController()
      // First bring guiding fully up while PWFS1 is tracking, set the separate
      // live guide-status mirror (guideStatus, read by getGuideState) to "not guiding", and
      // mark PWFS1 as not currently tracking, matching the "no guiding, tracking disabled"
      // starting point.
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(GuideConfigState.default))
      _         <- st.tcs.update(
                     _.focus(_.pwfs1TrackingState).replace(
                       ProbeTrackingStateState(
                         TestChannel.State.of("Off"),
                         TestChannel.State.of("Off"),
                         TestChannel.State.of("Off"),
                         TestChannel.State.of("Off")
                       )
                     )
                   )
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- st.tcs.update(_.focus(_.instrAA.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAX.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAY.value).replace(0.0.some))
      _         <- ctr.offset(Offset(Offset.P(offsetP), Offset.Q(offsetQ)), guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(rememberedCfg, TrackingConfig.noTracking, TrackingConfig.noTracking)
                   )
      r1        <- st.tcs.get
    } yield {
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandA, expectedXmm, expectedYmm)
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandB, expectedXmm, expectedYmm)
      checkTracking(r1.pwfs1Tracking, rememberedCfg)
      checkTracking(r1.pwfs2Tracking, TrackingConfig.noTracking)
      checkTracking(r1.oiwfsTracking, TrackingConfig.noTracking)
      checkPauseResumeGuide(r1, guideCfg)
    }
  }

  epicsTest("Offset command does not reapply an offset when the telescope is already there") {
    val offsetP     = Angle.fromBigDecimalArcseconds(5.0)
    val expectedXmm =
      Angle.fromBigDecimalArcseconds(-5.0).toLengthInFocalPlane.toMillimeters.value.toDouble

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- st.tcs.update(_.focus(_.instrAA.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAX.value).replace(expectedXmm.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAY.value).replace(0.0.some))
      _         <- ctr.offset(Offset(Offset.P(offsetP), Offset.Q(Angle.Angle0)), guiding = true)(
                     GuideConfig(guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1), none),
                     WfsGuideStates(TrackingConfig.defaultTracking,
                                    TrackingConfig.defaultTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield {
      assertEquals(r1.focalPlaneOffsetCommandA.offsetX.value, none)
      assertEquals(r1.focalPlaneOffsetCommandA.offsetY.value, none)
    }
  }

  epicsTest("Offset command sends the absolute offset, not the displacement from the current one") {
    val offsetP     = Angle.fromBigDecimalArcseconds(5.0)
    val expectedXmm =
      Angle.fromBigDecimalArcseconds(-5.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val expectedYmm =
      Angle.fromBigDecimalArcseconds(0.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val currentXmm  = 1.5
    val currentYmm  = -0.7

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- st.tcs.update(_.focus(_.instrAA.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAX.value).replace(currentXmm.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAY.value).replace(currentYmm.some))
      _         <- ctr.offset(Offset(Offset.P(offsetP), Offset.Q(Angle.Angle0)), guiding = true)(
                     GuideConfig(guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1), none),
                     WfsGuideStates(TrackingConfig.defaultTracking,
                                    TrackingConfig.defaultTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield {
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandA, expectedXmm, expectedYmm)
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandB, expectedXmm, expectedYmm)
    }
  }

  epicsTest("Central wavelength command waits for the telescope to be in position if it changed") {
    val wavelength = Wavelength.decimalMicrometers.getOption(BigDecimal(0.5)).get

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.sourceAWavelength.value).replace(1000.0.some))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("FALSE".some))
      r         <- ctr.centralWavelength(wavelength).timeout(FiniteDuration(3, TimeUnit.SECONDS)).attempt
    } yield assert(r.left.exists(_.isInstanceOf[java.util.concurrent.TimeoutException]))
  }

  private def lightPathAtGnPort3(
    sfParked: Int,
    sfName:   Option[String]
  )(using Dispatcher[IO]): IO[(StateRefs[IO], TcsBaseControllerEpics[IO])] =
    for {
      x        <- createController(site = Site.GN)
      (st, ctr) = x
      _        <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _        <- st.ags.update(
                    _.focus(_.aoParked.value)
                      .replace(1.some)
                      .focus(_.hwParked.value)
                      .replace(1.some)
                      .focus(_.sfParked.value)
                      .replace(sfParked.some)
                      .focus(_.sfName.value)
                      .replace(sfName)
                  )
      // The telescope is in position, the A&G mechanisms are not
      _        <- st.tcs.update(_.focus(_.agInPosition.value).replace(0.0.some))
    } yield (st, ctr)

  epicsTest("Light path command waits for the A&G mechanisms to be in position if one moves") {
    for {
      (_, ctr) <- lightPathAtGnPort3(sfParked = 1, sfName = none)
      r        <- ctr
                    .lightPath(LightSource.Sky, LightSink.GmosNorth)
                    .timeout(FiniteDuration(3, TimeUnit.SECONDS))
                    .attempt
    } yield assert(r.left.exists(_.isInstanceOf[java.util.concurrent.TimeoutException]))
  }

  epicsTest("Light path command does not wait for the A&G mechanisms if none has to move") {
    for {
      (_, ctr) <- lightPathAtGnPort3(sfParked = 0, sfName = "gmos3".some)
      r        <- ctr
                    .lightPath(LightSource.Sky, LightSink.GmosNorth)
                    .timeout(FiniteDuration(3, TimeUnit.SECONDS))
    } yield assertEquals(r, ApplyCommandResult.Completed)
  }

  // The focal plane offset in mm that the TCS must receive, calculated with plain doubles.
  private def expectedFocalPlaneMm(p: Double, q: Double, iaaDeg: Double): (Double, Double) = {
    val iaa = Math.toRadians(iaaDeg)
    ((-p * Math.cos(iaa) - q * Math.sin(iaa)) / 1.61144,
     (p * Math.sin(iaa) - q * Math.cos(iaa)) / 1.61144
    )
  }

  List(
    (-10.0, 0.0, 0.0),
    (10.0, 0.0, 33.0),
    (-10.0, 0.0, 33.0),
    (0.0, -10.0, 33.0),
    (-10.0, -10.0, 33.0),
    (-10.0, 5.0, -45.0)
  ).foreach { case (p, q, iaaDeg) =>
    epicsTest(s"Offset command writes the right focal plane offset for p=$p, q=$q, iaa=$iaaDeg") {
      val (expectedX, expectedY) = expectedFocalPlaneMm(p, q, iaaDeg)

      for {
        (st, ctr) <- createController()
        _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
        _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
        _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
        _         <- st.tcs.update(_.focus(_.instrAA.value).replace(iaaDeg.some))
        _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAX.value).replace(0.0.some))
        _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAY.value).replace(0.0.some))
        _         <- ctr.offset(
                       Offset(Offset.P(Angle.fromBigDecimalArcseconds(BigDecimal(p))),
                              Offset.Q(Angle.fromBigDecimalArcseconds(BigDecimal(q)))
                       ),
                       guiding = true
                     )(
                       GuideConfig(guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1), none),
                       WfsGuideStates(TrackingConfig.defaultTracking,
                                      TrackingConfig.defaultTracking,
                                      TrackingConfig.defaultTracking
                       )
                     )
        r1        <- st.tcs.get
      } yield List(r1.focalPlaneOffsetCommandA, r1.focalPlaneOffsetCommandB).foreach { o =>
        o.offsetX.value
          .flatMap(_.toDoubleOption)
          .fold(fail("No X value set"))(v => assertEqualsDouble(v, expectedX, 2e-3))
        o.offsetY.value
          .flatMap(_.toDoubleOption)
          .fold(fail("No Y value set"))(v => assertEqualsDouble(v, expectedY, 2e-3))
      }
    }
  }

  epicsTest("Central wavelength command sets the same wavelength on both source A and B beams") {
    val wavelength      = Wavelength.decimalMicrometers.getOption(BigDecimal(0.5)).get
    val expectedWavelµm = Wavelength.decimalMicrometers.reverseGet(wavelength).doubleValue

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.sourceAWavelength.value).replace(1000.0.some))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.centralWavelength(wavelength)
      r1        <- st.tcs.get
    } yield {
      assert(r1.wavelSourceA.connected)
      assert(r1.wavelSourceB.connected)
      r1.wavelSourceA.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No Source A wavelength set"))(v => assertEqualsDouble(v, expectedWavelµm, 1e-6))
      r1.wavelSourceB.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No Source B wavelength set"))(v => assertEqualsDouble(v, expectedWavelµm, 1e-6))
    }
  }

  epicsTest(
    "Central wavelength command does not wait for the telescope if the wavelength is unchanged"
  ) {
    val wavelength = Wavelength.decimalMicrometers.getOption(BigDecimal(0.5)).get

    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.sourceAWavelength.value).replace(5000.0.some))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("FALSE".some))
      r         <- ctr.centralWavelength(wavelength).timeout(FiniteDuration(3, TimeUnit.SECONDS))
    } yield assertEquals(r, ApplyCommandResult.Completed)
  }

  epicsTest(
    "ConfigureStep command applies offset, wavelength and light path together, and pauses guiding when guiding is false"
  ) {
    val guideCfg        = guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1)
    val offsetP         = Angle.fromBigDecimalArcseconds(5.0)
    val offsetQ         = Angle.fromBigDecimalArcseconds(0.0)
    // Use the same Angle -> Distance conversion the production code uses, so the expected
    // value matches its internal rounding exactly.
    val expectedXmm     =
      Angle.fromBigDecimalArcseconds(-5.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val expectedYmm     =
      Angle.fromBigDecimalArcseconds(0.0).toLengthInFocalPlane.toMillimeters.value.toDouble
    val wavelength      = Wavelength.decimalMicrometers.getOption(BigDecimal(0.5)).get
    val expectedWavelµm = Wavelength.decimalMicrometers.reverseGet(wavelength).doubleValue

    for {
      (st, ctr) <- createController(site = Site.GN)
      // Light path system state: Sky -> GmosNorth at port 3, matching the "Configure light path"
      // test's setup for that same transition.
      _         <- st.ags.update(_.focus(_.gmosPort.value).replace(3.some))
      _         <- st.ags.update(
                     _.focus(_.aoParked.value)
                       .replace(0.some)
                       .focus(_.aoName.value)
                       .replace("IN".some)
                       .focus(_.hwParked.value)
                       .replace(0.some)
                       .focus(_.hwName.value)
                       .replace("IN".some)
                       .focus(_.sfParked.value)
                       .replace(1.some)
                   )
      // Guiding state: PWFS1 is tracking and guiding, matching the "Offset command disables
      // guiding..." test's setup.
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _         <- ctr.pwfs1ProbeTracking(TrackingConfig.defaultTracking)
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- st.tcs.update(_.focus(_.instrAA.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAX.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.focalPlaneOffsetAY.value).replace(0.0.some))
      _         <- st.tcs.update(_.focus(_.sourceAWavelength.value).replace(1000.0.some))
      _         <- ctr.configureStep(
                     Offset(Offset.P(offsetP), Offset.Q(offsetQ)).some,
                     wavelength.some,
                     LightPath(LightSource.Sky, LightSink.GmosNorth).some,
                     none,
                     guiding = false
                   )(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.defaultTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.noTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield {
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandA, expectedXmm, expectedYmm)
      checkFocalPlaneOffset(r1.focalPlaneOffsetCommandB, expectedXmm, expectedYmm)
      r1.wavelSourceA.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No Source A wavelength set"))(v => assertEqualsDouble(v, expectedWavelµm, 1e-6))
      r1.wavelSourceB.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No Source B wavelength set"))(v => assertEqualsDouble(v, expectedWavelµm, 1e-6))
      assertEquals(r1.scienceFoldMech.position.value, "gmos3".some)
      checkTracking(r1.pwfs1Tracking, TrackingConfig.noTracking)
      checkTracking(r1.pwfs2Tracking, TrackingConfig.noTracking)
      checkTracking(r1.oiwfsTracking, TrackingConfig.noTracking)
      checkPauseResumeGuide(r1, noGuideConfig)
    }
  }

  epicsTest(
    "ConfigureStep command resumes guiding and restores tracking when guiding is true, with no offset/wavelength/lightPath change requested"
  ) {
    val guideCfg      = guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1)
    val rememberedCfg = TrackingConfig.defaultTracking

    for {
      (st, ctr) <- createController()
      // Starting point: not guiding, PWFS1 tracking off, matching the "Offset command
      // restores guiding..." test's setup.
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(GuideConfigState.default))
      _         <- st.tcs.update(
                     _.focus(_.pwfs1TrackingState).replace(
                       ProbeTrackingStateState(
                         TestChannel.State.of("Off"),
                         TestChannel.State.of("Off"),
                         TestChannel.State.of("Off"),
                         TestChannel.State.of("Off")
                       )
                     )
                   )
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(rememberedCfg, TrackingConfig.noTracking, TrackingConfig.noTracking)
                   )
      r1        <- st.tcs.get
    } yield {
      checkTracking(r1.pwfs1Tracking, rememberedCfg)
      checkTracking(r1.pwfs2Tracking, TrackingConfig.noTracking)
      checkTracking(r1.oiwfsTracking, TrackingConfig.noTracking)
      checkPauseResumeGuide(r1, guideCfg)
    }
  }

  // A configuration with a wavelength change and a light path that moves the science fold. The
  // TCS never gets in position (as when it is not tracking a target in a calibration), while the
  // A&G mechanisms do.
  private def configureStepWithTcsNeverInPosition(
    mountFollow: String
  )(using Dispatcher[IO]): IO[(StateRefs[IO], IO[ApplyCommandResult])] =
    for {
      x        <- lightPathAtGnPort3(sfParked = 1, sfName = none)
      (st, ctr) = x
      _        <- st.tcs.update(_.focus(_.inPosition.value).replace("FALSE".some))
      _        <- st.tcs.update(_.focus(_.agInPosition.value).replace(1.0.some))
      _        <- st.tcs.update(_.focus(_.sourceAWavelength.value).replace(1000.0.some))
      _        <- st.mcs.update(_.focus(_.follow).replace(TestChannel.State.of(mountFollow)))
      _        <- setWfsTrackingState(st.tcs, Focus[State](_.pwfs1TrackingState))
      _        <- st.tcs.update(_.focus(_.guideStatus).replace(GuideConfigState.default))
    } yield (st,
             ctr.configureStep(
               none,
               Wavelength.decimalMicrometers.getOption(BigDecimal(0.5)),
               LightPath(LightSource.Sky, LightSink.GmosNorth).some,
               none,
               guiding = false
             )(GuideConfig(noGuideConfig, none), WfsGuideStates.noTracking)
    )

  epicsTest("ConfigureStep command only waits for the A&G mechanisms if nothing is tracking") {
    for {
      (_, configure) <- configureStepWithTcsNeverInPosition("OFF")
      r              <- configure.timeout(FiniteDuration(10, TimeUnit.SECONDS))
    } yield assertEquals(r, ApplyCommandResult.Completed)
  }

  epicsTest("ConfigureStep command waits for the TCS to be in position if the mount is tracking") {
    for {
      (_, configure) <- configureStepWithTcsNeverInPosition("ON")
      r              <- configure.timeout(FiniteDuration(5, TimeUnit.SECONDS)).attempt
    } yield assert(r.left.exists(_.isInstanceOf[java.util.concurrent.TimeoutException]))
  }

  epicsTest(
    "ConfigureStep command applies the instrument defocus as focus offset B, leaving focus offset A unchanged"
  ) {
    val defocus = Distance.fromLongMicrometers(250)

    for {
      (st, ctr) <- createController()
      _         <- ctr.configureStep(none, none, none, defocus.some, guiding = false)(
                     GuideConfig(guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1), none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.noTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield {
      r1.focusOffsetB.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No focus offset B set"))(v =>
          assertEqualsDouble(v, defocus.toMillimeters.value.toDouble, 1e-9)
        )
      assertEquals(r1.focusOffset.value, none)
    }
  }

  epicsTest(
    "ConfigureStep command leaves focus offset B unchanged when no defocus is requested"
  ) {
    for {
      (st, ctr) <- createController()
      _         <- ctr.configureStep(none, none, none, none, guiding = false)(
                     GuideConfig(guideConfig(TipTiltSource.PWFS1, M1Source.PWFS1), none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.noTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield assertEquals(r1.focusOffsetB.value, none)
  }

  epicsTest(
    "ConfigureStep command pauses guiding, and keeps it paused, when OIWFS is an active guider and the light path does not route starlight to OIWFS's instrument"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is currently configured for GMOS, but the requested light path sends Sky light
      // to Flamingos2 instead, so OIWFS can't be guiding on that light.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      // Guiding is currently on.
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- ctr.configureStep(
                     none,
                     none,
                     LightPath(LightSource.Sky, LightSink.Flamingos2).some,
                     none,
                     guiding = true
                   )(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, noGuideConfig)
  }

  epicsTest(
    "ConfigureStep command enables guiding when OIWFS is an active guider and the light path routes starlight to OIWFS's instrument"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is currently configured for GMOS (GmosSouth, since the default site is GS), and
      // the requested light path sends Sky light to that very same instrument.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- ctr.configureStep(
                     none,
                     none,
                     LightPath(LightSource.Sky, LightSink.GmosSouth).some,
                     none,
                     guiding = true
                   )(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, guideCfg)
  }

  epicsTest(
    "ConfigureStep command keeps guiding disabled when OIWFS is an active guider, no light path change is requested, and the light path currently in effect routes starlight elsewhere"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is currently configured for GMOS, but the science fold is currently routing Sky
      // light to the acquisition camera instead.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- st.ags.update(
                     _.focus(_.sfParked.value)
                       .replace(0.some)
                       .focus(_.sfName.value)
                       .replace("ac".some)
                   )
      // Guiding is currently on.
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, noGuideConfig)
  }

  epicsTest(
    "ConfigureStep command enables guiding when OIWFS is an active guider, no light path change is requested, and the light path currently in effect routes starlight to OIWFS's instrument"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is currently configured for GMOS (GmosSouth, since the default site is GS), and
      // the science fold is currently routing Sky light to that very same instrument, at port 3.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- st.ags.update(
                     _.focus(_.sfParked.value)
                       .replace(0.some)
                       .focus(_.sfName.value)
                       .replace("gmos3".some)
                   )
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, guideCfg)
  }

  epicsTest(
    "ConfigureStep command enables guiding when OIWFS is an active guider, the science fold is parked, and OIWFS's instrument is at the bottom port with the AO fold in"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is configured for GMOS (GmosSouth, since the default site is GS), which is at the
      // bottom port (port 1). The science fold and the HR pickoff mirror stay parked (the
      // defaults), and the AO fold is in, so starlight is reaching GmosSouth via AO.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- st.ags.update(
                     _.focus(_.port1Label.value)
                       .replace("GMOS".some)
                       .focus(_.aoParked.value)
                       .replace(0.some)
                       .focus(_.aoName.value)
                       .replace("IN".some)
                   )
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, guideCfg)
  }

  epicsTest(
    "ConfigureStep command enables guiding when OIWFS is an active guider, the science fold is parked, and OIWFS's instrument is at the bottom port with the AO fold out"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is configured for GMOS (GmosSouth), which is at the bottom port. The science
      // fold, the HR pickoff mirror and the AO fold all stay at their defaults (parked/out),
      // so starlight is reaching GmosSouth straight from the sky.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- st.ags.update(_.focus(_.port1Label.value).replace("GMOS".some))
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, guideCfg)
  }

  epicsTest(
    "ConfigureStep command keeps guiding disabled when OIWFS is an active guider, the science fold is parked, and OIWFS's instrument is not at the bottom port"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is configured for GMOS, but Flamingos2 is the one at the bottom port, so the
      // parked science fold isn't sending GMOS any starlight.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- st.ags.update(_.focus(_.port1Label.value).replace("F2".some))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, noGuideConfig)
  }

  epicsTest(
    "ConfigureStep command keeps guiding disabled when OIWFS is an active guider, the science fold is parked, and the HR pickoff mirror diverts starlight to the acquisition camera"
  ) {
    val guideCfg = guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS)

    for {
      (st, ctr) <- createController()
      // OIWFS is configured for GMOS, which is at the bottom port, but the HR pickoff mirror
      // is in, diverting starlight to the acquisition camera instead.
      _         <- st.ags.update(_.focus(_.oiName.value).replace("GMOS".some))
      _         <- st.ags.update(
                     _.focus(_.port1Label.value)
                       .replace("GMOS".some)
                       .focus(_.hwParked.value)
                       .replace(0.some)
                       .focus(_.hwName.value)
                       .replace("IN".some)
                   )
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithP1State))
      _         <- ctr.configureStep(none, none, none, none, guiding = true)(
                     GuideConfig(guideCfg, none),
                     WfsGuideStates(TrackingConfig.noTracking,
                                    TrackingConfig.noTracking,
                                    TrackingConfig.defaultTracking
                     )
                   )
      r1        <- st.tcs.get
    } yield checkPauseResumeGuide(r1, noGuideConfig)
  }

  epicsTest("Apply pointing correction") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.pointingAdjust(
                     HandsetAdjustment.EquatorialAdjustment(Angle.fromDoubleArcseconds(-8.0),
                                                            Angle.fromDoubleArcseconds(6.0)
                     )
                   )
      r1        <- st.tcs.get
      _         <- ctr.pointingAdjust(
                     HandsetAdjustment.InstrumentAdjustment(
                       Offset(Offset.P(Angle.fromDoubleArcseconds(-3.0)),
                              Offset.Q(Angle.fromDoubleArcseconds(3.0))
                       )
                     )
                   )
      r2        <- st.tcs.get
      _         <- ctr.pointingAdjust(
                     HandsetAdjustment.HorizontalAdjustment(Angle.fromDoubleArcseconds(-3.0),
                                                            Angle.fromDoubleArcseconds(4.0)
                     )
                   )
      r3        <- st.tcs.get
      _         <- ctr.pointingAdjust(
                     HandsetAdjustment.FocalPlaneAdjustment(
                       FocalPlaneOffset(DeltaX(Angle.fromDoubleArcseconds(3.0)),
                                        DeltaY(Angle.fromDoubleArcseconds(4.0))
                       )
                     )
                   )
      r4        <- st.tcs.get
    } yield {
      assert(r1.pointingAdjust.frame.connected)
      assert(r1.pointingAdjust.size.connected)
      assert(r1.pointingAdjust.angle.connected)
      // Equatorial coordinates (RA, Dec)
      assertEquals(r1.pointingAdjust.frame.value.flatMap(_.toIntOption), 3.some)
      r1.pointingAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 10.0, 1e-6))
      r1.pointingAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v =>
          assertEqualsDouble(normalizeAnglePosDegree(v),
                             normalizeAnglePosDegree(Math.toDegrees(Math.atan2(-8.0, 6.0))),
                             1e-6
          )
        )
      // Instrument coordinates (P, Q)
      assertEquals(r2.pointingAdjust.frame.value.flatMap(_.toIntOption), 2.some)
      r2.pointingAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 3.0 * Math.sqrt(2.0), 1e-6))
      r2.pointingAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v => assertEqualsDouble(v, 225.0, 1e-6))
      // Horizontal Coordinates (Az, El)
      assertEquals(r3.pointingAdjust.frame.value.flatMap(_.toIntOption), 0.some)
      r3.pointingAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 5.0, 1e-6))
      r3.pointingAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v =>
          assertEqualsDouble(v,
                             normalizeAnglePosDegree(Math.toDegrees(Math.atan2(-3.0, 4.0))),
                             1e-6
          )
        )
      // Focal Plane coordinates (x, y)
      assertEquals(r4.pointingAdjust.frame.value.flatMap(_.toIntOption), 1.some)
      r4.pointingAdjust.size.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No size value set"))(v => assertEqualsDouble(v, 5.0, 1e-6))
      r4.pointingAdjust.angle.value
        .flatMap(_.toDoubleOption)
        .fold(fail("No angle value set"))(v =>
          assertEqualsDouble(v,
                             normalizeAnglePosDegree(Math.toDegrees(Math.atan2(-3.0, 4.0))),
                             1e-6
          )
        )
    }
  }

  epicsTest("Absorb target correction") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.targetOffsetAbsorb(VirtualTelescope.SourceA)
      r1        <- st.tcs.get
      _         <- ctr.targetOffsetAbsorb(VirtualTelescope.Oiwfs)
      r2        <- st.tcs.get
    } yield {
      assert(r1.targetOffsetAbsorb.vt.connected)
      assert(r1.targetOffsetAbsorb.index.connected)
      assertEquals(r1.targetOffsetAbsorb.vt.value, "SOURCE A".some)
      assertEquals(r1.targetOffsetAbsorb.index.value, "all".some)
      assertEquals(r2.targetOffsetAbsorb.vt.value, "OIWFS".some)
      assertEquals(r2.targetOffsetAbsorb.index.value, "0".some)
    }
  }

  epicsTest("Clear target correction") {
    val guideCfg = TelescopeGuideConfig(
      mountGuide = MountGuideOption.MountGuideOn,
      m1Guide = M1GuideConfig.M1GuideOn(M1Source.OIWFS),
      m2Guide = M2GuideOn(ComaOption.ComaOn, Set(TipTiltSource.OIWFS)),
      dayTimeMode = Some(false),
      probeGuide = none
    )

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithOiState))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.targetOffsetClear(VirtualTelescope.SourceA, true)(GuideConfig(guideCfg, none))
      r1        <- st.tcs.get
    } yield {
      checkPauseResumeGuide(r1, guideConfig(TipTiltSource.OIWFS, M1Source.OIWFS))

      assert(r1.targetOffsetClear.vt.connected)
      assert(r1.targetOffsetClear.index.connected)
      assertEquals(r1.targetOffsetClear.vt.value, "SOURCE A".some)
      assertEquals(r1.targetOffsetClear.index.value, "all".some)
    }
  }

  epicsTest("Absorb origin correction") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.originOffsetAbsorb
      r1        <- st.tcs.get
    } yield {
      assert(r1.originOffsetAbsorb.vt.connected)
      assert(r1.originOffsetAbsorb.index.connected)
      assertEquals(r1.originOffsetAbsorb.vt.value, "SOURCE C".some)
      assertEquals(r1.originOffsetAbsorb.index.value, "all".some)
    }
  }

  epicsTest("Clear origin correction") {
    val guideCfg = TelescopeGuideConfig(
      mountGuide = MountGuideOption.MountGuideOn,
      m1Guide = M1GuideConfig.M1GuideOn(M1Source.OIWFS),
      m2Guide = M2GuideOn(ComaOption.ComaOn, Set(TipTiltSource.OIWFS)),
      dayTimeMode = Some(false),
      probeGuide = none
    )

    for {
      (st, ctr) <- createController()
      _         <- setWfsTrackingState(st.tcs, Focus[State](_.oiwfsTrackingState))
      _         <- st.tcs.update(_.focus(_.guideStatus).replace(guideWithOiState))
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.originOffsetClear(true)(GuideConfig(guideCfg, none))
      r1        <- st.tcs.get
    } yield {
      checkPauseResumeGuide(r1, guideCfg)

      assert(r1.originOffsetClear.vt.connected)
      assert(r1.originOffsetClear.index.connected)
      assertEquals(r1.originOffsetClear.vt.value, "SOURCE C".some)
      assertEquals(r1.originOffsetClear.index.value, "all".some)
    }
  }

  epicsTest("Clear local pointing correction") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.pointingOffsetClearLocal
      r1        <- st.tcs.get
    } yield {
      assert(r1.pointingConfig.name.connected)
      assert(r1.pointingConfig.level.connected)
      assert(r1.pointingConfig.value.connected)
      assertEquals(r1.pointingConfig.name.value, "CE".some)
      assertEquals(r1.pointingConfig.level.value, "Local".some)
      assertEquals(r1.pointingConfig.value.value, "0.0".some)
    }
  }

  epicsTest("Clear guide pointing correction") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.pointingOffsetClearGuide
      r1        <- st.tcs.get
    } yield {
      assert(r1.zeroGuideDirState.connected)
      assertEquals(r1.zeroGuideDirState.value, CadDirective.MARK.some)
    }
  }

  epicsTest("Absorb guide pointing correction") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(_.focus(_.inPosition.value).replace("TRUE".some))
      _         <- ctr.pointingOffsetAbsorbGuide
      r1        <- st.tcs.get
    } yield {
      assert(r1.absorbGuideDirState.connected)
      assertEquals(r1.absorbGuideDirState.value, CadDirective.MARK.some)
    }
  }

  epicsTest("Retrieve AC mechanism positions") {
    val result = AcMechsState(AcLens.Hrwfs.some, AcNdFilter.Nd1.some, AcFilter.Neutral.some)
    for {
      (st, ctr) <- createController()
      _         <- st.ac.update(_.focus(_.filterReadout.value).replace(result.filter.map(_.tag)))
      _         <- st.ac.update(_.focus(_.ndFilterReadout.value).replace(result.ndFilter.map(_.tag)))
      _         <- st.ac.update(_.focus(_.lensReadout.value).replace(result.lens.map(_.tag)))
      a         <- ctr.acCommands.getState
    } yield assertEquals(a, result)
  }

  epicsTest("Retrieve AC mechanism positions with undefined values") {
    val result = AcMechsState(none, none, none)
    for {
      (st, ctr) <- createController()
      _         <- st.ac.update(_.focus(_.filterReadout.value).replace("undefined".some))
      _         <- st.ac.update(_.focus(_.ndFilterReadout.value).replace("undefined".some))
      _         <- st.ac.update(_.focus(_.lensReadout.value).replace("undefined".some))
      a         <- ctr.acCommands.getState
    } yield assertEquals(a, result)
  }

  epicsTest("Set AC filter") {
    Enumerated[AcFilter].all.map { v =>
      for {
        (st, ctr) <- createController()
        _         <- ctr.acCommands.filter(v)
        r1        <- st.ac.get
      } yield {
        assert(r1.filter.connected)
        assertEquals(r1.filter.value, v.tag.some)
      }
    }.sequence
  }

  epicsTest("Set AC lens") {
    Enumerated[AcLens].all.map { v =>
      for {
        (st, ctr) <- createController()
        _         <- ctr.acCommands.lens(v)
        r1        <- st.ac.get
      } yield {
        assert(r1.lens.connected)
        assertEquals(r1.lens.value, v.tag.some)
      }
    }.sequence
  }

  epicsTest("Set AC ND filter") {
    Enumerated[AcNdFilter].all.map { v =>
      for {
        (st, ctr) <- createController()
        _         <- ctr.acCommands.ndFilter(v)
        r1        <- st.ac.get
      } yield {
        assert(r1.ndFilter.connected)
        assertEquals(r1.ndFilter.value, v.tag.some)
      }
    }.sequence
  }

  epicsTest("Set AC window") {
    val v = AcWindow.Square200(489, 377)
    for {
      (st, ctr) <- createController()
      _         <- ctr.acCommands.windowSize(v)
      r1        <- st.ac.get
    } yield {
      assert(r1.windowing.connected)
      assertEquals(r1.windowing.value, "1".some)
      assert(r1.binning.connected)
      assertEquals(r1.binning.value, "0".some)
      assert(r1.centerX.connected)
      assertEquals(r1.centerX.value, v.centerX.toString.some)
      assert(r1.centerY.connected)
      assertEquals(r1.centerY.value, v.centerY.toString.some)
      assert(r1.width.connected)
      assertEquals(r1.width.value, "200".some)
      assert(r1.height.connected)
      assertEquals(r1.height.value, "200".some)
    }
  }

  epicsTest("Set PWFS1 filter") {
    val v = PwfsFilter.Neutral

    for {
      (st, ctr) <- createController()
      _         <- ctr.pwfs1Mechs.filter(v)
      r1        <- st.tcs.get
    } yield {
      assert(r1.p1Filter.connected)
      assertEquals(r1.p1Filter.value, "neutral".some)
    }

  }

  epicsTest("Set PWFS1 field stop") {
    val v = PwfsFieldStop.Fs3_2

    for {
      (st, ctr) <- createController()
      _         <- ctr.pwfs1Mechs.fieldStop(v)
      r1        <- st.tcs.get
    } yield {
      assert(r1.p1FieldStop.connected)
      assertEquals(r1.p1FieldStop.value, "3.2".some)
    }

  }

  epicsTest("Set PWFS2 filter") {
    val v = PwfsFilter.Green

    for {
      (st, ctr) <- createController()
      _         <- ctr.pwfs2Mechs.filter(v)
      r1        <- st.tcs.get
    } yield {
      assert(r1.p2Filter.connected)
      assertEquals(r1.p2Filter.value, "Green".some)
    }

  }

  epicsTest("Set PWFS2 field stop") {
    val v = PwfsFieldStop.Fs1_6

    for {
      (st, ctr) <- createController()
      _         <- ctr.pwfs2Mechs.fieldStop(v)
      r1        <- st.tcs.get
    } yield {
      assert(r1.p2FieldStop.connected)
      assertEquals(r1.p2FieldStop.value, "1.6".some)
    }

  }

  epicsTest("Get PWFS1 mechanisms state") {

    createController().flatMap { (st, ctr) =>
      Enumerated[PwfsFilter].all.map { v =>
        for {
          _ <- st.ags.update(_.focus(_.p1Filter.value).replace(v.encode[String].some))
          _ <- st.ags.update(_.focus(_.p1FieldStop.value).replace("undefined".some))
          r <- ctr.getPwfs1Mechs
        } yield assertEquals(r, PwfsMechsState(v.some, none))
      }.sequence *>
        Enumerated[PwfsFieldStop].all.map { f =>
          for {
            _ <- st.ags.update(_.focus(_.p1Filter.value).replace("undefined".some))
            _ <- st.ags.update(_.focus(_.p1FieldStop.value).replace(f.encode[String].some))
            r <- ctr.getPwfs1Mechs
          } yield assertEquals(r, PwfsMechsState(none, f.some))
        }.sequence
    }
  }

  epicsTest("Get PWFS2 mechanisms state") {

    createController().flatMap { (st, ctr) =>
      Enumerated[PwfsFilter].all.map { v =>
        for {
          _ <- st.ags.update(_.focus(_.p2Filter.value).replace(v.encode[String].some))
          _ <- st.ags.update(_.focus(_.p2FieldStop.value).replace("undefined".some))
          r <- ctr.getPwfs2Mechs
        } yield assertEquals(r, PwfsMechsState(v.some, none))
      }.sequence *>
        Enumerated[PwfsFieldStop].all.map { f =>
          for {
            _ <- st.ags.update(_.focus(_.p2Filter.value).replace("undefined".some))
            _ <- st.ags.update(_.focus(_.p2FieldStop.value).replace(f.encode[String].some))
            r <- ctr.getPwfs2Mechs
          } yield assertEquals(r, PwfsMechsState(none, f.some))
        }.sequence
    }
  }

  private def circularBufferTest(
    l:      Getter[StateRefs[IO], Ref[IO, TestWfsEpicsSystem.State]],
    cmd:    Getter[TcsBaseControllerEpics[IO], Boolean => IO[ApplyCommandResult]],
    oiName: String = "None",
    site:   Site = Site.GS
  )(using Dispatcher[IO]): IO[Unit] = for {
    (st, ctr) <- createController(site)
    _         <- st.ags.update(_.focus(_.oiName.value).replace(oiName.some))
    _         <- l.get(st).update(_.focus(_.circularBufferImageEnabled.value).replace("FALSE".some))
    _         <- l.get(st).update(_.focus(_.circularBufferAoEnabled.value).replace("FALSE".some))
    _         <- l.get(st).update(_.focus(_.circularBufferFgEnabled.value).replace("FALSE".some))
    _         <- cmd.get(ctr)(true)
    r1        <- l.get(st).get
    _         <- l.get(st).update(_.focus(_.circularBufferImageEnabled.value).replace("TRUE".some))
    _         <- l.get(st).update(_.focus(_.circularBufferAoEnabled.value).replace("TRUE".some))
    _         <- l.get(st).update(_.focus(_.circularBufferFgEnabled.value).replace("TRUE".some))
    _         <- cmd.get(ctr)(false)
    r2        <- l.get(st).get
  } yield {
    assert(r1.circularBufferImage.connected)
    assert(r1.circularBufferAo.connected)
    assert(r1.circularBufferFg.connected)
    assertEquals(r1.circularBufferImage.value, "1".some)
    assertEquals(r1.circularBufferAo.value, "1".some)
    assertEquals(r1.circularBufferFg.value, "1".some)
    assertEquals(r2.circularBufferImage.value, "0".some)
    assertEquals(r2.circularBufferAo.value, "0".some)
    assertEquals(r2.circularBufferFg.value, "0".some)
  }

  epicsTest("Configure GMOS OIWFS circular buffer at GS") {
    circularBufferTest(
      Getter[StateRefs[IO], Ref[IO, TestWfsEpicsSystem.State]](_.gmoi),
      Getter[TcsBaseControllerEpics[IO], Boolean => IO[ApplyCommandResult]](_.oiwfsCircularBuffer),
      "GMOS"
    )
  }

  epicsTest("Configure F2 OIWFS circular buffer at GS") {
    circularBufferTest(
      Getter[StateRefs[IO], Ref[IO, TestWfsEpicsSystem.State]](_.f2oi),
      Getter[TcsBaseControllerEpics[IO], Boolean => IO[ApplyCommandResult]](_.oiwfsCircularBuffer),
      "F2"
    )
  }

  epicsTest("Configure OIWFS circular buffer at GN") {
    circularBufferTest(
      Getter[StateRefs[IO], Ref[IO, TestWfsEpicsSystem.State]](_.oiw),
      Getter[TcsBaseControllerEpics[IO], Boolean => IO[ApplyCommandResult]](_.oiwfsCircularBuffer),
      "GNIRS",
      Site.GN
    )
  }

  epicsTest("Configure PWFS1 circular buffer") {
    circularBufferTest(
      Getter[StateRefs[IO], Ref[IO, TestWfsEpicsSystem.State]](_.p1),
      Getter[TcsBaseControllerEpics[IO], Boolean => IO[ApplyCommandResult]](_.pwfs1CircularBuffer)
    )
  }

  epicsTest("Configure PWFS2 circular buffer") {
    circularBufferTest(
      Getter[StateRefs[IO], Ref[IO, TestWfsEpicsSystem.State]](_.p2),
      Getter[TcsBaseControllerEpics[IO], Boolean => IO[ApplyCommandResult]](_.pwfs2CircularBuffer)
    )
  }

  epicsTest("Unwrap azimuth") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(
                     Focus[TestTcsEpicsSystem.State](_.demandAzimuth)
                       .replace(TestChannel.State.of(225.00343))
                   )
      _         <- ctr.azimuthUnwrap
      r1        <- st.tcs.get
      _         <- st.tcs.update(
                     Focus[TestTcsEpicsSystem.State](_.demandAzimuth)
                       .replace(TestChannel.State.of(-45.00343))
                   )
      _         <- ctr.azimuthUnwrap
      r2        <- st.tcs.get
    } yield {
      assert(r1.azimuthWrap.connected)
      assertEquals(r1.azimuthWrap.value, "-1".some)
      assertEquals(r2.azimuthWrap.value, "1".some)
    }
  }

  epicsTest("Unwrap rotator") {
    for {
      (st, ctr) <- createController()
      _         <-
        st.tcs.update(
          Focus[TestTcsEpicsSystem.State](_.demandRotator).replace(TestChannel.State.of(225.1234))
        )
      _         <- ctr.rotUnwrap
      r1        <- st.tcs.get
      _         <-
        st.tcs.update(
          Focus[TestTcsEpicsSystem.State](_.demandRotator).replace(TestChannel.State.of(-135.1234))
        )
      _         <- ctr.rotUnwrap
      r2        <- st.tcs.get
    } yield {
      assert(r1.rotatorWrap.connected)
      assertEquals(r1.rotatorWrap.value, "-1".some)
      assertEquals(r2.rotatorWrap.value, "1".some)
    }
  }

  epicsTest("Unwrap PWFS1") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.pwfs1Unwrap
      r1        <- st.tcs.get
    } yield {
      assert(r1.pwfs1UnwrapDir.connected)
      assertEquals(r1.pwfs1UnwrapDir.value, CadDirective.MARK.some)
    }
  }

  epicsTest("Unwrap PWFS2") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.pwfs2Unwrap
      r1        <- st.tcs.get
    } yield {
      assert(r1.pwfs2UnwrapDir.connected)
      assertEquals(r1.pwfs2UnwrapDir.value, CadDirective.MARK.some)
    }
  }

  epicsTest("Setup ventilation gates") {
    val eastVentPos = 0.5
    val westVentPos = 0.1
    for {
      (st, ctr) <- createController()
      _         <- ctr.ecsMoveEastVentGate(IntPercent.unsafeFrom((eastVentPos * 100.0).toInt))
      r1        <- st.tcs.get
      // The east vent gate reaches its position, so the west gate move must keep it there
      _         <- st.ecs.update(_.focus(_.eastVentGatePos).replace(TestChannel.State.of(50.0)))
      _         <- ctr.ecsMoveWestVentGate(IntPercent.unsafeFrom((westVentPos * 100.0).toInt))
      r2        <- st.tcs.get
    } yield {
      assert(r1.enclosure.ecsVentGateEast.connected)
      assertEquals(r1.enclosure.ecsVentGateEast.value.flatMap(_.toDoubleOption), eastVentPos.some)
      assertEquals(r1.enclosure.ecsVentGateWest.value.flatMap(_.toDoubleOption), 0.0.some)
      assertEquals(r2.enclosure.ecsVentGateEast.value.flatMap(_.toDoubleOption), eastVentPos.some)
      assertEquals(r2.enclosure.ecsVentGateWest.value.flatMap(_.toDoubleOption), westVentPos.some)
    }
  }

  epicsTest("Close ventilation gates") {
    for {
      (st, ctr) <- createController()
      _         <- ctr.ecsCloseEastVentGate
      e1        <- st.ecs.get
      _         <- ctr.ecsCloseWestVentGate
      e2        <- st.ecs.get
    } yield {
      assert(e1.closeEastVentGate.connected)
      assertEquals(e1.closeEastVentGate.value, 1.some)
      assertEquals(e1.closeWestVentGate.value, none)
      assertEquals(e2.closeWestVentGate.value, 1.some)
    }
  }

  epicsTest("Park shutters disables tracking and closes them") {
    for {
      (st, ctr) <- createController()
      _         <- st.tcs.update(
                     _.focus(_.enclosureState).replace(
                       EnclosureStateChannelsState(
                         TestChannel.State.of(""),
                         TestChannel.State.of(""),
                         TestChannel.State.of(""),
                         TestChannel.State.of(1),
                         TestChannel.State.of(1)
                       )
                     )
                   )
      _         <- ctr.ecsShuttersPark
      r1        <- st.tcs.get
      e1        <- st.ecs.get
    } yield {
      assertEquals(r1.enclosure.ecsShutterEnable.value.flatMap(Enumerated[BinaryOnOff].fromTag),
                   BinaryOnOff.Off.some
      )
      assert(e1.stopShuttersDir.connected)
      assertEquals(e1.stopShuttersDir.value, CadDirective.START.some)
      assert(e1.closeShutters.connected)
      assertEquals(e1.closeShutters.value, 1.some)
    }
  }

  case class StateRefs[F[_]](
    tcs:    Ref[F, TestTcsEpicsSystem.State],
    p1:     Ref[F, TestWfsEpicsSystem.State],
    p2:     Ref[F, TestWfsEpicsSystem.State],
    oiw:    Ref[F, TestWfsEpicsSystem.State],
    gmoi:   Ref[F, TestWfsEpicsSystem.State],
    f2oi:   Ref[F, TestWfsEpicsSystem.State],
    oi:     Ref[F, TestOiwfsEpicsSystem.State],
    mcs:    Ref[F, TestMcsEpicsSystem.State],
    scs:    Ref[F, TestScsEpicsSystem.State],
    crcs:   Ref[F, TestCrcsEpicsSystem.State],
    ags:    Ref[F, TestAgsEpicsSystem.State],
    ac:     Ref[F, TestAcquisitionCameraEpicsSystem.State],
    ecs:    Ref[F, TestEcsEpicsSystem.State],
    altair: Ref[F, TestAltairEpicsSystem.State]
  )

  def createController(site: Site = Site.GS)(using
    Dispatcher[IO]
  ): IO[(StateRefs[IO], TcsBaseControllerEpics[IO])] =
    createControllerWithAltair(site).map((refs, ctr, _) => (refs, ctr))

  /**
   * The controller, and the Altair controller that the controller of GN uses, so the tests can
   * configure Altair
   */
  def createControllerWithAltair(site: Site = Site.GS)(using
    Dispatcher[IO]
  ): IO[(StateRefs[IO], TcsBaseControllerEpics[IO], AltairController[IO])] =
    for {
      tcs  <- Ref.of[IO, TestTcsEpicsSystem.State](
                TestTcsEpicsSystem.defaultState
                  .focus(_.inPosition.value)
                  .replace("TRUE".some)
                  .focus(_.agInPosition.value)
                  .replace(1.0.some)
              )
      p1   <- Ref.of[IO, TestWfsEpicsSystem.State](TestWfsEpicsSystem.defaultState)
      p2   <- Ref.of[IO, TestWfsEpicsSystem.State](TestWfsEpicsSystem.defaultState)
      oiw  <- Ref.of[IO, TestWfsEpicsSystem.State](TestWfsEpicsSystem.defaultState)
      gmoi <- Ref.of[IO, TestWfsEpicsSystem.State](TestWfsEpicsSystem.defaultState)
      f2oi <- Ref.of[IO, TestWfsEpicsSystem.State](TestWfsEpicsSystem.defaultState)
      oi   <- Ref.of[IO, TestOiwfsEpicsSystem.State](TestOiwfsEpicsSystem.defaultState)
      mcs  <- Ref.of[IO, TestMcsEpicsSystem.State](TestMcsEpicsSystem.defaultState)
      scs  <- Ref.of[IO, TestScsEpicsSystem.State](TestScsEpicsSystem.defaultState)
      crcs <- Ref.of[IO, TestCrcsEpicsSystem.State](TestCrcsEpicsSystem.defaultState)
      ags  <- Ref.of[IO, TestAgsEpicsSystem.State](TestAgsEpicsSystem.defaultState)
      st   <- Ref.of[IO, TcsBaseControllerEpics.State](TcsBaseControllerEpics.State.default)
      ac   <- Ref.of[IO, TestAcquisitionCameraEpicsSystem.State](
                TestAcquisitionCameraEpicsSystem.defaultState
              )
      ecs  <- Ref.of[IO, TestEcsEpicsSystem.State](TestEcsEpicsSystem.defaultState)
      ao   <- Ref.of[IO, TestAltairEpicsSystem.State](TestAltairEpicsSystem.defaultState)
      altr <- AltairController.fromEpics[IO](TestAltairEpicsSystem.build(ao, tcs.some),
                                             TestTcsEpicsSystem.build(tcs),
                                             TestScsEpicsSystem.build(scs),
                                             DefaultTimeout
              )
    } yield {
      val oiSys = TestOiwfsEpicsSystem.build(oiw, oi)

      val result = (
        StateRefs(tcs, p1, p2, oiw, gmoi, f2oi, oi, mcs, scs, crcs, ags, ac, ecs, ao),
        (site === Site.GS).fold(
          new TcsSouthControllerEpics[IO](
            EpicsSystemsSouth(
              TestWfsEpicsSystem.build("GMOS OI", gmoi),
              TestWfsEpicsSystem.build("F2 OI", f2oi),
              BaseEpicsSystems(
                TestTcsEpicsSystem.build(tcs),
                TestWfsEpicsSystem.build("PWFS1", p1),
                TestWfsEpicsSystem.build("PWFS2", p2),
                oiSys,
                TestMcsEpicsSystem.build(mcs),
                TestScsEpicsSystem.build(scs),
                TestCrcsEpicsSystem.build(crcs),
                TestAgsEpicsSystem.build(ags, Site.GS),
                TestAcquisitionCameraEpicsSystem.build(ac),
                TestEcsEpicsSystem.build(ecs)
              )
            ),
            DefaultTimeout,
            st
          ),
          new TcsNorthControllerEpics[IO](
            EpicsSystemsNorth(
              oiSys,
              TestAltairEpicsSystem.build(ao, tcs.some),
              BaseEpicsSystems(
                TestTcsEpicsSystem.build(tcs),
                TestWfsEpicsSystem.build("PWFS1", p1),
                TestWfsEpicsSystem.build("PWFS2", p2),
                oiSys,
                TestMcsEpicsSystem.build(mcs),
                TestScsEpicsSystem.build(scs),
                TestCrcsEpicsSystem.build(crcs),
                TestAgsEpicsSystem.build(ags, Site.GN),
                TestAcquisitionCameraEpicsSystem.build(ac),
                TestEcsEpicsSystem.build(ecs)
              )
            ),
            altr,
            DefaultTimeout,
            st
          )
        )
      )

      (result._1, result._2, altr)
    }

  def normalizeAnglePosDegree(a: Double): Double =
    if (a < 0.0) a + 360.0
    else if (a >= 360.0) a - 360.0
    else a

}
