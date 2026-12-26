// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.Parallel
import cats.effect.Async
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.Temporal
import cats.syntax.all.*
import coulomb.*
import coulomb.units.accepted.ArcSecond
import fs2.Stream
import lucuma.core.enums.ComaOption
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.Instrument
import lucuma.core.enums.M1Source
import lucuma.core.enums.MountGuideOption
import lucuma.core.enums.Site
import lucuma.core.enums.TipTiltSource
import lucuma.core.math.Angle
import lucuma.core.math.HourAngle
import lucuma.core.math.Offset
import lucuma.core.math.Parallax
import lucuma.core.math.ProperMotion
import lucuma.core.math.RadialVelocity
import lucuma.core.math.Wavelength
import lucuma.core.math.units.Year
import lucuma.core.model.GuideConfig
import lucuma.core.model.IntPercent
import lucuma.core.model.M1GuideConfig
import lucuma.core.model.M2GuideConfig
import lucuma.core.model.ProbeGuide
import lucuma.core.model.TelescopeGuideConfig
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.navigate.LightSource
import lucuma.schemas.model.navigate.LightSource.sendsStarlight
import monocle.Focus
import monocle.Focus.focus
import monocle.Getter
import monocle.Lens
import mouse.all.*
import navigate.epics.VerifiedEpics
import navigate.epics.VerifiedEpics.*
import navigate.epics.given
import navigate.model.AcMechsState
import navigate.model.AcWindow
import navigate.model.AltairGuideConfig
import navigate.model.AutoparkAowfs
import navigate.model.AutoparkGems
import navigate.model.AutoparkOiwfs
import navigate.model.AutoparkPwfs1
import navigate.model.AutoparkPwfs2
import navigate.model.AzimuthAngle
import navigate.model.AzimuthAngle.given
import navigate.model.BafflesState
import navigate.model.Distance
import navigate.model.EnclosureState
import navigate.model.FocalPlaneOffset
import navigate.model.GuideState
import navigate.model.GuiderConfig
import navigate.model.GuidersQualityValues
import navigate.model.HandsetAdjustment
import navigate.model.HandsetAdjustment.HorizontalAdjustment
import navigate.model.InstrumentSpecifics
import navigate.model.LightPath
import navigate.model.MechSystemState
import navigate.model.Origin
import navigate.model.PointingCorrections
import navigate.model.PwfsMechsState
import navigate.model.ResetPointing
import navigate.model.RestoreM1Figure
import navigate.model.RotatorAngle
import navigate.model.RotatorAngle.given
import navigate.model.RotatorTrackConfig
import navigate.model.RotatorTrackingMode
import navigate.model.ShortcircuitMountFilter
import navigate.model.ShortcircuitTargetFilter
import navigate.model.SlewOptions
import navigate.model.StopGuide
import navigate.model.SwapConfig
import navigate.model.Target
import navigate.model.Target.*
import navigate.model.TargetOffsets
import navigate.model.TcsConfig
import navigate.model.TelescopeState
import navigate.model.TrackingConfig
import navigate.model.WfsConfiguration
import navigate.model.ZeroChopThrow
import navigate.model.ZeroGuideOffset
import navigate.model.ZeroInstrumentOffset
import navigate.model.ZeroMountDiffTrack
import navigate.model.ZeroMountOffset
import navigate.model.ZeroSourceDiffTrack
import navigate.model.ZeroSourceOffset
import navigate.model.enums
import navigate.model.enums.AcFilter
import navigate.model.enums.AcLens
import navigate.model.enums.AcNdFilter
import navigate.model.enums.AoFoldPosition
import navigate.model.enums.CentralBafflePosition
import navigate.model.enums.DeployableBafflePosition
import navigate.model.enums.DomeMode
import navigate.model.enums.HrwfsPickupPosition
import navigate.model.enums.LightSink
import navigate.model.enums.OiwfsWavelength
import navigate.model.enums.ParkStatus
import navigate.model.enums.ParkStatus.NotParked
import navigate.model.enums.PwfsFieldStop
import navigate.model.enums.PwfsFilter
import navigate.model.enums.QlMode
import navigate.model.enums.ShutterMode
import navigate.model.enums.UnwrapMode
import navigate.model.enums.VirtualTelescope
import navigate.server
import navigate.server.ApplyCommandResult
import navigate.server.ConnectionTimeout
import navigate.server.acm.CarState
import navigate.server.acm.GeminiApplyCommand
import navigate.server.acm.ObserveCommand
import navigate.server.ephemeris.EphemerisFile
import navigate.server.epicsdata
import navigate.server.epicsdata.AgMechPosition
import navigate.server.epicsdata.BinaryOnOff
import navigate.server.epicsdata.BinaryYesNo
import navigate.server.tcs.AcquisitionCameraEpicsSystem.*
import navigate.server.tcs.AgsEpicsSystem.PwfsAngles
import navigate.server.tcs.TcsEpicsSystem.M1Model
import navigate.server.tcs.TcsEpicsSystem.ProbeGuideState
import navigate.server.tcs.TcsEpicsSystem.ProbeTrackingCommand
import navigate.server.tcs.TcsEpicsSystem.PwfsMechCommands
import navigate.server.tcs.TcsEpicsSystem.TargetCommand
import navigate.server.tcs.TcsEpicsSystem.TcsCommands
import navigate.server.tcs.TcsEpicsSystem.WavelengthCommand
import navigate.server.tcs.TcsEpicsSystem.WfsCommands
import org.typelevel.log4cats.Logger

import java.util.concurrent.TimeUnit
import scala.annotation.unused
import scala.concurrent.duration.*
import scala.math.Ordering.Implicits.given

import TcsBaseController.AcCommands
import TcsBaseController.EquinoxDefault
import TcsBaseController.FixedSystem
import TcsBaseController.PwfsMechanismCommands
import TcsBaseController.SystemDefault
import ScienceFoldPositionCodex.*

final class LightPathException(msg: String) extends GeminiApplyCommand.ApplyCommandException(msg)

/** This class implements the common TCS commands */
abstract class TcsBaseControllerEpics[F[_]: {Async, Parallel, Logger}](
  sys:      EpicsSystems[F],
  timeout:  FiniteDuration,
  stateRef: Ref[F, TcsBaseControllerEpics.State]
) extends TcsBaseController[F] {

  import TcsBaseControllerEpics.*

  private val McsParkTimeout = FiniteDuration(60, SECONDS)

  protected val acInstrument: Instrument

  protected val site: Site

  override def mcsPark: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(McsParkTimeout)
      .mcsParkCommand
      .mark
      .post
      .verifiedRun(ConnectionTimeout)

  override def mcsFollow(enable: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .mcsFollowCommand
      .setFollow(enable)
      .post
      .verifiedRun(ConnectionTimeout)

  override def rotStop(useBrakes: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .rotStopCommand
      .setBrakes(useBrakes)
      .post
      .verifiedRun(ConnectionTimeout)

  private val RotParkTimeout = FiniteDuration(60, SECONDS)

  override def rotPark: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(RotParkTimeout)
      .rotParkCommand
      .mark
      .post
      .verifiedRun(ConnectionTimeout)

  override def rotFollow(enable: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .rotFollowCommand
      .setFollow(enable)
      .post
      .verifiedRun(ConnectionTimeout)

  override def rotMove(angle: RotatorAngle): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .rotMoveCommand
      .setAngle(angle)
      .post
      .verifiedRun(ConnectionTimeout)

  val DefaultBrightness: Double = 10.0

  protected def setTarget(
    l:      Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]],
    target: Target
  ): TcsCommands[F] => TcsCommands[F] = target match {
    case t: AzElTarget      =>
      { (x: TcsCommands[F]) => l.get(x).objectName(t.objectName) }
        .compose[TcsCommands[F]](l.get(_).coordSystem("AzEl"))
        .compose[TcsCommands[F]](
          l.get(_).coord1(Angle.fromStringSignedDMS.reverseGet(t.coordinates.azimuth.toAngle))
        )
        .compose[TcsCommands[F]](
          l.get(_).coord2(Angle.fromStringSignedDMS.reverseGet(t.coordinates.elevation.toAngle))
        )
        .compose[TcsCommands[F]](l.get(_).brightness(DefaultBrightness))
        .compose[TcsCommands[F]](l.get(_).epoch(2000.0))
        .compose[TcsCommands[F]](l.get(_).equinox(""))
        .compose[TcsCommands[F]](l.get(_).parallax(0.0))
        .compose[TcsCommands[F]](l.get(_).radialVelocity(0.0))
        .compose[TcsCommands[F]](l.get(_).properMotion1(0.0))
        .compose[TcsCommands[F]](l.get(_).properMotion2(0.0))
        .compose[TcsCommands[F]](l.get(_).ephemerisFile(""))
    case t: SiderealTarget  =>
      val properMotionRaScale =
        if (Math.cos(t.coordinates.dec.toRadians) =!= 0.0)
          1.0 / 15.0 / Math.cos(t.coordinates.dec.toRadians)
        else 0.0
      { (x: TcsCommands[F]) => l.get(x).objectName(t.objectName) }
        .compose[TcsCommands[F]](l.get(_).coordSystem(SystemDefault))
        .compose[TcsCommands[F]](
          l.get(_).coord1(HourAngle.fromStringHMS.reverseGet(t.coordinates.ra.toHourAngle))
        )
        .compose[TcsCommands[F]](
          l.get(_).coord2(Angle.fromStringSignedDMS.reverseGet(t.coordinates.dec.toAngle))
        )
        .compose[TcsCommands[F]](l.get(_).brightness(DefaultBrightness))
        .compose[TcsCommands[F]](l.get(_).epoch(t.epoch.epochYear))
        .compose[TcsCommands[F]](l.get(_).equinox(EquinoxDefault))
        .compose[TcsCommands[F]](
          l.get(_)
            .parallax(t.parallax.getOrElse(Parallax.Zero).mas.toUnit[ArcSecond].value.toDouble)
        )
        .compose[TcsCommands[F]](
          l.get(_)
            .radialVelocity(
              t.radialVelocity.getOrElse(RadialVelocity.Zero).toDoubleKilometersPerSecond
            )
        )
        .compose[TcsCommands[F]](
          l.get(_)
            .properMotion1(
              t.properMotion
                .getOrElse(ProperMotion.Zero)
                .ra
                .masy
                .toUnit[ArcSecond / Year]
                .value
                .toDouble * properMotionRaScale
            )
        )
        .compose[TcsCommands[F]](
          l.get(_)
            .properMotion2(
              t.properMotion
                .getOrElse(ProperMotion.Zero)
                .dec
                .masy
                .toUnit[ArcSecond / Year]
                .value
                .toDouble
            )
        )
        .compose[TcsCommands[F]](l.get(_).ephemerisFile(""))
    case t: EphemerisTarget =>
      { (x: TcsCommands[F]) => l.get(x).objectName(t.objectName) }
        .compose[TcsCommands[F]](l.get(_).coordSystem(""))
        .compose[TcsCommands[F]](l.get(_).coord1("00:00:00.000000"))
        .compose[TcsCommands[F]](l.get(_).coord2("00:00:00.000000"))
        .compose[TcsCommands[F]](l.get(_).brightness(DefaultBrightness))
        .compose[TcsCommands[F]](l.get(_).epoch(2000.0))
        .compose[TcsCommands[F]](l.get(_).equinox(""))
        .compose[TcsCommands[F]](l.get(_).parallax(0.0))
        .compose[TcsCommands[F]](l.get(_).radialVelocity(0.0))
        .compose[TcsCommands[F]](l.get(_).properMotion1(0.0))
        .compose[TcsCommands[F]](l.get(_).properMotion2(0.0))
        .compose[TcsCommands[F]](
          l.get(_).ephemerisFile(EphemerisFile.filenameFromKey(t.ephemerisKey))
        )
  }

  protected def setSourceAWalength(w: Wavelength): TcsCommands[F] => TcsCommands[F] =
    _.sourceAWavel.wavelength(w)

  protected def setSlewOptions(so: SlewOptions): TcsCommands[F] => TcsCommands[F] =
    (x: TcsCommands[F]) =>
      x.slewOptionsCommand
        .zeroChopThrow(ZeroChopThrow.value(so.zeroChopThrow))
        .slewOptionsCommand
        .zeroSourceOffset(ZeroSourceOffset.value(so.zeroSourceOffset))
        .slewOptionsCommand
        .zeroSourceDiffTrack(ZeroSourceDiffTrack.value(so.zeroSourceDiffTrack))
        .slewOptionsCommand
        .zeroMountOffset(ZeroMountOffset.value(so.zeroMountOffset))
        .slewOptionsCommand
        .zeroMountDiffTrack(ZeroMountDiffTrack.value(so.zeroMountDiffTrack))
        .slewOptionsCommand
        .shortcircuitTargetFilter(ShortcircuitTargetFilter.value(so.shortcircuitTargetFilter))
        .slewOptionsCommand
        .shortcircuitMountFilter(ShortcircuitMountFilter.value(so.shortcircuitMountFilter))
        .slewOptionsCommand
        .resetPointing(ResetPointing.value(so.resetPointing))
        .slewOptionsCommand
        .stopGuide(StopGuide.value(so.stopGuide))
        .slewOptionsCommand
        .zeroGuideOffset(ZeroGuideOffset.value(so.zeroGuideOffset))
        .slewOptionsCommand
        .zeroInstrumentOffset(ZeroInstrumentOffset.value(so.zeroInstrumentOffset))
        .slewOptionsCommand
        .autoparkPwfs1(AutoparkPwfs1.value(so.autoparkPwfs1))
        .slewOptionsCommand
        .autoparkPwfs2(AutoparkPwfs2.value(so.autoparkPwfs2))
        .slewOptionsCommand
        .autoparkOiwfs(AutoparkOiwfs.value(so.autoparkOiwfs))
        .slewOptionsCommand
        .autoparkGems(AutoparkGems.value(so.autoparkGems))
        .slewOptionsCommand
        .autoparkAowfs(AutoparkAowfs.value(so.autoparkAowfs))

  protected def setRotatorIaa(angle: Angle): TcsCommands[F] => TcsCommands[F] =
    (x: TcsCommands[F]) => x.rotatorCommand.iaa(angle)

  protected def setFocusOffset(offset: Distance): TcsCommands[F] => TcsCommands[F] =
    (x: TcsCommands[F]) => x.focusOffsetCommand.focusOffset(offset)

  protected def setFocusOffsetB(offset: Distance): TcsCommands[F] => TcsCommands[F] =
    (x: TcsCommands[F]) => x.focusOffsetCommand.focusOffsetB(offset)

  protected def setOrigin(origin: Origin): TcsCommands[F] => TcsCommands[F] =
    (x: TcsCommands[F]) => x.originCommand.originX(origin.x).originCommand.originY(origin.y)

  protected def resetAllTracking: VerifiedEpics[F, F, ApplyCommandResult] =
    setProbeTracking(
      Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
        _.pwfs1ProbeTrackingCommand
      ),
      TrackingConfig.noTracking
    ).compose(
      setProbeTracking(
        Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
          _.pwfs2ProbeTrackingCommand
        ),
        TrackingConfig.noTracking
      )
    ).compose(
      setProbeTracking(
        Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
          _.oiwfsProbeTrackingCommand
        ),
        TrackingConfig.noTracking
      )
    )(sys.tcsEpics.startCommand(timeout))
      .post

  protected def stopAllWfs: F[ApplyCommandResult] =
    pwfs1StopObserve *>
      pwfs2StopObserve *>
      oiwfsStopObserve

  protected def applyTcsConfig(
    config:      TcsConfig,
    pwfs1Filter: PwfsFilter,
    pwfs2Filter: PwfsFilter
  ): TcsCommands[F] => TcsCommands[F] =
    applyTcsTargets(config, pwfs1Filter, pwfs2Filter).andThen(altairTcsConfig(config))

  private def applyTcsTargets(
    config:      TcsConfig,
    pwfs1Filter: PwfsFilter,
    pwfs2Filter: PwfsFilter
  ): TcsCommands[F] => TcsCommands[F] =
    setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.sourceACmd),
              config.sourceATarget
    ).compose(config.sourceATarget.wavelength.map(setSourceAWalength).getOrElse(identity))
      .compose(setRotatorTrackingConfig(config.rotatorTrackConfig))
      .compose(setInstrumentSpecifics(config.instrumentSpecifics))
      .compose(
        config.pwfs1
          .map(o =>
            setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.pwfs1TargetCmd),
                      o.target
            )
              .compose[TcsCommands[F]](_.pwfs1Wavel.wavelength(pwfs1Filter.wavel))
              .compose(
                setProbeTracking(Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
                                   _.pwfs1ProbeTrackingCommand
                                 ),
                                 o.tracking
                )
              )
          )
          .getOrElse(
            setProbeTracking(
              Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
                _.pwfs1ProbeTrackingCommand
              ),
              TrackingConfig.noTracking
            )
          )
      )
      .compose(
        pwfs2OrAowfs(config)
          .map(o =>
            setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.pwfs2TargetCmd),
                      o.target
            )
              .compose[TcsCommands[F]](
                _.pwfs2Wavel.wavelength(
                  config.altair.fold(pwfs2Filter.wavel)(_ => AowfsWavelength)
                )
              )
              .compose(
                setProbeTracking(Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
                                   _.pwfs2ProbeTrackingCommand
                                 ),
                                 o.tracking
                )
              )
          )
          .getOrElse(
            setProbeTracking(
              Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
                _.pwfs2ProbeTrackingCommand
              ),
              TrackingConfig.noTracking
            )
          )
      )
      .compose(
        config.oiwfs
          .map(o =>
            setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.oiwfsTargetCmd),
                      o.target
            )
              .compose[TcsCommands[F]](x =>
                x.oiwfsWavel.wavelength(getOiwfsWavelegth(config.instrumentVariant.instrument))
              )
              .compose(
                setProbeTracking(Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
                                   _.oiwfsProbeTrackingCommand
                                 ),
                                 o.tracking
                )
              )
          )
          .getOrElse(
            setProbeTracking(
              Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
                _.oiwfsProbeTrackingCommand
              ),
              TrackingConfig.noTracking
            )
          )
      )
      .compose(
        config.bafflesState
          .map(b => setBaffles(b.central, b.deployable))
          .getOrElse(identity)
      )

  /**
   * When Altair is used, the TCS takes the AO guide star from the PWFS2 parameters, for the target
   * and for the nod/chop tracking, so the PWFS2 probe config is not used. The AO star is required
   * in NGS mode and optional in LGS (STRAP/SFO). If it is not given, tracking is turned off, as
   * Seqexec does when Altair has no target.
   */
  private def pwfs2OrAowfs(config: TcsConfig): Option[GuiderConfig] =
    config.altair.fold(config.pwfs2)(_ => config.aowfs)

  /**
   * The settings that go in the TCS command with the targets because of Altair. The AO flag is not
   * one of them, it is set before (see `setAoFlag`). There is no Altair at GS, so by default there
   * are none.
   */
  protected def altairTcsConfig(@unused config: TcsConfig): TcsCommands[F] => TcsCommands[F] =
    identity

  /** Whether the configuration is for observing with Altair. There is no Altair at GS. */
  protected def usesAo(@unused config: TcsConfig): Boolean = false

  /**
   * Configure Altair itself, after the TCS has the new configuration. There is no Altair at GS, so
   * by default nothing is done.
   */
  protected def configureAltair(@unused config: TcsConfig): F[Unit] = ().pure[F]

  /**
   * Put the target filter back as Altair needs it, after the sky exposure disabled it. There is no
   * Altair at GS, where the filter stays disabled, so by default nothing is done.
   */
  protected def restoreTargetFilter: F[Unit] = ().pure[F]

  /**
   * Wait for the Altair control matrix prepared by `configureAltair`, and fail if Altair could not.
   * It is called at the very end of the slew and the configuration, so Altair computes the matrix
   * meanwhile. There is no Altair at GS, so by default nothing is done.
   */
  protected def awaitAltairMatrix: F[Unit] = ().pure[F]

  /**
   * The state of Altair for the telescope state. There is no Altair at GS, so by default it is
   * parked and not following. It is read apart from the rest of the telescope state, so an Altair
   * that cannot be read does not prevent configuring the TCS or guiding when it is not used.
   */
  protected def altairState: F[MechSystemState] = MechSystemState.default.pure[F]

  /**
   * Where the light comes from by default. It is the sky, unless the configuration puts something
   * in the way, like Altair at GN, which sends the light through the AO system.
   */
  protected def defaultLightSource(@unused config: TcsConfig): LightSource = LightSource.Sky

  protected def getOiwfsWavelegth(instrument: Instrument): Wavelength = (instrument match {
    case Instrument.Flamingos2 => OiwfsWavelength.Flamingos2Oiwfs
    case Instrument.GmosNorth  => OiwfsWavelength.GmosOiwfs
    case Instrument.GmosSouth  => OiwfsWavelength.GmosOiwfs
    case _                     => OiwfsWavelength.K
  }).wavel

  // The difference between this and the full applyTcsConfig is that here we keep the instrument parameters, but set
  // the origin for the AC.
  protected def applyPointToGuideConfig(
    config: TcsConfig
  ): TcsCommands[F] => TcsCommands[F] =
    setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.sourceACmd),
              config.sourceATarget
    ).compose(config.sourceATarget.wavelength.map(setSourceAWalength).getOrElse(identity))
      .compose(setRotatorTrackingConfig(config.rotatorTrackConfig))
      .compose(setOrigin(config.instrumentSpecifics.origin))

  private val TcsConfigTimeout      = FiniteDuration(60, SECONDS)
  // Maximum time to wait for the telescope to get in position after a configuration change,
  // as in Observe
  private val InPositionTimeout     = FiniteDuration(90, SECONDS)
  // Maximum time to wait for the A&G mechanisms to get in position, as in Observe
  private val AgInPositionTimeout   = FiniteDuration(90, SECONDS)
  // The AO light path also waits for the PWFS probes to park, which can take well over 90 s in
  // total: the TCS autoparks PWFS1, Navigate parks PWFS2, and then the AO fold moves in.
  private val AoAgInPositionTimeout = FiniteDuration(180, SECONDS)

  private def agInPositionTimeout(from: LightSource): FiniteDuration =
    if (from === LightSource.AO) AoAgInPositionTimeout else AgInPositionTimeout

  // Added a 1.5 s wait between selecting the OIWFS and setting targets, to copy TCC
  override def tcsConfig(config: TcsConfig)(guide: GuideConfig): F[ApplyCommandResult] = for {
    _   <- resetAllTracking.verifiedRun(ConnectionTimeout)
    _   <- pauseGuide
    p1f <- sys.ags.status.pwfs1Mechs.colFilter
             .verifiedRun(ConnectionTimeout)
             .attempt
             .map(_.toOption.flatten.getOrElse(PwfsFilter.Neutral))
    p2f <- sys.ags.status.pwfs2Mechs.colFilter
             .verifiedRun(ConnectionTimeout)
             .attempt
             .map(_.toOption.flatten.getOrElse(PwfsFilter.Neutral))
    r   <- (
             setAoFlag(config)(sys.tcsEpics.startCommand(timeout)).post *>
               selectOiwfs(config) *>
               VerifiedEpics.liftF(Temporal[F].sleep(OiwfsSelectionDelay)) *>
               applyTcsConfig(config, p1f, p2f)(
                 sys.tcsEpics.startCommand(TcsConfigTimeout)
               ).post
           ).verifiedRun(ConnectionTimeout)
    _   <- configureAltair(config)
    trk <- isTracking(guide)
    _   <- sys.tcsEpics.status
             .waitInPosition(SettleTime, offsetTimeout(MaxClearedOffset))
             .verifiedRun(ConnectionTimeout)
             .whenA(trk)
    _   <- resumeGuide(guide.tcsGuide)
    _   <- awaitAltairMatrix
  } yield r

  override def slew(
    slewOptions: SlewOptions,
    tcsConfig:   TcsConfig
  ): F[ApplyCommandResult] = for {
    _   <- resetAllTracking.verifiedRun(ConnectionTimeout)
    _   <- (stopAllWfs *> disableGuide).whenA(slewOptions.stopGuide.value)
    _   <- disableTargetFilter.whenA(slewOptions.shortcircuitTargetFilter.value)
    p1f <- sys.ags.status.pwfs1Mechs.colFilter
             .verifiedRun(ConnectionTimeout)
             .attempt
             .map(_.toOption.flatten.getOrElse(PwfsFilter.Neutral))
    p2f <- sys.ags.status.pwfs2Mechs.colFilter
             .verifiedRun(ConnectionTimeout)
             .attempt
             .map(_.toOption.flatten.getOrElse(PwfsFilter.Neutral))
    rf  <- mustRestoreM1Figure(tcsConfig, slewOptions)
    r   <- (
             selectOiwfsT(tcsConfig)
               .andThen(setM1Model(tcsConfig, rf))
               .andThen(setAoFlag(tcsConfig))
               .andThen(
                 _.wrapsCommand
                   .azimuth(UnwrapMode.Auto)
                   .wrapsCommand
                   .rotator(UnwrapMode.Auto)
                   .zeroRotatorGuide
                   .mark
               )(sys.tcsEpics.startCommand(timeout))
               .post *>
               VerifiedEpics.liftF(Temporal[F].sleep(OiwfsSelectionDelay)) *>
               applyTcsConfig(tcsConfig, p1f, p2f)
                 .andThen(c => c.targetFilter.shortcircuit(ShortcircuitTargetFilter(true)))
                 .andThen { c =>
                   c.focalPlaneOffsetCommand
                     .offsetX(Distance.Zero)
                     .focalPlaneOffsetCommand
                     .offsetY(Distance.Zero)
                 }
                 .andThen(resetChopParameters)
                 .andThen(setSlewOptions(slewOptions))
                 .andThen(_.programIdCommand.programId(tcsConfig.programLabel))(
                   sys.tcsEpics.startCommand(TcsConfigTimeout)
                 )
                 .post
           ).verifiedRun(ConnectionTimeout)
    _   <- configureAltair(tcsConfig)
    _   <- lightPath(defaultLightSource(tcsConfig), tcsConfig.instrumentVariant)
    _   <- awaitAltairMatrix
  } yield r

  private val defaultChopType: String       = "2posn"
  private val defaultChopSource: ChopSource = ChopSource.Ics0
  private val defaultChopFrequency: Double  = 3.05
  private val defaultChopDutyCycle: Double  = 87.0
  private val defaultChopThrow: Angle       = Angle.Angle0
  private val defaultChopAngle: Angle       = Angle.Angle0

  private def resetChopParameters(cmd: TcsCommands[F]): TcsCommands[F] =
    cmd.chopConfig
      .typ(defaultChopType)
      .chopConfig
      .source(defaultChopSource)
      .chopConfig
      .frequency(defaultChopFrequency)
      .chopConfig
      .dutyCycle(defaultChopDutyCycle)
      .chopRelative
      .thrw(defaultChopThrow)
      .chopRelative
      .angle(defaultChopAngle)
      .chopRelative
      .system(SystemDefault)
      .chopRelative
      .equinox(EquinoxDefault)

  protected def setInstrumentSpecifics(
    config: InstrumentSpecifics
  ): TcsCommands[F] => TcsCommands[F] =
    setRotatorIaa(config.iaa)
      .compose(setFocusOffset(config.focusOffset))
      .compose(setFocusOffsetB(Distance.Zero))
      .compose(setOrigin(config.origin))

  private val RotMoveTimeout = FiniteDuration(60, SECONDS)

  override def instrumentSpecifics(config: InstrumentSpecifics): F[ApplyCommandResult] =
    setInstrumentSpecifics(config)(
      sys.tcsEpics.startCommand(RotMoveTimeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  override def pwfs1Target(target: Target): F[ApplyCommandResult] =
    setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.pwfs1TargetCmd), target)(
      sys.tcsEpics.startCommand(timeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  override def pwfs2Target(target: Target): F[ApplyCommandResult] =
    setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.pwfs2TargetCmd), target)(
      sys.tcsEpics.startCommand(timeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  override def oiwfsTarget(target: Target): F[ApplyCommandResult] =
    setTarget(Getter[TcsCommands[F], TargetCommand[F, TcsCommands[F]]](_.oiwfsTargetCmd), target)(
      sys.tcsEpics.startCommand(timeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  override def rotIaa(angle: Angle): F[ApplyCommandResult] =
    setRotatorIaa(angle)(
      sys.tcsEpics.startCommand(RotMoveTimeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  protected def setProbeTracking(
    l:      Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]],
    config: TrackingConfig
  ): TcsCommands[F] => TcsCommands[F] = { (x: TcsCommands[F]) =>
    l.get(x).nodAchopA(config.nodAchopA)
  }
    .compose[TcsCommands[F]](l.get(_).nodAchopB(config.nodAchopB))
    .compose[TcsCommands[F]](l.get(_).nodBchopA(config.nodBchopA))
    .compose[TcsCommands[F]](l.get(_).nodBchopB(config.nodBchopB))

  override def pwfs1ProbeTracking(config: TrackingConfig): F[ApplyCommandResult] =
    setProbeTracking(
      Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](_.pwfs1ProbeTrackingCommand),
      config
    )(
      sys.tcsEpics.startCommand(timeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  private val Pwfs1ParkTimeout = FiniteDuration(60, SECONDS)

  override def pwfs1Park: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(Pwfs1ParkTimeout)
      .pwfs1ProbeCommands
      .park
      .mark
      .post
      .verifiedRun(ConnectionTimeout)

  override def pwfs1Follow(enable: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .pwfs1ProbeCommands
      .follow
      .setFollow(enable)
      .post
      .verifiedRun(ConnectionTimeout)

  override def pwfs2ProbeTracking(config: TrackingConfig): F[ApplyCommandResult] =
    setProbeTracking(
      Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](_.pwfs2ProbeTrackingCommand),
      config
    )(
      sys.tcsEpics.startCommand(timeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  private val Pwfs2ParkTimeout = FiniteDuration(60, SECONDS)

  override def pwfs2Park: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(Pwfs2ParkTimeout)
      .pwfs2ProbeCommands
      .park
      .mark
      .post
      .verifiedRun(ConnectionTimeout)

  override def pwfs2Follow(enable: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .pwfs2ProbeCommands
      .follow
      .setFollow(enable)
      .post
      .verifiedRun(ConnectionTimeout)

  override def oiwfsProbeTracking(config: TrackingConfig): F[ApplyCommandResult] =
    setProbeTracking(
      Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](_.oiwfsProbeTrackingCommand),
      config
    )(
      sys.tcsEpics.startCommand(timeout)
    ).post
      .verifiedRun(ConnectionTimeout)

  private val OiwfsParkTimeout = FiniteDuration(60, SECONDS)

  override def oiwfsPark: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(OiwfsParkTimeout)
      .oiwfsProbeCommands
      .park
      .mark
      .post
      .verifiedRun(ConnectionTimeout)

  override def oiwfsFollow(enable: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .oiwfsProbeCommands
      .follow
      .setFollow(enable)
      .post
      .verifiedRun(ConnectionTimeout)

  def setRotatorTrackingConfig(cfg: RotatorTrackConfig): TcsCommands[F] => TcsCommands[F] =
    (x: TcsCommands[F]) =>
      cfg.mode match {
        case RotatorTrackingMode.Fixed    =>
          x.rotMoveCommand
            .setAngle(RotatorAngle.fromAngle(cfg.ipa))
            .rotatorCommand
            .ipa(cfg.ipa)
            .rotatorCommand
            .system(FixedSystem)
        case RotatorTrackingMode.Tracking =>
          x.rotatorCommand
            .ipa(cfg.ipa)
            .rotatorCommand
            .system(SystemDefault)
            .rotatorCommand
            .equinox(EquinoxDefault)
      }

  override def rotTrackingConfig(cfg: RotatorTrackConfig): F[ApplyCommandResult] =
    setRotatorTrackingConfig(cfg)(sys.tcsEpics.startCommand(timeout)).post
      .verifiedRun(ConnectionTimeout)

  private def calcM2Guide(
    state: ProbeGuideState[F]
  ): VerifiedEpics[F, F, M2BeamConfig] = {
    def calcBeams(chopA: BinaryOnOff, chopB: BinaryOnOff): M2BeamConfig = (chopA, chopB) match {
      case (BinaryOnOff.Off, BinaryOnOff.Off) => M2BeamConfig.None
      case (BinaryOnOff.Off, BinaryOnOff.On)  => M2BeamConfig.BeamB
      case (BinaryOnOff.On, BinaryOnOff.On)   => M2BeamConfig.BeamAB
      case (BinaryOnOff.On, BinaryOnOff.Off)  => M2BeamConfig.BeamA
    }

    (
      state.nodAchopA,
      state.nodAchopB,
      state.nodBchopA,
      state.nodBchopB,
      sys.tcsEpics.status.nodState
    ).mapN { (aa, ab, ba, bb, nod) =>
      nod match
        case epicsdata.NodState.A => calcBeams(aa, ab)
        case epicsdata.NodState.B => calcBeams(ba, bb)
        case epicsdata.NodState.C => M2BeamConfig.None
    }
  }

  private def enableM2Guide(
    cfg: M2GuideConfig.M2GuideOn
  ): VerifiedEpics[F, F, ApplyCommandResult] = {
    def setM2Guide(
      src:   TipTiltSource,
      beams: M2BeamConfig
    ): VerifiedEpics[F, F, ApplyCommandResult] =
      (beams =!= M2BeamConfig.None).fold(
        sys.tcsEpics
          .startCommand(timeout)
          .m2GuideConfigCommand
          .source(src.tag.toUpperCase)
          .m2GuideConfigCommand
          .sampleFreq(200.0)
          .m2GuideConfigCommand
          .filter("raw")
          .m2GuideConfigCommand
          .freq1(none)
          .m2GuideConfigCommand
          .freq2(none)
          .m2GuideConfigCommand
          .beam(beams.tag.toUpperCase)
          .m2GuideConfigCommand
          .reset(false)
          .post,
        VerifiedEpics.pureF(ApplyCommandResult.Completed)
      )

    // As in TCC, the output of the OIWFS select is AO when Altair is a source, and WFS otherwise. The
    // beams of Altair are the ones of PWFS2, because the AOWFS probe uses its nod and chop flags.
    def selectGuideOutput(ao: M2BeamConfig): VerifiedEpics[F, F, ApplyCommandResult] =
      sys.tcsEpics
        .startCommand(timeout)
        .oiwfsSelectCommand
        .output((ao =!= M2BeamConfig.None).fold("AO", "WFS"))
        .post

    val m2GuideReset: VerifiedEpics[F, F, ApplyCommandResult] = (
      cfg.sources
        .contains(TipTiltSource.OIWFS)
        .fold(calcM2Guide(sys.tcsEpics.status.oiwfsProbeGuideState),
              VerifiedEpics.pureF(M2BeamConfig.None)
        ),
      cfg.sources
        .contains(TipTiltSource.PWFS1)
        .fold(calcM2Guide(sys.tcsEpics.status.pwfs1ProbeGuideState),
              VerifiedEpics.pureF(M2BeamConfig.None)
        ),
      cfg.sources
        .contains(TipTiltSource.PWFS2)
        .fold(calcM2Guide(sys.tcsEpics.status.pwfs2ProbeGuideState),
              VerifiedEpics.pureF(M2BeamConfig.None)
        ),
      cfg.sources
        .contains(TipTiltSource.GAOS)
        .fold(calcM2Guide(sys.tcsEpics.status.pwfs2ProbeGuideState),
              VerifiedEpics.pureF(M2BeamConfig.None)
        ),
      sys.tcsEpics.status.m2oiGuide.map(M2BeamConfig.fromTcsGuideConfig),
      sys.tcsEpics.status.m2p1Guide.map(M2BeamConfig.fromTcsGuideConfig),
      sys.tcsEpics.status.m2p2Guide.map(M2BeamConfig.fromTcsGuideConfig),
      sys.tcsEpics.status.m2aoGuide.map(M2BeamConfig.fromTcsGuideConfig)
    ).tupled
      .mapRun(_.flatMap { (oi, p1, p2, ao, oic, p1c, p2c, aoc) =>
        val mustReset = oi =!= oic || p1 =!= p1c || p2 =!= p2c || ao =!= aoc
        mustReset.fold(
          (sys.tcsEpics.startCommand(timeout).m2GuideCommand.state(false).post *>
            sys.tcsEpics.startCommand(timeout).m2GuideResetCommand.mark.post *>
            selectGuideOutput(ao) *>
            setM2Guide(TipTiltSource.PWFS1, p1) *>
            setM2Guide(TipTiltSource.PWFS2, p2) *>
            setM2Guide(TipTiltSource.GAOS, ao) *>
            setM2Guide(TipTiltSource.OIWFS, oi)).verifiedRun(ConnectionTimeout),
          ApplyCommandResult.Completed.pure[F]
        ) <*
          Logger[F]
            .info(
              "Cannot configure M2 guiding with OIWFS without a nod/chop guide configuration"
            )
            .whenA(cfg.sources.contains(TipTiltSource.OIWFS) && oi === M2BeamConfig.None) <*
          Logger[F]
            .info(
              "Cannot configure M2 guiding with PWFS1 without a nod/chop guide configuration"
            )
            .whenA(cfg.sources.contains(TipTiltSource.PWFS1) && p1 === M2BeamConfig.None) <*
          Logger[F]
            .info(
              "Cannot configure M2 guiding with PWFS2 without a nod/chop guide configuration"
            )
            .whenA(cfg.sources.contains(TipTiltSource.PWFS2) && p2 === M2BeamConfig.None) <*
          Logger[F]
            .info(
              "Cannot configure M2 guiding with Altair without a nod/chop guide configuration"
            )
            .whenA(cfg.sources.contains(TipTiltSource.GAOS) && ao === M2BeamConfig.None)
      })

    sys.tcsEpics
      .startCommand(timeout)
      .m2GuideModeCommand
      .coma(cfg.coma === ComaOption.ComaOn)
      .post *> m2GuideReset *>
      sys.tcsEpics.startCommand(timeout).m2GuideCommand.state(true).post

  }

  /**
   * Enable what Altair needs before the M1 and M2 guide. There is no Altair at GS, so by default
   * nothing is done.
   */
  protected def enableAltairGuide(@unused altair: AltairGuideConfig): F[Unit] = ().pure[F]

  /**
   * Start the Altair corrections of the laser mode (STRAP and SFO) that go after the M1 and M2
   * guide. There is no Altair at GS, so by default nothing is done.
   */
  protected def startAltairLgsCorrections(@unused altair: AltairGuideConfig): F[Unit] = ().pure[F]

  override def enableGuide(
    config: TelescopeGuideConfig,
    altair: Option[AltairGuideConfig]
  ): F[ApplyCommandResult] = {
    val gains =
      if (config.dayTimeMode.exists(_ === true))
        dayTimeGains
      else
        defaultGains

    val m1 = config.m1Guide match {
      case M1GuideConfig.M1GuideOff        =>
        sys.tcsEpics.startCommand(CommandAcknowledgeTimeout).m1GuideCommand.state(false).post
      case M1GuideConfig.M1GuideOn(source) =>
        sys.tcsEpics
          .startCommand(CommandAcknowledgeTimeout)
          .m1GuideCommand
          .state(true)
          .m1GuideConfigCommand
          .source(source.tag.toUpperCase)
          .m1GuideConfigCommand
          .weighting("none")
          .m1GuideConfigCommand
          .frames(1)
          .m1GuideConfigCommand
          .filename("")
          .post
    }

    val m2 = config.m2Guide match {
      case M2GuideConfig.M2GuideOff          =>
        sys.tcsEpics
          .startCommand(CommandAcknowledgeTimeout)
          .m2GuideCommand
          .state(false)
          .m2GuideModeCommand
          .coma(false)
          .post
      case x @ M2GuideConfig.M2GuideOn(_, _) => enableM2Guide(x)
    }

    // Altair can stop the wavefront sensors, which clears their periods, so the ones to restart
    // are read before it
    stateRef.get.flatMap { s =>
      altair.traverse_(enableAltairGuide) *> (gains *>
        m1 *>
        m2 *>
        sys.tcsEpics
          .startCommand(CommandAcknowledgeTimeout)
          .probeGuideModeCommand
          .setMode(config.probeGuide)
          .mountGuideCommand
          .mode(config.mountGuide === MountGuideOption.MountGuideOn)
          .mountGuideCommand
          .source("SCS")
          .post).verifiedRun(ConnectionTimeout) <*
        (
          s.pwfs1.period
            .flatMap(p =>
              guideUsesPwfs1(config.m1Guide, config.m2Guide)
                .option(setupPwfs1Observe(p, true))
            )
            .getOrElse(
              ApplyCommandResult.Completed.pure[F]
            ) *>
            s.pwfs2.period
              .flatMap(p =>
                guideUsesPwfs2(config.m1Guide, config.m2Guide)
                  .option(setupPwfs2Observe(p, true))
              )
              .getOrElse(
                ApplyCommandResult.Completed.pure[F]
              ) *>
            s.oiwfs.period
              .flatMap(p =>
                guideUsesOiwfs(config.m1Guide, config.m2Guide)
                  .option(setupOiwfsObserve(p, true))
              )
              .getOrElse(
                ApplyCommandResult.Completed.pure[F]
              )
        ) <* altair.traverse_(startAltairLgsCorrections)
    }
  }

  override def disableGuide: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(CommandAcknowledgeTimeout)
    .m1GuideCommand
    .state(false)
    .m2GuideModeCommand
    .coma(false)
    .m2GuideCommand
    .state(false)
    .mountGuideCommand
    .mode(false)
    .probeGuideModeCommand
    .setMode(None)
    .post
    .verifiedRun(ConnectionTimeout) <*
    stateRef.get.flatMap { s =>
      s.pwfs1.period
        .map(setupPwfs1Observe(_, false))
        .getOrElse(
          ApplyCommandResult.Completed.pure[F]
        ) *> s.pwfs2.period
        .map(setupPwfs2Observe(_, false))
        .getOrElse(
          ApplyCommandResult.Completed.pure[F]
        ) *> s.oiwfs.period
        .map(setupOiwfsObserve(_, false))
        .getOrElse(
          ApplyCommandResult.Completed.pure[F]
        )
    }

  def pauseGuide: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(CommandAcknowledgeTimeout)
    .m1GuideCommand
    .state(false)
    .m2GuideModeCommand
    .coma(false)
    .m2GuideCommand
    .state(false)
    .mountGuideCommand
    .mode(false)
    .probeGuideModeCommand
    .setMode(None)
    .post
    .verifiedRun(ConnectionTimeout)

  def resumeGuide(config: TelescopeGuideConfig): F[ApplyCommandResult] = {
    val comaVal = config.m2Guide match {
      case M2GuideConfig.M2GuideOff         => false
      case M2GuideConfig.M2GuideOn(coma, _) => coma === ComaOption.ComaOn
    }

    sys.tcsEpics
      .startCommand(CommandAcknowledgeTimeout)
      .m1GuideCommand
      .state(config.m1Guide =!= M1GuideConfig.M1GuideOff)
      .m2GuideCommand
      .state(config.m2Guide =!= M2GuideConfig.M2GuideOff)
      .m2GuideModeCommand
      .coma(comaVal)
      .probeGuideModeCommand
      .setMode(config.probeGuide)
      .mountGuideCommand
      .mode(config.mountGuide === MountGuideOption.MountGuideOn)
      .post
      .verifiedRun(ConnectionTimeout)
  }

  def darkFileName(path: String, prefix: String, exposureTime: TimeSpan): String = {
    val prf = if (prefix.isEmpty || prefix.lastOption.exists(_ === '_')) prefix else s"${prefix}_"
    val pth = if (path.isEmpty || path.lastOption.exists(_ === '/')) path else s"${path}/"

    if (exposureTime > TimeSpan.unsafeFromMicroseconds(1000000))
      s"${pth}${prf}${math.round(1000.0 / exposureTime.toSeconds.toDouble)}mHz.fits"
    else
      s"${pth}${prf}${math.round(1.0 / exposureTime.toSeconds.toDouble)}Hz.fits"
  }

  val dataFolderName: String = "data"

  def setupWfsObserve(
    prefix:       String,
    state:        Lens[State, WfsConfigState],
    active:       VerifiedEpics[F, F, BinaryYesNo],
    darkFileProc: String => VerifiedEpics[F, F, ApplyCommandResult],
    z2m2Proc:     Int => VerifiedEpics[F, F, ApplyCommandResult],
    wfs:          WfsCommands[F]
  )(exposureTime: TimeSpan, isGuiding: Boolean): F[ApplyCommandResult] =
    stateRef.flatModify { st =>
      val actualQl      = state.get(st).qlMode match {
        case QlMode.Off  => false
        case QlMode.On   => true
        case QlMode.Auto => !isGuiding
      }
      val expTimeChange = state.get(st).period.forall(_ =!= exposureTime).option(exposureTime)
      val qlChange      = state.get(st).configuredForQl.forall(_ =!= actualQl).option(actualQl)
      // Signal processing (zernikes to M2) must be reconfigured whenever guiding changes,
      // independently of the QL mode.
      val guidingChange = state.get(st).configuredForGuiding.forall(_ =!= isGuiding)

      val setSigProc  = expTimeChange
        .map(t => darkFileProc(darkFileName(dataFolderName, prefix, t)))
        .getOrElse(VerifiedEpics.pureF[F, F, ApplyCommandResult](ApplyCommandResult.Completed)) *>
        isGuiding.fold(
          z2m2Proc(1),
          z2m2Proc(0)
        )
      val setInterval =
        (c: WfsCommands[F]) => expTimeChange.fold(c)(t => c.observe.interval(t.toSeconds.toDouble))
      val setQl       = (c: WfsCommands[F]) =>
        qlChange.fold(c)(i =>
          c.observe.output(i.fold("QL", "")).observe.options(i.fold("DHS", "NONE"))
        )

      val setupAndStart: VerifiedEpics[F, F, ApplyCommandResult] = setSigProc *>
        (setInterval >>> setQl)(wfs).observe
          .numberOfExposures(-1)
          .observe
          .path("")
          .observe
          .fileName("")
          .observe
          .label("")
          .post(ObserveCommand.CommandType.PermanentOn)
      (
        (state.andThen(Focus[WfsConfigState](_.period)).replace(exposureTime.some) >>>
          state
            .andThen(Focus[WfsConfigState](_.configuredForQl))
            .replace(actualQl.some) >>>
          state
            .andThen(Focus[WfsConfigState](_.configuredForGuiding))
            .replace(isGuiding.some))(st),
        (for {
          wfsActive <- active.map(_ === BinaryYesNo.Yes)
          ret       <- VerifiedEpics.ifF[F, F, ApplyCommandResult](
                         wfsActive.map(_ && qlChange.isEmpty && expTimeChange.isEmpty && !guidingChange)
                       ) {
                         VerifiedEpics.pureF[F, F, ApplyCommandResult](ApplyCommandResult.Completed)
                       } {
                         VerifiedEpics.ifF(wfsActive) {
                           wfs.stop.mark
                             .post(ObserveCommand.CommandType.PermanentOff)
                         } {
                           VerifiedEpics.pureF[F, F, ApplyCommandResult](ApplyCommandResult.Completed)
                         } *>
                           setupAndStart
                       }
        } yield ret).verifiedRun(ConnectionTimeout)
      )
    }

  private val WfsObserveTimeout = FiniteDuration(20, SECONDS)

  private def setupPwfs1Observe
    : (exposureTime: TimeSpan, isGuiding: Boolean) => F[ApplyCommandResult] =
    setupWfsObserve(
      "p1",
      Focus[State](_.pwfs1),
      sys.tcsEpics.status.pwfs1On,
      (f: String) =>
        sys.tcsEpics.startCommand(timeout).pwfs1Commands.signalProc.darkFilename(f).post,
      (z: Int) => sys.tcsEpics.startCommand(timeout).pwfs1Commands.closedLoop.zernikes2m2(z).post,
      sys.tcsEpics.startPwfs1Command(WfsObserveTimeout)
    )

  override def pwfs1Observe(exposureTime: TimeSpan): F[ApplyCommandResult] =
    readGuideState.flatMap { g =>
      setupPwfs1Observe(exposureTime, guideUsesPwfs1(g.m1Guide, g.m2Guide))
    }

  private def setupPwfs2Observe
    : (exposureTime: TimeSpan, isGuiding: Boolean) => F[ApplyCommandResult] =
    setupWfsObserve(
      "p2",
      Focus[State](_.pwfs2),
      sys.tcsEpics.status.pwfs2On,
      (f: String) =>
        sys.tcsEpics.startCommand(timeout).pwfs2Commands.signalProc.darkFilename(f).post,
      (z: Int) => sys.tcsEpics.startCommand(timeout).pwfs2Commands.closedLoop.zernikes2m2(z).post,
      sys.tcsEpics.startPwfs2Command(WfsObserveTimeout)
    )

  override def pwfs2Observe(exposureTime: TimeSpan): F[ApplyCommandResult] =
    readGuideState.flatMap { g =>
      setupPwfs2Observe(exposureTime, guideUsesPwfs2(g.m1Guide, g.m2Guide))
    }

  private def setupOiwfsObserve
    : (exposureTime: TimeSpan, isGuiding: Boolean) => F[ApplyCommandResult] =
    setupWfsObserve(
      "",
      Focus[State](_.oiwfs),
      sys.tcsEpics.status.oiwfsOn,
      (f: String) => sys.oiwfs.startSignalProcCommand(timeout).filename(f).post,
      (z: Int) => sys.oiwfs.startClosedLoopCommand(timeout).zernikes2m2(z).post,
      sys.tcsEpics.startOiwfsCommand(WfsObserveTimeout)
    )

  override def oiwfsObserve(exposureTime: TimeSpan): F[ApplyCommandResult] =
    readGuideState.flatMap { g =>
      setupOiwfsObserve(exposureTime, guideUsesOiwfs(g.m1Guide, g.m2Guide))
    }

  private val WfsStopObserveTimeout = FiniteDuration(15, SECONDS)
  private val WfsCBSaveTimeout      = FiniteDuration(15, SECONDS)

  override def pwfs1StopObserve: F[ApplyCommandResult] = sys.pwfs1.circularBufferStatus
    .verifiedRun(ConnectionTimeout)
    .flatMap(s =>
      sys.tcsEpics
        .startPwfs1Command(
          WfsStopObserveTimeout + (s.aoEnabled || s.fgEnabled || s.imageEnabled)
            .fold(WfsCBSaveTimeout, Duration.Zero)
        )
        .stop
        .mark
        .post(ObserveCommand.CommandType.PermanentOff)
        .verifiedRun(ConnectionTimeout)
    ) <*
    stateRef.update(
      _.focus(_.pwfs1.period)
        .replace(None)
        .focus(_.pwfs1.configuredForQl)
        .replace(None)
        .focus(_.pwfs1.configuredForGuiding)
        .replace(None)
    )

  override def pwfs2StopObserve: F[ApplyCommandResult] = sys.pwfs2.circularBufferStatus
    .verifiedRun(ConnectionTimeout)
    .flatMap(s =>
      sys.tcsEpics
        .startPwfs2Command(
          WfsStopObserveTimeout + (s.aoEnabled || s.fgEnabled || s.imageEnabled)
            .fold(WfsCBSaveTimeout, Duration.Zero)
        )
        .stop
        .mark
        .post(ObserveCommand.CommandType.PermanentOff)
        .verifiedRun(ConnectionTimeout)
    ) <*
    stateRef.update(
      _.focus(_.pwfs2.period)
        .replace(None)
        .focus(_.pwfs2.configuredForQl)
        .replace(None)
        .focus(_.pwfs2.configuredForGuiding)
        .replace(None)
    )

  override def oiwfsStopObserve: F[ApplyCommandResult] = getOiwfsConfig.flatMap(s =>
    sys.tcsEpics
      .startOiwfsCommand(WfsStopObserveTimeout + s.saving.fold(WfsCBSaveTimeout, Duration.Zero))
      .stop
      .mark
      .post(ObserveCommand.CommandType.PermanentOff)
      .verifiedRun(ConnectionTimeout)
  ) <*
    stateRef.update(
      _.focus(_.oiwfs.period)
        .replace(None)
        .focus(_.oiwfs.configuredForQl)
        .replace(None)
        .focus(_.oiwfs.configuredForGuiding)
        .replace(None)
    )

  def getProbeGuideState(chopnod: ProbeGuideState[F]): VerifiedEpics[F, F, TrackingConfig] =
    (chopnod.nodAchopA, chopnod.nodAchopB, chopnod.nodBchopA, chopnod.nodBchopB).mapN {
      (aa, ab, ba, bb) =>
        TrackingConfig(aa === BinaryOnOff.On,
                       ab === BinaryOnOff.On,
                       ba === BinaryOnOff.On,
                       bb === BinaryOnOff.On
        )
    }

  def getProbesGuideState: VerifiedEpics[F, F, WfsGuideStates] = (
    getProbeGuideState(sys.tcsEpics.status.pwfs1ProbeGuideState),
    getProbeGuideState(sys.tcsEpics.status.pwfs2ProbeGuideState),
    getProbeGuideState(sys.tcsEpics.status.oiwfsProbeGuideState)
  ).mapN(WfsGuideStates(_, _, _))

  def pauseWfsTracking(current: WfsGuideStates): VerifiedEpics[F, F, ApplyCommandResult] = {
    val params = List(
      current.pwfs1.active.option(
        setProbeTracking(
          Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
            _.pwfs1ProbeTrackingCommand
          ),
          TrackingConfig.noTracking
        )
      ),
      current.pwfs2.active.option(
        setProbeTracking(
          Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
            _.pwfs2ProbeTrackingCommand
          ),
          TrackingConfig.noTracking
        )
      ),
      current.oiwfs.active.option(
        setProbeTracking(
          Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
            _.oiwfsProbeTrackingCommand
          ),
          TrackingConfig.noTracking
        )
      )
    ).flattenOption

    if (params.isEmpty) VerifiedEpics.pureF(ApplyCommandResult.Completed)
    else
      params.reduce((a, b) => a.compose(b))(sys.tcsEpics.startCommand(timeout)).post
  }

  def resumeWfsTracking(
    current:   WfsGuideStates,
    toRestore: WfsGuideStates
  ): VerifiedEpics[F, F, ApplyCommandResult] = {
    val params = List(
      (!current.pwfs1.active && toRestore.pwfs1.active).option(
        setProbeTracking(
          Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
            _.pwfs1ProbeTrackingCommand
          ),
          toRestore.pwfs1
        )
      ),
      (!current.pwfs2.active && toRestore.pwfs2.active).option(
        setProbeTracking(
          Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
            _.pwfs2ProbeTrackingCommand
          ),
          toRestore.pwfs2
        )
      ),
      (!current.oiwfs.active && toRestore.oiwfs.active).option(
        setProbeTracking(
          Getter[TcsCommands[F], ProbeTrackingCommand[F, TcsCommands[F]]](
            _.oiwfsProbeTrackingCommand
          ),
          toRestore.oiwfs
        )
      )
    ).flattenOption

    if (params.isEmpty) VerifiedEpics.pureF(ApplyCommandResult.Completed)
    else
      params.reduce((a, b) => a.compose(b))(sys.tcsEpics.startCommand(timeout)).post
  }

  def skyOffset(size: Angle): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .targetAdjustCommand
      .frame(ReferenceFrame.Tracking)
      .targetAdjustCommand
      .angle(Angle.Angle0)
      .targetAdjustCommand
      .size(Angle.signedDecimalArcseconds.get(size).doubleValue)
      .targetAdjustCommand
      .vtMask(List(VirtualTelescope.SourceA))
      .post
      .verifiedRun(ConnectionTimeout)

  // Number of frames taken for a Sky image.
  val SkyFrames: Int   = 200
  // Offset to take the Sky
  val SkyOffset: Angle = Angle.fromDoubleArcseconds(60.0)

  def takeWfsSky(
    prefix:          String,
    active:          VerifiedEpics[F, F, BinaryYesNo],
    cmds:            FiniteDuration => WfsCommands[F],
    darkFilenameCmd: String => VerifiedEpics[F, F, ApplyCommandResult],
    observeCmd:      TimeSpan => F[ApplyCommandResult],
    state:           Lens[State, WfsConfigState]
  )(exposureTime: TimeSpan): F[ApplyCommandResult] = {
    val expTimeout: FiniteDuration = FiniteDuration(exposureTime.toMicroseconds,
                                                    TimeUnit.MICROSECONDS
    ) * (SkyFrames * 1.1).longValue + WfsObserveTimeout
    val postStopDelay              = FiniteDuration(10, TimeUnit.MILLISECONDS)
    val postDarkConfigDelay        = FiniteDuration(4, TimeUnit.SECONDS)
    val postObserveDelay           = FiniteDuration(50, TimeUnit.MILLISECONDS)

    for {
      wfsActive <-
        active.map(_ === BinaryYesNo.Yes).verifiedRun(ConnectionTimeout)
      _         <- (cmds(WfsStopObserveTimeout).stop.mark
                     .post(ObserveCommand.CommandType.PermanentOff)
                     .verifiedRun(ConnectionTimeout) *> Temporal[F].sleep(postStopDelay)).whenA(wfsActive)
      _         <- darkFilenameCmd(darkFileName("", prefix, exposureTime))
                     .verifiedRun(ConnectionTimeout) *> Temporal[F].sleep(postDarkConfigDelay)
      ret       <- cmds(expTimeout).observe
                     .numberOfExposures(SkyFrames)
                     .observe
                     .interval(exposureTime.toSeconds.toDouble)
                     .post(ObserveCommand.CommandType.TemporarlyOn)
                     .verifiedRun(ConnectionTimeout) <* Temporal[F].sleep(postObserveDelay)
      _         <-
        stateRef.update(
          state.modify(_.copy(period = none, configuredForQl = none, configuredForGuiding = none))
        )
      _         <- observeCmd(exposureTime).whenA(wfsActive)
    } yield ret
  }

  def takePwfs1Sky(guide: GuideConfig): TimeSpan => F[ApplyCommandResult] = takeWfsSky(
    "p1",
    sys.tcsEpics.status.pwfs1On,
    sys.tcsEpics.startPwfs1Command,
    (fn: String) => sys.tcsEpics.startCommand(timeout).pwfs1Commands.dark.filename(fn).post,
    t => setupPwfs1Observe(t, guideUsesPwfs1(guide.tcsGuide.m1Guide, guide.tcsGuide.m2Guide)),
    Focus[State](_.pwfs1)
  )

  def takePwfs2Sky(guide: GuideConfig): TimeSpan => F[ApplyCommandResult] = takeWfsSky(
    "p2",
    sys.tcsEpics.status.pwfs2On,
    sys.tcsEpics.startPwfs2Command,
    (fn: String) => sys.tcsEpics.startCommand(timeout).pwfs2Commands.dark.filename(fn).post,
    t => setupPwfs2Observe(t, guideUsesPwfs2(guide.tcsGuide.m1Guide, guide.tcsGuide.m2Guide)),
    Focus[State](_.pwfs2)
  )

  def takeOiwfsSky(guide: GuideConfig): TimeSpan => F[ApplyCommandResult] = takeWfsSky(
    "",
    sys.tcsEpics.status.oiwfsOn,
    sys.tcsEpics.startOiwfsCommand,
    (fn: String) => sys.oiwfs.startDarkCommand(timeout).filename(fn).post,
    t => setupOiwfsObserve(t, guideUsesOiwfs(guide.tcsGuide.m1Guide, guide.tcsGuide.m2Guide)),
    Focus[State](_.oiwfs)
  )

  def disableTargetFilter: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .targetFilter
      .shortcircuit(ShortcircuitTargetFilter(true))
      .post
      .verifiedRun(ConnectionTimeout)

  private def wfsSky(
    takeSky: GuideConfig => TimeSpan => F[ApplyCommandResult]
  )(exposureTime: TimeSpan)(guide: GuideConfig): F[ApplyCommandResult] = for {
    pg <- getProbesGuideState.verifiedRun(ConnectionTimeout)
    _  <- disableTargetFilter
    _  <- pauseGuide
    _  <- pauseWfsTracking(pg).verifiedRun(ConnectionTimeout)
    _  <- skyOffset(SkyOffset)
    r  <- takeSky(guide)(exposureTime)
    _  <- skyOffset(-SkyOffset)
    _  <- restoreTargetFilter
    _  <- resumeWfsTracking(WfsGuideStates.noTracking, pg).verifiedRun(ConnectionTimeout)
    _  <- resumeGuide(guide.tcsGuide)
  } yield r

  override def pwfs1Sky(exposureTime: TimeSpan)(guide: GuideConfig): F[ApplyCommandResult] =
    wfsSky(takePwfs1Sky)(exposureTime)(guide)

  override def pwfs2Sky(exposureTime: TimeSpan)(guide: GuideConfig): F[ApplyCommandResult] =
    wfsSky(takePwfs2Sky)(exposureTime)(guide)

  override def oiwfsSky(exposureTime: TimeSpan)(guide: GuideConfig): F[ApplyCommandResult] =
    wfsSky(takeOiwfsSky)(exposureTime)(guide)

  // Time to wait after selecting the OIWFS in the AG Sequencer, to let the values propagate to TCS.
  private val OiwfsSelectionDelay: Duration = 1500.milliseconds

  /**
   * The wavelength for the AO guide star is not a filter of PWFS2, it is a fixed one. It is the one
   * of the GAOS entry in TCC's default_components.xml.MK (0.70 microns).
   */
  private val AowfsWavelength: Wavelength =
    Wavelength.decimalMicrometers.getOption(BigDecimal("0.70")).get

  /**
   * Whether the M1 figure saved for non AO observations must be restored: only if the slew option
   * asks for it, the configuration does not use AO, and the TCS has a valid saved model that is not
   * already the non AO one, as in TCC.
   */
  private def mustRestoreM1Figure(tcsConfig: TcsConfig, slewOptions: SlewOptions): F[Boolean] =
    if (RestoreM1Figure.value(slewOptions.restoreM1Figure) && !usesAo(tcsConfig))
      for {
        model <- sys.tcsEpics.status.m1SavedModel.verifiedRun(ConnectionTimeout)
        valid <- sys.tcsEpics.status.m1SavedModelValid.verifiedRun(ConnectionTimeout)
      } yield model =!= M1Model.NonAo.some && valid
    else false.pure[F]

  /**
   * Set the AO flag. It must go in a TCS command that is applied before the one with the targets,
   * as TCC does. The TCS checks the guide star against the AO flag it already has, not the one that
   * comes with it in the same command, so with the flag left on by a previous configuration it
   * rejects a PWFS2 target as an AOWFS target out of bounds (REL-4159).
   */
  private def setAoFlag(tcsConfig: TcsConfig)(c: TcsCommands[F]): TcsCommands[F] =
    c.aoConfigCommand.useAo(usesAo(tcsConfig))

  /**
   * Set the file where the TCS saves the M1 figure, AO or non AO, optionally after restoring the
   * non AO figure. Only a slew does it: a new observation is always applied with a slew, and the
   * other commands only change some parameters afterwards, with the same AO mode.
   *
   * The order of the restore and the save in the command does not matter, as TCC does not care
   * either. The TCS writes the corrections to the file it has to save to only when it receives new
   * ones, and that needs active guide loops. The slew pauses the guide loops first, so nothing is
   * saved between the restore and the change of the file.
   *
   * The restore is decided from the name of the model the TCS has saved, which every slew
   * overwrites, as in TCC. A slew without the restore changes it without restoring anything, and a
   * later one with the restore will not do it because the name is already non AO. That is accepted:
   * leaving the restore off is a decision of the operator, starting with the residual corrections
   * of the other mode is not a big problem at GN, and M1 is commonly flattened before an
   * observation anyway.
   */
  private def setM1Model(tcsConfig: TcsConfig, restoreM1Figure: Boolean)(
    c: TcsCommands[F]
  ): TcsCommands[F] = {
    val restored = if (restoreM1Figure) c.m1Commands.loadModel(M1Model.NonAo) else c
    restored.m1Commands.saveModel(if (usesAo(tcsConfig)) M1Model.Ao else M1Model.NonAo)
  }

  private def selectOiwfsT(tcsConfig: TcsConfig)(c: TcsCommands[F]): TcsCommands[F] =
    c.oiwfsSelectCommand
      .oiwfsName(
        TcsBaseControllerEpics.encodeOiwfsSelect(tcsConfig.oiwfs,
                                                 tcsConfig.instrumentVariant.instrument
        )
      )
      .oiwfsSelectCommand
      .output("WFS")

  private def selectOiwfs(tcsConfig: TcsConfig): VerifiedEpics[F, F, ApplyCommandResult] =
    selectOiwfsT(tcsConfig)(sys.tcsEpics.startCommand(timeout)).post

  private def calcM1Guide(m1: BinaryOnOff, m1src: String): M1GuideConfig =
    if (m1 === BinaryOnOff.Off) M1GuideConfig.M1GuideOff
    else
      Enumerated[M1Source]
        .fromTag(m1src.toLowerCase.capitalize)
        .map(M1GuideConfig.M1GuideOn.apply)
        .getOrElse(M1GuideConfig.M1GuideOff)

  private def calcM2Source(v: String, tt: TipTiltSource): Set[TipTiltSource] =
    if (v.contains("AUTO")) Set(tt)
    else Set.empty

  private def calcM2Guide(
    m2:   BinaryOnOff,
    m2p1: String,
    m2p2: String,
    m2oi: String,
    m2ao: String,
    coma: BinaryOnOff
  ): M2GuideConfig = {
    val src = Set.empty ++
      calcM2Source(m2p1, TipTiltSource.PWFS1) ++
      calcM2Source(m2p2, TipTiltSource.PWFS2) ++
      calcM2Source(m2oi, TipTiltSource.OIWFS) ++
      calcM2Source(m2ao, TipTiltSource.GAOS)

    if (m2 === BinaryOnOff.On && src.nonEmpty)
      M2GuideConfig.M2GuideOn(ComaOption(coma === BinaryOnOff.On), src)
    else M2GuideConfig.M2GuideOff
  }

  def decodeGuideProbe(str: String, oiSel: Option[Instrument]): Option[GuideProbe] = str match {
    case "PWFS1" => GuideProbe.PWFS1.some
    case "PWFS2" => GuideProbe.PWFS2.some
    case "OIWFS" =>
      oiSel.flatMap {
        case Instrument.GmosSouth | Instrument.GmosNorth => GuideProbe.GmosOIWFS.some
        case Instrument.Flamingos2                       => GuideProbe.Flamingos2OIWFS.some
        case _                                           => None
      }
    case _       => none
  }

  private def calcProbeGuide(
    enabled: BinaryOnOff,
    from:    Option[GuideProbe],
    to:      Option[GuideProbe]
  ): Option[ProbeGuide] = for {
    src <- from
    snk <- to
    r   <- (enabled === BinaryOnOff.On).option(ProbeGuide(src, snk))
  } yield r

  override def getGuideState: F[GuideState] = readGuideState

  /**
   * The state of the guide of the telescope, which is what the controller itself uses. The Altair
   * state is not read, as that is only for the clients.
   */
  protected def readGuideState: F[GuideState] = {
    val x = (
      sys.tcsEpics.status.m1Guide,
      sys.tcsEpics.status.m2aoGuide,
      sys.tcsEpics.status.m2oiGuide,
      sys.tcsEpics.status.m2p1Guide,
      sys.tcsEpics.status.m2p2Guide,
      sys.tcsEpics.status.absorbTipTilt,
      sys.tcsEpics.status.comaCorrect,
      sys.tcsEpics.status.m1GuideSource,
      sys.tcsEpics.status.m2GuideState,
      sys.tcsEpics.status.pwfs1On,
      sys.tcsEpics.status.pwfs2On,
      sys.tcsEpics.status.oiwfsOn,
      sys.hrwfs.status.observe,
      sys.tcsEpics.status.probeGuideEnabled,
      sys.tcsEpics.status.probeGuideSource,
      sys.tcsEpics.status.probeGuideSink,
      sys.ags.status.oiwfsName
    ).mapN { (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q) =>
      GuideState(
        MountGuideOption(f =!= 0),
        calcM1Guide(a, h),
        calcM2Guide(i, d, e, c, b, g),
        calcProbeGuide(n, decodeGuideProbe(o, q), decodeGuideProbe(p, q)),
        j === BinaryYesNo.Yes,
        k === BinaryYesNo.Yes,
        l === BinaryYesNo.Yes,
        m === CarState.BUSY,
        none
      )
    }

    x.verifiedRun(ConnectionTimeout)
  }

  def oiwfsDaytimeGains: VerifiedEpics[F, F, ApplyCommandResult] = sys.oiwfs
    .startGainCommand(timeout)
    .gains
    .setTipGain(0.0)
    .gains
    .setTiltGain(0.0)
    .gains
    .setFocusGain(0.0)
    .post

  def dayTimeGains: VerifiedEpics[F, F, ApplyCommandResult] =
    sys.pwfs1
      .startGainCommand(timeout)
      .gains
      .setTipGain(0.0)
      .gains
      .setTiltGain(0.0)
      .gains
      .setFocusGain(0.0)
      .post *>
      sys.pwfs2
        .startGainCommand(timeout)
        .gains
        .setTipGain(0.0)
        .gains
        .setTiltGain(0.0)
        .gains
        .setFocusGain(0.0)
        .post *> oiwfsDaytimeGains

  def defaultGains: VerifiedEpics[F, F, ApplyCommandResult] =
    sys.pwfs1
      .startGainCommand(timeout)
      .resetGain
      .post *>
      sys.pwfs2
        .startGainCommand(timeout)
        .resetGain
        .post *>
      sys.oiwfs
        .startGainCommand(timeout)
        .resetGain
        .post

  private def guideUsesPwfs1(m1Guide: M1GuideConfig, m2Guide: M2GuideConfig): Boolean =
    m1Guide.uses(M1Source.PWFS1) || m2Guide.uses(TipTiltSource.PWFS1)

  private def guideUsesPwfs2(m1Guide: M1GuideConfig, m2Guide: M2GuideConfig): Boolean =
    m1Guide.uses(M1Source.PWFS2) || m2Guide.uses(TipTiltSource.PWFS2)

  private def guideUsesOiwfs(m1Guide: M1GuideConfig, m2Guide: M2GuideConfig): Boolean =
    m1Guide.uses(M1Source.OIWFS) || m2Guide.uses(TipTiltSource.OIWFS)

  override def getGuideQuality: F[GuidersQualityValues] = (
    sys.pwfs1.getQualityStatus.flux,
    sys.pwfs1.getQualityStatus.centroidDetected,
    sys.pwfs2.getQualityStatus.flux,
    sys.pwfs2.getQualityStatus.centroidDetected,
    sys.oiwfs.getQualityStatus.flux,
    sys.oiwfs.getQualityStatus.centroidDetected
  ).mapN { (p1_f, p1_c, p2_f, p2_c, oi_f, oi_c) =>
    GuidersQualityValues(
      GuidersQualityValues.GuiderQuality(p1_f, p1_c),
      GuidersQualityValues.GuiderQuality(p2_f, p2_c),
      GuidersQualityValues.GuiderQuality(oi_f, oi_c)
    )
  }.verifiedRun(ConnectionTimeout)

  private val BafflesTimeout = FiniteDuration(40, SECONDS)

  private def setBaffles(
    central:    CentralBafflePosition,
    deployable: DeployableBafflePosition
  ): TcsCommands[F] => TcsCommands[F] = _.bafflesCommand
    .central(central)
    .bafflesCommand
    .deployable(deployable)

  override def baffles(
    central:    CentralBafflePosition,
    deployable: DeployableBafflePosition
  ): F[ApplyCommandResult] = setBaffles(central, deployable)(
    sys.tcsEpics
      .startCommand(BafflesTimeout)
  ).post
    .verifiedRun(ConnectionTimeout)

  private def getEnclosureState: VerifiedEpics[F, F, EnclosureState] = (
    sys.tcsEpics.status.enclosureAppliedState.domeEnabled,
    sys.tcsEpics.status.enclosureAppliedState.domeMode,
    sys.tcsEpics.status.enclosureAppliedState.shuttersEnabled,
    sys.tcsEpics.status.enclosureAppliedState.shuttersMode,
    sys.ecs.status.eastVentGatePos,
    sys.ecs.status.westVentGatePos
  ).mapN { (dmEn, dmMd, shEn, shMd, ev, wv) =>
    EnclosureState(
      dmEn.filter(identity).flatMap(_ => dmMd),
      shEn.filter(identity).flatMap(_ => shMd),
      ev,
      wv
    )
  }

  override def getTelescopeState: F[TelescopeState] = (
    sys.mcs.getFollowingState,
    sys.scs.getFollowingState,
    sys.crcs.getFollowingState,
    sys.ags.status.p1Follow,
    sys.ags.status.p1Parked,
    sys.ags.status.p2Follow,
    sys.ags.status.p2Parked,
    sys.ags.status.oiFollow,
    sys.ags.status.oiParked,
    getEnclosureState
  ).mapN { (mcsf, scsf, crcsf, p1f, p1p, p2f, p2p, oif, oip, enc) => (ao: MechSystemState) =>
    TelescopeState(
      mount = MechSystemState(NotParked, mcsf),
      scs = MechSystemState(NotParked, scsf),
      crcs = MechSystemState(NotParked, crcsf),
      pwfs1 = MechSystemState(p1p, p1f),
      pwfs2 = MechSystemState(p2p, p2f),
      oiwfs = MechSystemState(oip, oif),
      altair = ao,
      enclosure = enc
    )
  }.verifiedRun(ConnectionTimeout)
    .flatMap(f => altairState.map(f))

  override def getTargetAdjustments: F[TargetOffsets] = (
    sys.tcsEpics.status.sourceATargetReadout,
    sys.tcsEpics.status.pwfs1TargetReadout,
    sys.tcsEpics.status.pwfs2TargetReadout,
    sys.tcsEpics.status.oiwfsTargetReadout
  ).mapN { (satr, p1tr, p2tr, oitr) =>
    TargetOffsets(satr.adjOffset, p1tr.adjOffset, p2tr.adjOffset, oitr.adjOffset)
  }.verifiedRun(ConnectionTimeout)

  override def getPointingCorrections: F[PointingCorrections] = (
    sys.tcsEpics.status.pointingCorrectionState.localCA,
    sys.tcsEpics.status.pointingCorrectionState.localCE,
    sys.tcsEpics.status.pointingCorrectionState.guideCA,
    sys.tcsEpics.status.pointingCorrectionState.guideCE
  ).mapN { (lca, lce, gca, gce) =>
    PointingCorrections(HorizontalAdjustment(lca, lce), HorizontalAdjustment(gca, gce))
  }.verifiedRun(ConnectionTimeout)

  override def getOriginOffset: F[FocalPlaneOffset] =
    sys.tcsEpics.status.sourceATargetReadout.verifiedRun(ConnectionTimeout).map(_.originOffset)

  override def scsFollow(enable: Boolean): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .m2FollowCommand
      .setFollow(enable)
      .post
      .verifiedRun(ConnectionTimeout)

  override def swapTarget(swapConfig: SwapConfig): F[ApplyCommandResult] =
    disableGuide *>
      lightPath(LightSource.Sky, swapConfig.toTcsConfig(site).instrumentVariant) *>
      sys.hrwfs.status.filter.verifiedRun(ConnectionTimeout).flatMap { x =>
        (resetAllTracking *>
          applyPointToGuideConfig(
            swapConfig
              .toTcsConfig(site)
              .focus(_.sourceATarget)
              .andThen(Target.wavelength)
              .replace(x.getOrElse(AcFilter.Neutral).toWavelength.some)
          )(
            sys.tcsEpics.startCommand(TcsConfigTimeout)
          ).post).verifiedRun(ConnectionTimeout)
      }

  override def restoreTarget(config: TcsConfig): F[ApplyCommandResult] = {
    val source = defaultLightSource(config)

    for {
      _   <- disableGuide
      p1f <- sys.ags.status.pwfs1Mechs.colFilter
               .verifiedRun(ConnectionTimeout)
               .attempt
               .map(_.toOption.flatten.getOrElse(PwfsFilter.Neutral))
      p2f <- sys.ags.status.pwfs2Mechs.colFilter
               .verifiedRun(ConnectionTimeout)
               .attempt
               .map(_.toOption.flatten.getOrElse(PwfsFilter.Neutral))
      r   <- (setAoFlag(config)(sys.tcsEpics.startCommand(timeout)).post *>
               selectOiwfs(config) *>
               VerifiedEpics.liftF(Temporal[F].sleep(OiwfsSelectionDelay)) *>
               applyTcsConfig(config, p1f, p2f)(sys.tcsEpics.startCommand(TcsConfigTimeout)).post)
               .verifiedRun(ConnectionTimeout)
      _   <- lightPath(source, config.instrumentVariant)
    } yield r
  }

  protected def takeHrOut(cmds: TcsCommands[F]): TcsCommands[F] = cmds.hrwfsCommands.park.mark

  // The mechanism moves needed to get the requested light path, in the order they must be
  // applied. Empty if all the mechanisms are already where they should be.
  private def lightPathMoves(
    from:  LightSource,
    to:    LightSink,
    port:  Int,
    aoPos: AgMechPosition,
    hwPos: AgMechPosition,
    sfPos: ScienceFold
  ): List[TcsCommands[F] => TcsCommands[F]] = {
    val aoFold      = (from, aoPos) match {
      case (LightSource.AO, AgMechPosition.In) => none
      case (LightSource.AO, _)                 =>
        ((s: TcsCommands[F]) => s.aoFoldCommands.move.setPosition(AoFoldPosition.In)).some
      case (LightSource.GCAL, _)               => none
      case (_, AgMechPosition.Parked)          => none
      case _                                   => ((s: TcsCommands[F]) => s.aoFoldCommands.park.mark).some
    }
    val hrwfsPickup = (to.instrument, hwPos) match {
      case (Instrument.AcqCamSouth, AgMechPosition.In) |
          (Instrument.AcqCamNorth, AgMechPosition.In) =>
        none
      case (Instrument.AcqCamSouth, _) | (Instrument.AcqCamNorth, _) =>
        ((s: TcsCommands[F]) => s.hrwfsCommands.move.setPosition(HrwfsPickupPosition.In)).some
      case (_, AgMechPosition.Parked) | (_, AgMechPosition.Out)      => none
      case _ if port === 1                                           => (takeHrOut(_)).some
      case _                                                         => none
    }
    val reqPos      = ScienceFold.Position(from, to.scienceFoldSinkName(from), port)
    val scienceFold = (port, from, sfPos) match {
      case (1, LightSource.Sky, ScienceFold.Parked)        => none
      case (1, LightSource.Sky, _)                         =>
        ((s: TcsCommands[F]) => s.scienceFoldCommands.park.mark).some
      case (_, _, p: ScienceFold.Position) if p === reqPos => none
      case _                                               =>
        ((s: TcsCommands[F]) => s.scienceFoldCommands.move.setPosition(reqPos)).some
    }

    List(aoFold, hrwfsPickup, scienceFold).flattenOption
  }

  private val LightPathTimeout = FiniteDuration(60, SECONDS)

  private val Pwfs2ParkedCheckInterval = FiniteDuration(500, MILLISECONDS)

  // PWFS2 and the AO fold occupy the same space when extended, so the fold cannot move until the
  // probe reads as parked. The completion of the park command is not taken as proof of it. A
  // failed read counts as not parked yet, so a short loss of connection does not stop the wait.
  private val waitForPwfs2Parked: F[Unit] =
    Temporal[F].timeoutTo(
      Temporal[F].tailRecM(())(_ =>
        sys.ags.status.p2Parked
          .verifiedRun(ConnectionTimeout)
          .map(_ === ParkStatus.Parked)
          .handleError(_ => false)
          .flatMap(
            _.fold(().asRight[Unit].pure[F],
                   Temporal[F].sleep(Pwfs2ParkedCheckInterval).as(().asLeft[Unit])
            )
          )
      ),
      Pwfs2ParkTimeout,
      Temporal[F].raiseError(
        new LightPathException(
          "Timed out waiting for PWFS2 to park before moving the AO fold"
        )
      )
    )

  // Sends the commands needed to get the requested light path. The boolean tells if any mechanism
  // was commanded to move.
  private def sendLightPath(from: LightSource, to: LightSink): F[(ApplyCommandResult, Boolean)] =
    for {
      p2Parked <-
        sys.ags.status.p2Parked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      aoParked <-
        sys.ags.status.aoParked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      aoPos    <- aoParked.fold(AgMechPosition.Parked.pure[F],
                                sys.ags.status.aoName.verifiedRun(ConnectionTimeout)
                  )
      hwParked <-
        sys.ags.status.hwParked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      hwPos    <- hwParked.fold(AgMechPosition.Parked.pure[F],
                                sys.ags.status.hwName.verifiedRun(ConnectionTimeout)
                  )
      sfParked <-
        sys.ags.status.sfParked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      sfPos    <- sfParked.fold(ScienceFold.Parked.pure[F],
                                sys.ags.status.sfName.verifiedRun(ConnectionTimeout)
                  )
      // ports    <- getInstrumentPorts
      _        <- (pwfs2Park *> waitForPwfs2Parked).whenA(!p2Parked && from === LightSource.AO)
      ret      <-
        getInstrumentPort(to.instrument)
          .flatMap {
            _.map { p =>
              val moves = lightPathMoves(from, to, p, aoPos, hwPos, sfPos)
              if (moves.isEmpty) (ApplyCommandResult.Completed, false).pure[F]
              else
                moves
                  .reduce(_ andThen _)(sys.tcsEpics.startCommand(LightPathTimeout))
                  .post
                  .verifiedRun(ConnectionTimeout)
                  .map((_, true))
            }
              .getOrElse((ApplyCommandResult.Completed, false).pure[F])
          }
    } yield ret

  private def waitInPositionAfterConfig(timeout: FiniteDuration, settleTime: FiniteDuration) =
    sys.tcsEpics.status.waitInPosition(settleTime, timeout).verifiedRun(ConnectionTimeout)

  // The TCS in-position flag does not cover the A&G mechanisms (science fold, etc.).
  private def waitAGInPositionAfterConfig(timeout: FiniteDuration) =
    sys.tcsEpics.status.waitAGInPosition(timeout).verifiedRun(ConnectionTimeout)

  override def lightPath(from: LightSource, to: LightSink): F[ApplyCommandResult] =
    sendLightPath(from, to).flatMap { case (r, moved) =>
      waitAGInPositionAfterConfig(agInPositionTimeout(from)).whenA(moved).as(r)
    }

  private val hrwfsStream: String = "hrwfsScience"

  override def hrwfsObserve(exposureTime: TimeSpan): F[ApplyCommandResult] = (
    sys.hrwfs
      .startCommand(timeout)
      .setExposureTime(exposureTime.toSeconds.toDouble)
      .setNumberOfFrames(-1)
      .setQuicklookStream(hrwfsStream)
      .setDhsOption(2)
      .post *>
      sys.hrwfs
        .startCommand(timeout)
        .setDhsLabel("NONE")
        .post
  ).verifiedRun(ConnectionTimeout)

  override def hrwfsStopObserve: F[ApplyCommandResult] =
    sys.hrwfs
      .startCommand(timeout)
      .stop
      .post
      .verifiedRun(ConnectionTimeout)

  private val M1ParkTimeout = FiniteDuration(30, SECONDS)

  override def m1Park: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(M1ParkTimeout).m1Commands.park.post.verifiedRun(ConnectionTimeout)

  override def m1Unpark: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(M1ParkTimeout).m1Commands.unpark.post.verifiedRun(ConnectionTimeout)

  override def m1UpdateOn: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(timeout)
    .m1Commands
    .ao(true)
    .m1Commands
    .figureUpdates(true)
    .post
    .verifiedRun(ConnectionTimeout)

  override def m1UpdateOff: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(timeout).m1Commands.ao(false).post.verifiedRun(ConnectionTimeout)

  override def m1ZeroFigure: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(M1ParkTimeout)
      .m1Commands
      .zero("FIGURE")
      .post
      .verifiedRun(ConnectionTimeout)

  override def m1LoadAoFigure: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(timeout)
    .m1Commands
    .loadModel(M1Model.Ao)
    .post
    .verifiedRun(ConnectionTimeout)

  override def m1LoadNonAoFigure: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(timeout)
    .m1Commands
    .loadModel(M1Model.NonAo)
    .post
    .verifiedRun(ConnectionTimeout)

  val SettleTime: FiniteDuration = FiniteDuration.apply(1, TimeUnit.SECONDS)

  private def rectToPolar(x: Angle, y: Angle): (Angle, Angle) = {
    val size: Angle  = Angle.fromDoubleRadians(
      Math.sqrt(
        Math.pow(x.toSignedDoubleRadians, 2.0)
          + Math.pow(y.toSignedDoubleRadians, 2.0)
      )
    )
    val angle: Angle = Angle.fromDoubleRadians(
      Math.atan2(y.toSignedDoubleRadians, x.toSignedDoubleRadians)
    )

    (size, angle)
  }

  private def applyAcquisitionAdj(
    offset: Offset,
    ipa:    Option[Angle],
    iaa:    Option[Angle]
  ): F[ApplyCommandResult] = {
    val (s, angle) = rectToPolar(-offset.q.toAngle, offset.p.toAngle)
    val size       = Angle.signedDecimalArcseconds.get(s).doubleValue
    val adjTimeout =
      if (ipa.isDefined && iaa.isDefined) List(RotMoveTimeout, offsetTimeout(size)).max
      else offsetTimeout(size)

    (ipa, iaa)
      .mapN { (ip, ia) =>
        sys.tcsEpics.startCommand(RotMoveTimeout).rotatorCommand.ipa(ip).rotatorCommand.iaa(ia).post
      }
      .getOrElse(VerifiedEpics.pureF(ApplyCommandResult.Completed))
      .verifiedRun(ConnectionTimeout) *>
      (if (Math.abs(size) > 1e-6) {
         sys.tcsEpics
           .startCommand(CommandAcknowledgeTimeout)
           .originAdjustCommand
           .frame(ReferenceFrame.Instrument)
           .originAdjustCommand
           .size(size)
           .originAdjustCommand
           .angle(angle)
           .originAdjustCommand
           .vtMask(
             List(VirtualTelescope.SourceA, VirtualTelescope.SourceB, VirtualTelescope.SourceC)
           )
           .post
       } else VerifiedEpics.pureF(ApplyCommandResult.Completed)).verifiedRun(ConnectionTimeout) <*
      (if (Math.abs(size) > 1e-6 || (ipa.isDefined && iaa.isDefined))
         sys.tcsEpics.status.waitInPosition(SettleTime, adjTimeout)
       else VerifiedEpics.unit[F, F]).verifiedRun(ConnectionTimeout)

  }

  private def shouldPauseGuide(offset: Offset, ipa: Option[Angle], iaa: Option[Angle]): Boolean =
    (ipa.isDefined && iaa.isDefined) ||
      offset.p.toAngle =!= Angle.Angle0 ||
      offset.q.toAngle =!= Angle.Angle0

  override def acquisitionAdj(offset: Offset, ipa: Option[Angle], iaa: Option[Angle])(
    guide: GuideConfig
  ): F[ApplyCommandResult] =
    readGuideState.flatMap { gs =>
      Logger[F].debug(
        (gs.isGuiding && shouldPauseGuide(offset, ipa, iaa)).fold("P", "Not p") +
          s"ausing loops because isGuiding = ${gs.isGuiding} and requirePause = ${shouldPauseGuide(offset, ipa, iaa)}"
      ) *>
        pauseGuide.whenA(gs.isGuiding && shouldPauseGuide(offset, ipa, iaa)) *>
        applyAcquisitionAdj(offset, ipa, iaa) <*
        (
          Logger[F].debug(
            (guide.tcsGuide.isGuiding && (!gs.isGuiding || shouldPauseGuide(offset, ipa, iaa)))
              .fold("R", "Not r") +
              s"esuming loops because requestedGuide = ${guide.tcsGuide.isGuiding} and wasNotGuiding = ${!gs.isGuiding} or hadToPause = ${shouldPauseGuide(offset, ipa, iaa)}"
          ) *>
            resumeGuide(guide.tcsGuide)
              .whenA(
                guide.tcsGuide.isGuiding && (!gs.isGuiding || shouldPauseGuide(offset, ipa, iaa))
              )
        )
    }

  private def wfsRefAdjustParams(
    st:  PwfsAngles[F],
    pol: (Angle, Angle)
  ): F[(ReferenceFrame, Double, Angle)] = (st.tableAngle, st.armAngle)
    .mapN { (tableAngle, armAngle) =>
      (ReferenceFrame.XY,
       Angle.signedDecimalArcseconds.get(pol._1).doubleValue,
       pol._2 + tableAngle + armAngle
      )
    }
    .verifiedRun(ConnectionTimeout)

  private def adjustParams(
    handsetAdjustment: HandsetAdjustment
  ): F[(ReferenceFrame, Double, Angle)] =
    handsetAdjustment match {
      case HandsetAdjustment.EquatorialAdjustment(deltaRA, deltaDec)                         =>
        val pol = rectToPolar(deltaDec, deltaRA)
        (ReferenceFrame.Tracking, Angle.signedDecimalArcseconds.get(pol._1).doubleValue, pol._2)
          .pure[F]
      case HandsetAdjustment.FocalPlaneAdjustment(value)                                     =>
        val pol = rectToPolar(value.deltaY.value, -value.deltaX.value)
        (ReferenceFrame.XY, Angle.signedDecimalArcseconds.get(pol._1).doubleValue, pol._2).pure[F]
      case HandsetAdjustment.HorizontalAdjustment(deltaAz, deltaEl)                          =>
        val pol = rectToPolar(deltaEl, deltaAz)
        (ReferenceFrame.AzimuthElevation,
         Angle.signedDecimalArcseconds.get(pol._1).doubleValue,
         pol._2
        )
          .pure[F]
      case HandsetAdjustment.InstrumentAdjustment(value)                                     =>
        val pol = rectToPolar(-value.q.toAngle, value.p.toAngle)
        (ReferenceFrame.Instrument, Angle.signedDecimalArcseconds.get(pol._1).doubleValue, pol._2)
          .pure[F]
      case HandsetAdjustment.ProbeFrameAdjustment(probeRefFrame, deltaX, deltaY, alignAngle) =>
        probeRefFrame match {
          case GuideProbe.PWFS1                             =>
            wfsRefAdjustParams(sys.ags.status.pwfs1Angles, rectToPolar(-deltaX, -deltaY))
          case GuideProbe.PWFS2                             =>
            wfsRefAdjustParams(sys.ags.status.pwfs2Angles, rectToPolar(deltaX, deltaY))
          case GuideProbe.GmosOIWFS                         =>
            val pol = rectToPolar(deltaY, deltaX)
            (ReferenceFrame.XY,
             Angle.signedDecimalArcseconds.get(pol._1).doubleValue,
             pol._2 + alignAngle.getOrElse(Angle.Angle0)
            ).pure[F]
          case GuideProbe.Flamingos2OIWFS                   =>
            val pol = rectToPolar(deltaY, deltaX)
            (ReferenceFrame.XY,
             Angle.signedDecimalArcseconds.get(pol._1).doubleValue,
             pol._2 + alignAngle.getOrElse(Angle.Angle0)
            ).pure[F]
          case GuideProbe.AltairAOWFS | GuideProbe.Unguided =>
            ???
        }
    }

  private val AdjTimeout = FiniteDuration(20, SECONDS)

  override def targetAdjust(
    target:            VirtualTelescope,
    handsetAdjustment: HandsetAdjustment,
    openLoops:         Boolean
  )(guide: GuideConfig): F[ApplyCommandResult] =
    pauseGuide.whenA(openLoops) *>
      adjustParams(handsetAdjustment).flatMap { case (frame, size, angle) =>
        sys.tcsEpics
          .startCommand(AdjTimeout)
          .targetAdjustCommand
          .frame(frame)
          .targetAdjustCommand
          .size(size)
          .targetAdjustCommand
          .angle(angle)
          .targetAdjustCommand
          .vtMask(List(target))
          .post
          .verifiedRun(ConnectionTimeout) <*
          sys.tcsEpics.status
            .waitInPosition(SettleTime, offsetTimeout(size))
            .verifiedRun(ConnectionTimeout)
      } <*
      resumeGuide(guide.tcsGuide).whenA(openLoops)

  override def originAdjust(handsetAdjustment: HandsetAdjustment, openLoops: Boolean)(
    guide: GuideConfig
  ): F[ApplyCommandResult] =
    pauseGuide.whenA(openLoops) *>
      adjustParams(handsetAdjustment).flatMap { case (frame, size, angle) =>
        sys.tcsEpics
          .startCommand(AdjTimeout)
          .originAdjustCommand
          .frame(frame)
          .originAdjustCommand
          .size(size)
          .originAdjustCommand
          .angle(angle)
          .originAdjustCommand
          .vtMask(
            List(VirtualTelescope.SourceA, VirtualTelescope.SourceB, VirtualTelescope.SourceC)
          )
          .post
          .verifiedRun(ConnectionTimeout) <*
          sys.tcsEpics.status
            .waitInPosition(SettleTime, offsetTimeout(size))
            .verifiedRun(ConnectionTimeout)
      } <*
      resumeGuide(guide.tcsGuide).whenA(openLoops)

  private def calcOffsetMove(offset: Offset): F[OffsetMove] =
    for {
      iaa          <- sys.tcsEpics.status.instrAA.verifiedRun(ConnectionTimeout)
      (curX, curY) <- sys.tcsEpics.status.focalPlaneOffsetA.verifiedRun(ConnectionTimeout)
      fp            = FocalPlaneOffset.fromOffset(offset, iaa)
    } yield OffsetMove.from(fp.deltaX.value.toLengthInFocalPlane,
                            fp.deltaY.value.toLengthInFocalPlane,
                            curX,
                            curY
    )

  private def oiwfsSettleTime(instrument: Instrument): FiniteDuration = instrument match {
    case Instrument.Niri | Instrument.Gnirs => FiniteDuration(4, TimeUnit.SECONDS)
    case _                                  => SettleTime
  }

  // The OIWFS is only waited for when it is actually in use for guiding.
  private def offsetSettleTime(
    oiInstrument: Option[Instrument],
    guide:        TelescopeGuideConfig
  ): FiniteDuration =
    oiInstrument
      .filter(_ => activeWfs(guide).oiwfs)
      .map(i => List(SettleTime, oiwfsSettleTime(i)).max)
      .getOrElse(SettleTime)

  private def sendOffset(move: OffsetMove): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(AdjTimeout)
      .focalPlaneOffsetCommand
      .offsetX(move.demandX)
      .focalPlaneOffsetCommand
      .offsetY(move.demandY)
      .post
      .verifiedRun(ConnectionTimeout)

  private def applyOffset(move: OffsetMove, settleTime: FiniteDuration): F[ApplyCommandResult] =
    if (move.isNull) ApplyCommandResult.Completed.pure[F]
    else
      sendOffset(move) <*
        waitInPositionAfterConfig(offsetTimeout(move.displacementArcsec), settleTime)

  override def offset(offset: Offset, guiding: Boolean)(
    guide:       GuideConfig,
    wfsTracking: WfsGuideStates
  ): F[ApplyCommandResult] =
    for {
      gs           <- readGuideState
      pg           <- getProbesGuideState.verifiedRun(ConnectionTimeout)
      oiInstrument <- sys.ags.status.oiwfsName.verifiedRun(ConnectionTimeout)
      move         <- calcOffsetMove(offset)
      // guiding = false always forces a pause; otherwise pause only if the displacement is large
      // enough to risk losing lock on an in-use guider.
      pause         =
        gs.isGuiding &&
          (!guiding ||
            mustPauseWhileOffsetting(move.displacement, oiInstrument, guide.tcsGuide, wfsTracking))
      _            <- pauseGuide.whenA(pause)
      // When guiding is turned off for this offset, also stop probe tracking on the WFS that
      // was guiding, so it doesn't try to follow the star through the move. When guiding is
      // turned back on, restore probe tracking to whatever was last explicitly configured.
      _            <- pauseWfsTracking(pg)
                        .verifiedRun(ConnectionTimeout)
                        .whenA(!guiding)
      r            <- applyOffset(move, offsetSettleTime(oiInstrument, guide.tcsGuide))
      _            <- resumeWfsTracking(pg, wfsTracking)
                        .verifiedRun(ConnectionTimeout)
                        .whenA(guiding)
      _            <- resumeGuide(guide.tcsGuide).whenA(guiding && (pause || !gs.isGuiding))
    } yield r

  // The instrument defocus is applied as focus offset B, leaving the instrument's own focus offset
  // (focus offset A, set on slew from the instrument specifics) unchanged.
  private def instrumentDefocus(defocus: Distance): F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(TcsConfigTimeout)
      .focusOffsetCommand
      .focusOffsetB(defocus)
      .post
      .verifiedRun(ConnectionTimeout)

  // The TCS reports the wavelength in Angstroms with no decimals
  private val WavelengthTolerance: Double = 0.5 // Å

  private def wavelengthChanged(wavelength: Wavelength): F[Boolean] =
    sys.tcsEpics.status.sourceAWavelength
      .verifiedRun(ConnectionTimeout)
      .map(
        _.forall(current =>
          Math.abs(
            current.toAngstroms.value.value.doubleValue - wavelength.toAngstroms.value.value.doubleValue
          ) > WavelengthTolerance
        )
      )

  // Same wavelength is applied to both beams (A and B). Like Observe, which handles it as a mount
  // parameter, wait for the telescope to be in position again if the wavelength changed.
  private def sendWavelength(wavelength: Wavelength): F[(ApplyCommandResult, Boolean)] =
    for {
      changed <- wavelengthChanged(wavelength)
      r       <- sys.tcsEpics
                   .startCommand(TcsConfigTimeout)
                   .sourceAWavel
                   .wavelength(wavelength)
                   .sourceBWavel
                   .wavelength(wavelength)
                   .post
                   .verifiedRun(ConnectionTimeout)
    } yield (r, changed)

  override def centralWavelength(wavelength: Wavelength): F[ApplyCommandResult] =
    sendWavelength(wavelength).flatMap { case (r, changed) =>
      waitInPositionAfterConfig(InPositionTimeout, SettleTime).whenA(changed).as(r)
    }

  // A LightSink for the given instrument, disregarding its light-sink variant (e.g. which of
  // NIRI's f-ratios, or GMOS's IFU mode): only its instrument identity matters to callers here.
  private def lightSinkFor(instrument: Instrument): Option[LightSink] =
    LightSink
      .fromInstrumentAndVariant(instrument, none)
      .orElse(LightSink.values.find(_.instrument === instrument))

  // The instrument reported at a given AGS port. The label generally matches
  // Instrument.referenceName, except GMOS and Visitor, which are reported without their
  // site-specific suffix (both GmosNorth/GmosSouth show up as "GMOS", both
  // VisitorNorth/VisitorSouth as "VISITOR"); site is used to discriminate those.
  private def instrumentAtPort(label: String): Option[Instrument] = label match {
    case "GMOS"    => (site === Site.GS).fold(Instrument.GmosSouth, Instrument.GmosNorth).some
    case "VISITOR" => (site === Site.GS).fold(Instrument.VisitorSouth, Instrument.VisitorNorth).some
    case other     => Instrument.values.find(_.referenceName.value === other)
  }

  // When the science fold is parked, starlight reaches either the acquisition camera or the
  // instrument at the bottom port (port 1), depending on the HR pickoff mirror: if it's in,
  // the light is diverted to the acquisition camera; if it's out (or parked), it passes
  // through to the bottom port instrument. Either way, it's the AO fold position, not the
  // science fold, that decides whether that starlight came from the sky or through AO: AO if
  // the AO fold is in, Sky otherwise (out or parked).
  private def parkedLightPath: F[Option[LightPath]] =
    for {
      hwParked <-
        sys.ags.status.hwParked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      hwPos    <- hwParked.fold(AgMechPosition.Parked.pure[F],
                                sys.ags.status.hwName.verifiedRun(ConnectionTimeout)
                  )
      aoParked <-
        sys.ags.status.aoParked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      aoPos    <- aoParked.fold(AgMechPosition.Parked.pure[F],
                                sys.ags.status.aoName.verifiedRun(ConnectionTimeout)
                  )
      sink     <- hwPos match {
                    case AgMechPosition.In =>
                      lightSinkFor(
                        (site === Site.GS).fold(Instrument.AcqCamSouth, Instrument.AcqCamNorth)
                      )
                        .pure[F]
                    case _                 =>
                      sys.ags.status
                        .portLabel(1)
                        .verifiedRun(ConnectionTimeout)
                        .map(instrumentAtPort(_).flatMap(lightSinkFor))
                  }
    } yield sink.map { s =>
      val source = aoPos match {
        case AgMechPosition.In => LightSource.AO
        case _                 => LightSource.Sky
      }
      LightPath(source, s)
    }

  // The science fold decodes to a LightSinkName; calcLightSink is the inverse of the LightSink
  // -> LightSinkName mapping (toLightSinkName), used here to recover the LightSink.
  private def configuredLightPath: F[Option[LightPath]] =
    sys.ags.status.sfName.verifiedRun(ConnectionTimeout).map {
      case ScienceFold.Position(source, sink, port) =>
        scala.util.Try(calcLightSink(sink, port, site)).toOption.map(LightPath(source, _))
      case _                                        => none
    }

  // The light path currently in effect, as read back from the science fold (or, when it's
  // parked, from the AO fold, HR pickoff mirror and bottom port).
  private def currentLightPath: F[Option[LightPath]] =
    for {
      sfParked <-
        sys.ags.status.sfParked.verifiedRun(ConnectionTimeout).map(_ === ParkStatus.Parked)
      result   <- if (sfParked) parkedLightPath else configuredLightPath
    } yield result

  // Logs the start, end and failure of a configureStep sub-step with its timeouts, to find which
  // sub-step caused a timeout.
  private def logStep[A](name: String, timeouts: String)(fa: F[A]): F[A] =
    Logger[F].debug(s"configureStep: $name (timeout $timeouts)") *>
      fa.onError { case e =>
        Logger[F].debug(s"configureStep: $name failed: ${e.getClass.getName}: ${e.getMessage}")
      } <* Logger[F].debug(s"configureStep: $name done")

  override def configureStep(
    offset:      Option[Offset],
    wavelength:  Option[Wavelength],
    lightPath:   Option[LightPath],
    defocus:     Option[Distance],
    guiding:     Boolean
  )(
    guide:       GuideConfig,
    wfsTracking: WfsGuideStates
  ): F[ApplyCommandResult] =
    for {
      gs               <- readGuideState
      pg               <- getProbesGuideState.verifiedRun(ConnectionTimeout)
      oiInstrument     <- sys.ags.status.oiwfsName.verifiedRun(ConnectionTimeout)
      tracking         <- isTracking(guide)
      // An offset or wavelength only makes sense if the telescope is following a target. Asking
      // for them otherwise is probably a mistake of the caller, which would go unnoticed because
      // nothing is waited for in that case.
      requested         =
        List(offset.as("an offset"), wavelength.as("a central wavelength")).flattenOption
      _                <-
        Logger[F]
          .warn(
            s"configureStep: the telescope is not tracking, but the step has ${requested.mkString(" and ")}"
          )
          .whenA(!tracking && requested.nonEmpty)
      // Only consult the rotator angle channel when there is actually an offset to apply.
      moveAndPause     <-
        offset.traverse { o =>
          calcOffsetMove(o).map { m =>
            (m, mustPauseWhileOffsetting(m.displacement, oiInstrument, guide.tcsGuide, wfsTracking))
          }
        }
      offsetMove        = moveAndPause.map(_._1)
      // OIWFS guiding may only stay/become enabled while starlight (Sky or AO) is being routed
      // to the same instrument OIWFS is configured for. The light path in effect once this
      // command completes is the one requested here, or, if none is requested, whatever is
      // currently configured. If that condition isn't met, guiding is forced off regardless of
      // the requested `guiding` value, and stays off until the light path is restored.
      oiwfsActive       = activeWfs(guide.tcsGuide).oiwfs
      effectiveGuiding <-
        if (!guiding || !oiwfsActive) guiding.pure[F]
        else
          lightPath
            .fold(currentLightPath)(_.some.pure[F])
            .map(_.exists(lp => lp.from.sendsStarlight && oiInstrument.contains(lp.to.instrument)))
      // guiding = false always forces a pause; otherwise pause only if the displacement (when
      // there is an offset) is large enough to risk losing lock on an in-use guider.
      pause             = gs.isGuiding && (!effectiveGuiding || moveAndPause.exists(_._2))
      _                <- logStep("pause guiding", CommandAcknowledgeTimeout.toString)(pauseGuide)
                            .whenA(pause)
      // When guiding is turned off, also stop probe tracking on the WFS that was guiding, so it
      // doesn't try to follow the star through the reconfiguration. When guiding is turned back
      // on, restore probe tracking to whatever was last explicitly configured.
      _                <- logStep("pause probe tracking", timeout.toString)(
                            pauseWfsTracking(pg).verifiedRun(ConnectionTimeout)
                          ).whenA(!effectiveGuiding)
      lpResult         <- lightPath.traverse { lp =>
                            logStep("light path", LightPathTimeout.toString)(
                              sendLightPath(lp.from, lp.to)
                            )
                          }
      wlResult         <- wavelength.traverse { w =>
                            logStep("central wavelength", TcsConfigTimeout.toString)(
                              sendWavelength(w)
                            )
                          }
      dfResult         <- defocus.traverse { d =>
                            logStep("defocus", TcsConfigTimeout.toString)(instrumentDefocus(d))
                          }
      offResult        <- offsetMove.filterNot(_.isNull).traverse { m =>
                            logStep("offset", AdjTimeout.toString)(sendOffset(m))
                          }
      // Like Observe, wait once, after everything has been sent: for the TCS to be in position if
      // the mount moved (offset or wavelength change) or, if it did not, for the A&G mechanisms
      // if the light path changed. A wavelength change waits for the full in-position timeout; an
      // offset, for a time that depends on how far the telescope has to move. The TCS in-position
      // flag never gets true if nothing is tracking, as in a calibration, so then only the A&G
      // mechanisms are waited for.
      inPositionTimeout =
        List(
          wlResult.exists(_._2).option(InPositionTimeout),
          offsetMove.filterNot(_.isNull).map(m => offsetTimeout(m.displacementArcsec))
        ).flattenOption.maxOption.filter(_ => tracking)
      _                <- inPositionTimeout match {
                            case Some(t) =>
                              logStep("wait for in position", t.toString)(
                                waitInPositionAfterConfig(t, offsetSettleTime(oiInstrument, guide.tcsGuide))
                              )
                            case None    =>
                              lightPath.traverse_ { lp =>
                                val t = agInPositionTimeout(lp.from)
                                logStep("wait for AG in position", t.toString)(
                                  waitAGInPositionAfterConfig(t)
                                ).whenA(lpResult.exists(_._2))
                              }
                          }
      _                <- logStep("resume probe tracking", timeout.toString)(
                            resumeWfsTracking(pg, wfsTracking).verifiedRun(ConnectionTimeout)
                          ).whenA(effectiveGuiding)
      _                <- logStep("resume guiding", CommandAcknowledgeTimeout.toString)(
                            resumeGuide(guide.tcsGuide)
                          ).whenA(effectiveGuiding && (pause || !gs.isGuiding))
    } yield offResult
      .orElse(dfResult)
      .orElse(wlResult.map(_._1))
      .orElse(lpResult.map(_._1))
      .getOrElse(ApplyCommandResult.Completed)

  override def pointingAdjust(handsetAdjustment: HandsetAdjustment): F[ApplyCommandResult] =
    adjustParams(handsetAdjustment).flatMap { case (frame, size, angle) =>
      sys.tcsEpics
        .startCommand(AdjTimeout)
        .pointingAdjustCommand
        .frame(frame)
        .pointingAdjustCommand
        .size(size)
        .pointingAdjustCommand
        .angle(angle)
        .post
        .verifiedRun(ConnectionTimeout)
    }

  override def targetOffsetAbsorb(target: VirtualTelescope): F[ApplyCommandResult] = {
    val selection: OffsetIndexSelection = target match {
      case VirtualTelescope.Mount | VirtualTelescope.SourceA | VirtualTelescope.SourceB |
          VirtualTelescope.SourceC =>
        OffsetIndexSelection.All
      case _ => OffsetIndexSelection.Index(0)
    }
    sys.tcsEpics
      .startCommand(timeout)
      .targetOffsetAbsorb
      .vt(target)
      .targetOffsetAbsorb
      .index(selection)
      .post
      .verifiedRun(ConnectionTimeout)
  }

  private val MaxClearedOffset: Double = 120.0 // arcsec

  override def targetOffsetClear(target: VirtualTelescope, openLoops: Boolean)(
    guide: GuideConfig
  ): F[ApplyCommandResult] =
    pauseGuide.whenA(openLoops) *>
      sys.tcsEpics
        .startCommand(AdjTimeout)
        .targetOffsetClear
        .vt(target)
        .targetOffsetClear
        .index(OffsetIndexSelection.All)
        .post
        .verifiedRun(ConnectionTimeout) <*
      sys.tcsEpics.status
        .waitInPosition(SettleTime, offsetTimeout(MaxClearedOffset))
        .verifiedRun(ConnectionTimeout) <*
      resumeGuide(guide.tcsGuide).whenA(openLoops)

  override def originOffsetAbsorb: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(timeout)
      .originOffsetAbsorb
      .vt(VirtualTelescope.SourceA)
      .originOffsetAbsorb
      .index(OffsetIndexSelection.All)
      .post
      .verifiedRun(ConnectionTimeout) *>
      sys.tcsEpics
        .startCommand(timeout)
        .originOffsetAbsorb
        .vt(VirtualTelescope.SourceB)
        .originOffsetAbsorb
        .index(OffsetIndexSelection.All)
        .post
        .verifiedRun(ConnectionTimeout) *>
      sys.tcsEpics
        .startCommand(timeout)
        .originOffsetAbsorb
        .vt(VirtualTelescope.SourceC)
        .originOffsetAbsorb
        .index(OffsetIndexSelection.All)
        .post
        .verifiedRun(ConnectionTimeout)

  override def originOffsetClear(openLoops: Boolean)(guide: GuideConfig): F[ApplyCommandResult] =
    pauseGuide.whenA(openLoops) *>
      sys.tcsEpics
        .startCommand(AdjTimeout)
        .originOffsetClear
        .vt(VirtualTelescope.SourceA)
        .originOffsetClear
        .index(OffsetIndexSelection.All)
        .post
        .verifiedRun(ConnectionTimeout) *>
      sys.tcsEpics
        .startCommand(timeout)
        .originOffsetClear
        .vt(VirtualTelescope.SourceB)
        .originOffsetClear
        .index(OffsetIndexSelection.All)
        .post
        .verifiedRun(ConnectionTimeout) *>
      sys.tcsEpics
        .startCommand(timeout)
        .originOffsetClear
        .vt(VirtualTelescope.SourceC)
        .originOffsetClear
        .index(OffsetIndexSelection.All)
        .post
        .verifiedRun(ConnectionTimeout) <*
      sys.tcsEpics.status
        .waitInPosition(SettleTime, offsetTimeout(MaxClearedOffset))
        .verifiedRun(ConnectionTimeout) <*
      resumeGuide(guide.tcsGuide).whenA(openLoops)

  override def pointingOffsetClearLocal: F[ApplyCommandResult] =
    sys.tcsEpics
      .startCommand(AdjTimeout)
      .pointingConfigCommand
      .name(PointingParameter.CA)
      .pointingConfigCommand
      .level(PointingConfigLevel.Local)
      .pointingConfigCommand
      .value(0.0)
      .post
      .verifiedRun(ConnectionTimeout) *>
      sys.tcsEpics
        .startCommand(AdjTimeout)
        .pointingConfigCommand
        .name(PointingParameter.CE)
        .pointingConfigCommand
        .level(PointingConfigLevel.Local)
        .pointingConfigCommand
        .value(0.0)
        .post
        .verifiedRun(ConnectionTimeout)

  override def pointingOffsetAbsorbGuide: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(timeout).absorbGuideCommand.mark.post.verifiedRun(ConnectionTimeout)

  override def pointingOffsetClearGuide: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(AdjTimeout).zeroGuideCommand.mark.post.verifiedRun(ConnectionTimeout)

  private val AcMechTimeout              = FiniteDuration(60, SECONDS)
  override val acCommands: AcCommands[F] = new AcCommands[F] {
    override def lens(l: AcLens): F[ApplyCommandResult] =
      sys.hrwfs.startCommand(AcMechTimeout).setLens(l).post.verifiedRun(ConnectionTimeout)

    override def ndFilter(ndFilter: AcNdFilter): F[ApplyCommandResult] = sys.hrwfs
      .startCommand(AcMechTimeout)
      .setNdFilter(ndFilter)
      .post
      .verifiedRun(ConnectionTimeout)

    override def filter(filter: AcFilter): F[ApplyCommandResult] =
      sys.hrwfs.startCommand(AcMechTimeout).setColFilter(filter).post.verifiedRun(ConnectionTimeout)

    private def setWindowSize(size: AcWindow): F[ApplyCommandResult] = {
      val cmd = sys.hrwfs.startCommand(AcMechTimeout)

      (size match {
        case AcWindow.Full            => cmd.enableWindow(0).setBinning(0)
        case AcWindow.Square100(x, y) =>
          cmd
            .enableWindow(1)
            .setBinning(0)
            .setWindowHeight(100)
            .setWindowWidth(100)
            .setWindowX(x)
            .setWindowY(y)
        case AcWindow.Square200(x, y) =>
          cmd
            .enableWindow(1)
            .setBinning(0)
            .setWindowHeight(200)
            .setWindowWidth(200)
            .setWindowX(x)
            .setWindowY(y)
      }).post.verifiedRun(ConnectionTimeout)
    }

    override def windowSize(size: AcWindow): F[ApplyCommandResult] =
      sys.hrwfs.status.observe.verifiedRun(ConnectionTimeout).flatMap { active =>
        hrwfsStopObserve.whenA(active === CarState.BUSY) *>
          setWindowSize(size) <*
          sys.hrwfs
            .startCommand(timeout)
            .setDhsLabel("NONE")
            .post
            .verifiedRun(ConnectionTimeout)
            .whenA(active === CarState.BUSY)
      }

    override def getState: F[AcMechsState] =
      (sys.hrwfs.status.lens, sys.hrwfs.status.ndFilter, sys.hrwfs.status.filter)
        .mapN(AcMechsState(_, _, _))
        .verifiedRun(ConnectionTimeout)

  }

  private val PwfsMechTimeout = FiniteDuration(20, SECONDS)

  private def buildPwfsMechanismCommands(
    l: Getter[TcsCommands[F], PwfsMechCommands[F]],
    w: Getter[TcsCommands[F], WavelengthCommand[F, TcsCommands[F]]]
  ): PwfsMechanismCommands[F] = new PwfsMechanismCommands[F] {

    override def filter(f: PwfsFilter): F[ApplyCommandResult] = {
      val filterAction = l
        .get(sys.tcsEpics.startCommand(PwfsMechTimeout))
        .filter(f)

      w.get(filterAction)
        .wavelength(f.wavel)
        .post
        .verifiedRun(ConnectionTimeout)
    }

    override def fieldStop(fs: PwfsFieldStop): F[ApplyCommandResult] = l
      .get(sys.tcsEpics.startCommand(PwfsMechTimeout))
      .fieldStop(fs)
      .post
      .verifiedRun(ConnectionTimeout)
  }

  override val pwfs1Mechs: PwfsMechanismCommands[F] = buildPwfsMechanismCommands(
    Getter[TcsCommands[F], PwfsMechCommands[F]](_.pwfs1MechCommands),
    Getter[TcsCommands[F], WavelengthCommand[F, TcsCommands[F]]](_.pwfs1Wavel)
  )

  override val pwfs2Mechs: PwfsMechanismCommands[F] = buildPwfsMechanismCommands(
    Getter[TcsCommands[F], PwfsMechCommands[F]](_.pwfs2MechCommands),
    Getter[TcsCommands[F], WavelengthCommand[F, TcsCommands[F]]](_.pwfs2Wavel)
  )

  private def getPwfsMechs(c: AgsEpicsSystem.PwfsMechs[F]): F[PwfsMechsState] =
    (c.colFilter, c.fieldStop).mapN(PwfsMechsState(_, _)).verifiedRun(ConnectionTimeout)

  override def getPwfs1Mechs: F[PwfsMechsState] = getPwfsMechs(sys.ags.status.pwfs1Mechs)

  override def getPwfs2Mechs: F[PwfsMechsState] = getPwfsMechs(sys.ags.status.pwfs2Mechs)

  override def getBaffles: F[BafflesState] =
    (sys.scs.getCentralBaffleState, sys.scs.getDeployableBaffleState)
      .mapN(BafflesState(_, _))
      .verifiedRun(ConnectionTimeout)

  protected def wfsCircularBuffer(
    ctr:    CircularBufferControl[F],
    enable: Boolean
  ): F[ApplyCommandResult] = ctr.circularBufferStatus
    .flatMap { x =>
      VerifiedEpics.ifF(x.map(_.imageEnabled === enable))(
        VerifiedEpics.pureF(ApplyCommandResult.Completed)
      )(
        ctr
          .startCircularBufferCommand(timeout)
          .setEnabled(enable)
          .post
      )
    }
    .verifiedRun(ConnectionTimeout)

  override def pwfs1CircularBuffer(enable: Boolean): F[ApplyCommandResult] =
    wfsCircularBuffer(sys.pwfs1, enable)

  override def pwfs2CircularBuffer(enable: Boolean): F[ApplyCommandResult] =
    wfsCircularBuffer(sys.pwfs2, enable)

  protected def getWfsConfig(
    wfs: WfsEpicsSystem[F],
    cb:  CircularBufferControl[F]
  ): F[WfsConfiguration] = (wfs.getIntegrationTime, cb.circularBufferStatus)
    .mapN((it, cbs) => WfsConfiguration(it, cbs.imageEnabled))
    .verifiedRun(ConnectionTimeout)

  override def getPwfs1Config: F[WfsConfiguration] = getWfsConfig(sys.pwfs1, sys.pwfs1)

  override def getPwfs2Config: F[WfsConfiguration] = getWfsConfig(sys.pwfs2, sys.pwfs2)

  protected def wfsConfigStream(
    wfsSys: WfsEpicsSystem[F],
    cbSys:  CircularBufferControl[F]
  ): Resource[F, Stream[F, WfsConfiguration]] = {
    val startVal: VerifiedEpics[F, F, WfsConfiguration] = (
      wfsSys.getIntegrationTime.attemptRun,
      cbSys.circularBufferStatus.map(_.imageEnabled).attemptRun
    ).mapN((exp, sav) => WfsConfiguration(exp.getOrElse(TimeSpan.Zero), sav.getOrElse(false)))

    val streams: VerifiedEpics[F, Resource[F, *], Stream[F, Either[TimeSpan, Boolean]]] =
      (wfsSys.integrationTimeStream, cbSys.imgCircularBufferStream).mapN(_.either(_))

    (startVal.liftK[Resource[F, *]], streams)
      .mapN { (v0, ssr) =>
        ssr.scan(v0) { (current, update) =>
          update.fold(t => current.copy(exposureTime = t), s => current.copy(saving = s))
        }
      }
      .verifiedRun(ConnectionTimeout)
  }

  def pwfs1ConfigStream: Resource[F, Stream[F, WfsConfiguration]] = wfsConfigStream(
    sys.pwfs1,
    sys.pwfs1
  )

  def pwfs2ConfigStream: Resource[F, Stream[F, WfsConfiguration]] = wfsConfigStream(
    sys.pwfs2,
    sys.pwfs2
  )

  def isTracking(guideConfig: GuideConfig): F[Boolean] = getTelescopeState.map { t =>
    t.mount.following.isFollowing ||
    t.crcs.following.isFollowing ||
    t.scs.following.isFollowing ||
    (guideUsesPwfs1(guideConfig.tcsGuide.m1Guide,
                    guideConfig.tcsGuide.m2Guide
    ) && t.pwfs1.following.isFollowing) ||
    (guideUsesPwfs2(guideConfig.tcsGuide.m1Guide,
                    guideConfig.tcsGuide.m2Guide
    ) && t.pwfs2.following.isFollowing) ||
    (guideUsesOiwfs(guideConfig.tcsGuide.m1Guide,
                    guideConfig.tcsGuide.m2Guide
    ) && t.oiwfs.following.isFollowing)
  }

  private def wfsQlMode(
    stL:          Lens[State, WfsConfigState],
    active:       VerifiedEpics[F, F, BinaryYesNo],
    guideUsesWfs: (m1Guide: M1GuideConfig, m2Guide: M2GuideConfig) => Boolean,
    setupPwfs:    (exposureTime: TimeSpan, isQL: Boolean) => F[ApplyCommandResult]
  )(mode: QlMode): F[ApplyCommandResult] =
    stateRef.updateAndGet(stL.andThen(Focus[WfsConfigState](_.qlMode)).replace(mode)).flatMap {
      st =>
        val wfsConfig = stL.get(st)

        active.verifiedRun(ConnectionTimeout).map(_ === BinaryYesNo.Yes).flatMap { act =>
          if (act) {
            wfsConfig.period
              .map { t =>
                readGuideState.flatMap(g => setupPwfs(t, guideUsesWfs(g.m1Guide, g.m2Guide)))
              }
              .getOrElse(ApplyCommandResult.Completed.pure[F])
          } else ApplyCommandResult.Completed.pure[F]
        }
    }

  override def pwfs1QlMode(mode: QlMode): F[ApplyCommandResult] =
    wfsQlMode(Focus[State](_.pwfs1),
              sys.tcsEpics.status.pwfs1On,
              guideUsesPwfs1,
              setupPwfs1Observe
    )(mode)

  override def pwfs2QlMode(mode: QlMode): F[ApplyCommandResult] =
    wfsQlMode(Focus[State](_.pwfs2),
              sys.tcsEpics.status.pwfs2On,
              guideUsesPwfs2,
              setupPwfs2Observe
    )(mode)

  override def oiwfsQlMode(mode: QlMode): F[ApplyCommandResult] =
    wfsQlMode(Focus[State](_.oiwfs),
              sys.tcsEpics.status.oiwfsOn,
              guideUsesOiwfs,
              setupOiwfsObserve
    )(mode)

  private val scienceFoldParkTimeout                    = FiniteDuration(60, SECONDS)
  override def agScienceFoldPark: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(scienceFoldParkTimeout)
    .scienceFoldCommands
    .park
    .mark
    .post
    .verifiedRun(ConnectionTimeout)

  private val pickoffMirrorParkTimeout                    = FiniteDuration(60, SECONDS)
  override def agPickoffMirrorPark: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(pickoffMirrorParkTimeout)
    .hrwfsCommands
    .park
    .mark
    .post
    .verifiedRun(ConnectionTimeout)

  private val aoFoldParkTimeout                    = FiniteDuration(60, SECONDS)
  override def agAoFoldPark: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(aoFoldParkTimeout)
    .aoFoldCommands
    .park
    .mark
    .post
    .verifiedRun(ConnectionTimeout)

  private val agAllParkTimeout                  =
    List(scienceFoldParkTimeout, pickoffMirrorParkTimeout, aoFoldParkTimeout).max
  override def agAllPark: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(agAllParkTimeout)
    .scienceFoldCommands
    .park
    .mark
    .aoFoldCommands
    .park
    .mark
    .hrwfsCommands
    .park
    .mark
    .post
    .verifiedRun(ConnectionTimeout)

  // All the enclosure control from TCS is commanded from the same CAD. Even if only one parameter is changed, it is necesary that all inputs have valid values, otherwise the command fails.
  private def partialDomeModeCmd(
    timeout:        FiniteDuration,
    domeMode:       Option[DomeMode] = None,
    shutterMode:    Option[ShutterMode] = None,
    domeEnabled:    Option[Boolean] = None,
    shutterEnabled: Option[Boolean] = None
  ): F[ApplyCommandResult] = (
    sys.tcsEpics.status.enclosureCommandsState.domeMode,
    sys.tcsEpics.status.enclosureCommandsState.shuttersMode,
    sys.tcsEpics.status.enclosureCommandsState.shuttersAperture,
    sys.tcsEpics.status.enclosureCommandsState.domeEnabled,
    sys.tcsEpics.status.enclosureCommandsState.shuttersEnabled
  ).tupled
    .mapRun(_.flatMap { (dm, _, slit, _, _) =>
      val domeModeAp       = (cmds: TcsCommands[F]) =>
        domeMode
          .map(cmds.ecsCarouselModeCmd.setDomeMode)
          .getOrElse(dm.fold(cmds.ecsCarouselModeCmd.setDomeMode(DomeMode.default))(_ => cmds))
      val shutterModeAp    = (cmds: TcsCommands[F]) =>
        shutterMode
          .map(cmds.ecsCarouselModeCmd.setShutterMode)
          .getOrElse(
            dm.fold(cmds.ecsCarouselModeCmd.setShutterMode(ShutterMode.default))(_ => cmds)
          )
      val shutterHeightApp = (cmds: TcsCommands[F]) =>
        shutterMode match {
          case Some(ShutterMode.Tracking(height)) => cmds.ecsCarouselModeCmd.setSlitHeight(height)
          case _                                  => slit.fold(cmds.ecsCarouselModeCmd.setSlitHeight(Distance.Zero))(_ => cmds)
        }
      val domeEnableAp     = (cmds: TcsCommands[F]) =>
        domeEnabled
          .map(cmds.ecsCarouselModeCmd.setDomeEnable)
          .getOrElse(dm.fold(cmds.ecsCarouselModeCmd.setDomeEnable(false))(_ => cmds))
      val shutterEnableAp  = (cmds: TcsCommands[F]) =>
        shutterEnabled
          .map(cmds.ecsCarouselModeCmd.setShutterEnable)
          .getOrElse(dm.fold(cmds.ecsCarouselModeCmd.setShutterEnable(false))(_ => cmds))

      (domeModeAp >>> shutterModeAp >>> shutterHeightApp >>> domeEnableAp >>> shutterEnableAp)(
        sys.tcsEpics.startCommand(timeout)
      ).post.verifiedRun(ConnectionTimeout)
    })
    .verifiedRun(ConnectionTimeout)

  private val domeModeTimeout                                       = FiniteDuration(60, SECONDS)
  override def ecsEnableDome(mode: DomeMode): F[ApplyCommandResult] =
    partialDomeModeCmd(timeout = domeModeTimeout, domeMode = mode.some, domeEnabled = true.some)

  private val domeDisableTimeout                     = FiniteDuration(10, SECONDS)
  override def ecsDisableDome: F[ApplyCommandResult] =
    partialDomeModeCmd(timeout = domeDisableTimeout, domeEnabled = false.some)

  protected val domeParkPosition: Angle
  private val domeParkTimeout                       = FiniteDuration(60, SECONDS)
  private def moveDomeToPark: F[ApplyCommandResult] = sys.tcsEpics
    .startCommand(domeParkTimeout)
    .ecsCarouselMoveCmd
    .setAngle(domeParkPosition)
    .post
    .verifiedRun(ConnectionTimeout)

  // Dome tracking must be disabled before the dome can be parked
  override def ecsDomePark: F[ApplyCommandResult] = ecsDisableDome *> moveDomeToPark

  private val shutterModeTimeout                                           = FiniteDuration(60, SECONDS)
  override def ecsEnableShutters(mode: ShutterMode): F[ApplyCommandResult] = partialDomeModeCmd(
    timeout = shutterModeTimeout,
    shutterMode = mode.some,
    shutterEnabled = true.some
  )

  private val shutterDisableTimeout                      = FiniteDuration(10, SECONDS)
  override def ecsDisableShutters: F[ApplyCommandResult] =
    partialDomeModeCmd(timeout = shutterDisableTimeout, shutterEnabled = false.some)

  // The shutters ignore close commands while they are moving, so they must be stopped first. Stop
  // and close have no feedback, so some time is needed between them for the stop to take effect.
  private val shuttersStopToCloseDelay = FiniteDuration(500, MILLISECONDS)

  // Shutters tracking must be disabled before the shutters can be parked
  override def ecsShuttersPark: F[ApplyCommandResult] =
    ecsDisableShutters *> (
      sys.ecs.commands.stopShutters *>
        VerifiedEpics.liftF[F, F, Unit](Temporal[F].sleep(shuttersStopToCloseDelay)) *>
        sys.ecs.commands.closeShutters
    ).verifiedRun(ConnectionTimeout).as(ApplyCommandResult.Completed)

  // Both ventilation gates are controlled from the same CAD, and every time it is triggered it moves
  // both gates to the positions in its inputs. To move only one of them, the input of the other one
  // is set to its current position.
  private def partialVentGateCmd(
    timeout:         FiniteDuration,
    eastVentGatePos: Option[IntPercent] = none,
    westVentGatePos: Option[IntPercent] = none
  ): F[ApplyCommandResult] = (sys.ecs.status.eastVentGatePos, sys.ecs.status.westVentGatePos).tupled
    .mapRun(_.flatMap { (ec, wc) =>
      sys.tcsEpics
        .startCommand(timeout)
        .ecsVenGatesMoveCmd
        .setVentGateEast(eastVentGatePos.getOrElse(ec).value.toDouble / 100.0)
        .ecsVenGatesMoveCmd
        .setVentGateWest(westVentGatePos.getOrElse(wc).value.toDouble / 100.0)
        .post
        .verifiedRun(ConnectionTimeout)
    })
    .verifiedRun(ConnectionTimeout)

  private val ventGateTimeout                                                   = FiniteDuration(60, SECONDS)
  override def ecsMoveEastVentGate(position: IntPercent): F[ApplyCommandResult] =
    partialVentGateCmd(ventGateTimeout, eastVentGatePos = position.some)

  override def ecsCloseEastVentGate: F[ApplyCommandResult] =
    sys.ecs.commands.closeEastVentGate
      .verifiedRun(ConnectionTimeout)
      .as(ApplyCommandResult.Completed)

  override def ecsMoveWestVentGate(position: IntPercent): F[ApplyCommandResult] =
    partialVentGateCmd(ventGateTimeout, westVentGatePos = position.some)

  override def ecsCloseWestVentGate: F[ApplyCommandResult] =
    sys.ecs.commands.closeWestVentGate
      .verifiedRun(ConnectionTimeout)
      .as(ApplyCommandResult.Completed)

  private val azUnwrapTimeout                       = FiniteDuration(60, SECONDS)
  override def azimuthUnwrap: F[ApplyCommandResult] =
    sys.tcsEpics.status.azimuthDemand.verifiedRun(ConnectionTimeout).flatMap { az =>
      sys.tcsEpics
        .startCommand(azUnwrapTimeout)
        .wrapsCommand
        .azimuth((az < AzimuthAngle.OneEighty).fold(UnwrapMode.Plus, UnwrapMode.Minus))
        .post
        .verifiedRun(ConnectionTimeout)
    }

  private val rotUnwrapTimeout                  = FiniteDuration(60, SECONDS)
  override def rotUnwrap: F[ApplyCommandResult] =
    sys.tcsEpics.status.rotatorDemand.verifiedRun(ConnectionTimeout).flatMap { rot =>
      sys.tcsEpics
        .startCommand(rotUnwrapTimeout)
        .wrapsCommand
        .rotator((rot < RotatorAngle.Ninety).fold(UnwrapMode.Plus, UnwrapMode.Minus))
        .post
        .verifiedRun(ConnectionTimeout)
    }

  private val wfsUnwrapTimeout                    = FiniteDuration(60, SECONDS)
  override def pwfs1Unwrap: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(wfsUnwrapTimeout).pwfs1Unwrap.mark.post.verifiedRun(ConnectionTimeout)

  override def pwfs2Unwrap: F[ApplyCommandResult] =
    sys.tcsEpics.startCommand(wfsUnwrapTimeout).pwfs2Unwrap.mark.post.verifiedRun(ConnectionTimeout)
}

object TcsBaseControllerEpics {

  // An offset move, expressed in the focal plane. The pause criteria, the timeout and the settle
  // time all depend on the displacement, i.e. how far the telescope has to move from the offset it
  // currently has to the demanded one, and not on the absolute value of the demanded offset.
  private[tcs] case class OffsetMove(demandX: Distance, demandY: Distance, displacement: Distance) {
    val displacementMm: Double     = displacement.toMillimeters.value.toDouble
    val displacementArcsec: Double =
      Angle.decimalArcseconds.get(displacement.toAngleInFocalPlane).doubleValue
    val isNull: Boolean            = displacementMm <= OffsetMove.Tolerance
  }

  private[tcs] object OffsetMove {
    // The TCS offset resolution. Offsets that differ by less than this are not applied again.
    val Tolerance: Double = 1e-6 // mm

    def from(
      demandX:  Distance,
      demandY:  Distance,
      currentX: Distance,
      currentY: Distance
    ): OffsetMove = {
      val dx = demandX.toMillimeters.value.toDouble - currentX.toMillimeters.value.toDouble
      val dy = demandY.toMillimeters.value.toDouble - currentY.toMillimeters.value.toDouble
      OffsetMove(demandX,
                 demandY,
                 Distance.fromBigDecimalMillimeters(BigDecimal(Math.hypot(dx, dy)))
      )
    }
  }

  // Guiding is paused during an offset only if the displacement is large enough to risk losing
  // lock on a guider that is actually in use. Kept as separate constants (even though they agree
  // today) since each guider's tolerance may need to be tuned independently later.
  private[tcs] val Pwfs1OffsetThreshold: Distance =
    Angle.fromBigDecimalArcseconds(0.01).toLengthInFocalPlane
  private[tcs] val Pwfs2OffsetThreshold: Distance =
    Angle.fromBigDecimalArcseconds(0.01).toLengthInFocalPlane
  private[tcs] val AoOffsetThreshold: Distance    =
    Angle.fromBigDecimalArcseconds(0.01).toLengthInFocalPlane

  private[tcs] def oiwfsOffsetThreshold(instrument: Instrument): Option[Distance] =
    instrument match {
      case Instrument.Flamingos2 | Instrument.GmosSouth | Instrument.GmosNorth =>
        Angle.fromBigDecimalArcseconds(0.01).toLengthInFocalPlane.some
      case _                                                                   => none // hasOI instruments without a threshold defined yet
    }

  private[tcs] case class ActiveWfs(pwfs1: Boolean, pwfs2: Boolean, oiwfs: Boolean)

  // Which of the PWFS1/PWFS2/OIWFS probes are currently designated as an M1 or M2 guide
  // source, i.e. are actually in use for guiding right now.
  private[tcs] def activeWfs(guide: TelescopeGuideConfig): ActiveWfs = ActiveWfs(
    pwfs1 = guide.m2Guide.uses(TipTiltSource.PWFS1) || guide.m1Guide.uses(M1Source.PWFS1),
    pwfs2 = guide.m2Guide.uses(TipTiltSource.PWFS2) || guide.m1Guide.uses(M1Source.PWFS2),
    oiwfs = guide.m2Guide.uses(TipTiltSource.OIWFS) || guide.m1Guide.uses(M1Source.OIWFS)
  )

  // The displacement is the distance the telescope moves from its current offset to the demanded
  // one, not the absolute value of the demanded offset. A guider only counts if it is in use by
  // M1/M2 and its probe tracking is active.
  private[tcs] def mustPauseWhileOffsetting(
    displacement: Distance,
    oiInstrument: Option[Instrument],
    guide:        TelescopeGuideConfig,
    wfsTracking:  WfsGuideStates
  ): Boolean = {
    val displacementMm  = displacement.toMillimeters.value.toDouble
    val distanceSquared = displacementMm * displacementMm

    def thresholdSquared(t: Distance): Double = {
      val mm = t.toMillimeters.value.toDouble
      mm * mm
    }

    val active = activeWfs(guide)

    val thresholds = List(
      (active.pwfs1 && wfsTracking.pwfs1.active).option(Pwfs1OffsetThreshold),
      (active.pwfs2 && wfsTracking.pwfs2.active).option(Pwfs2OffsetThreshold),
      (guide.m2Guide.uses(TipTiltSource.GAOS) || guide.m1Guide.uses(M1Source.GAOS))
        .option(AoOffsetThreshold),
      oiInstrument
        .filter(_ => active.oiwfs && wfsTracking.oiwfs.active)
        .flatMap(oiwfsOffsetThreshold)
    )

    // Does the displacement surpass any of the applicable thresholds?
    thresholds.exists(_.exists(thresholdSquared(_) < distanceSquared))
  }

  def encodeOiwfsSelect(oiGuideConfig: Option[GuiderConfig], instrument: Instrument): String =
    oiGuideConfig
      .flatMap { _ =>
        instrument match
          case Instrument.GmosNorth | Instrument.GmosSouth => "GMOS".some
          case Instrument.Gnirs                            => "GNIRS".some
          case Instrument.Niri                             => "NIRI".some
          case Instrument.Flamingos2                       => "F2".some
          case _                                           => None
      }
      .getOrElse("None")

  case class WfsConfigState(
    period:               Option[TimeSpan],
    qlMode:               QlMode,
    configuredForQl:      Option[Boolean],
    configuredForGuiding: Option[Boolean]
  )

  case class State(
    pwfs1: WfsConfigState,
    pwfs2: WfsConfigState,
    oiwfs: WfsConfigState
  )

  object State {
    val default: State = State(
      WfsConfigState(None, QlMode.default, None, None),
      WfsConfigState(None, QlMode.default, None, None),
      WfsConfigState(None, QlMode.default, None, None)
    )
  }

  case class WfsGuideStates(
    pwfs1: TrackingConfig,
    pwfs2: TrackingConfig,
    oiwfs: TrackingConfig
  )

  object WfsGuideStates {
    val noTracking: WfsGuideStates = WfsGuideStates(TrackingConfig.noTracking,
                                                    TrackingConfig.noTracking,
                                                    TrackingConfig.noTracking
    )
  }

  extension (x: TelescopeGuideConfig) {
    def isGuiding: Boolean =
      x.m1Guide =!= M1GuideConfig.M1GuideOff || x.m2Guide =!= M2GuideConfig.M2GuideOff || x.probeGuide.isDefined
  }

  extension (x: GuideState) {
    def isGuiding: Boolean =
      x.m1Guide =!= M1GuideConfig.M1GuideOff || x.m2Guide =!= M2GuideConfig.M2GuideOff
  }

  // For commands that complete immediately, this is the only timeout
  private val CommandAcknowledgeTimeout: FiniteDuration = 10.seconds
  // Timeout rate for offsets
  private val OffsetTimeout: Double                     = 1.0 // seconds/arcsec

  private[tcs] def offsetTimeout(size: Double): FiniteDuration =
    CommandAcknowledgeTimeout + (size * OffsetTimeout).seconds

}
