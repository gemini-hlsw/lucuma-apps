// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.Resource
import fs2.Stream
import lucuma.core.enums.Instrument
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.GuideConfig
import lucuma.core.model.IntPercent
import lucuma.core.model.TelescopeGuideConfig
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.navigate.LightSource
import navigate.model.AcMechsState
import navigate.model.AcWindow
import navigate.model.AltairGuideConfig
import navigate.model.BafflesState
import navigate.model.Distance
import navigate.model.FocalPlaneOffset
import navigate.model.GuideState
import navigate.model.GuidersQualityValues
import navigate.model.HandsetAdjustment
import navigate.model.InstrumentSpecifics
import navigate.model.LightPath
import navigate.model.PointingCorrections
import navigate.model.PwfsMechsState
import navigate.model.RotatorAngle
import navigate.model.RotatorTrackConfig
import navigate.model.SlewOptions
import navigate.model.SwapConfig
import navigate.model.Target
import navigate.model.TargetOffsets
import navigate.model.TcsConfig
import navigate.model.TelescopeState
import navigate.model.TrackingConfig
import navigate.model.WfsConfiguration
import navigate.model.enums.AcFilter
import navigate.model.enums.AcLens
import navigate.model.enums.AcNdFilter
import navigate.model.enums.CentralBafflePosition
import navigate.model.enums.DeployableBafflePosition
import navigate.model.enums.DomeMode
import navigate.model.enums.LightSink
import navigate.model.enums.PwfsFieldStop
import navigate.model.enums.PwfsFilter
import navigate.model.enums.QlMode
import navigate.model.enums.ShutterMode
import navigate.model.enums.VirtualTelescope
import navigate.server.ApplyCommandResult
import navigate.server.tcs.TcsBaseController.AcCommands
import navigate.server.tcs.TcsBaseController.PwfsMechanismCommands
import navigate.server.tcs.TcsBaseControllerEpics.WfsGuideStates

trait TcsBaseController[F[_]] {
  def mcsPark: F[ApplyCommandResult]
  def mcsFollow(enable:           Boolean): F[ApplyCommandResult]
  def azimuthUnwrap: F[ApplyCommandResult]
  def rotStop(useBrakes:          Boolean): F[ApplyCommandResult]
  def rotPark: F[ApplyCommandResult]
  def rotUnwrap: F[ApplyCommandResult]
  def rotFollow(enable:           Boolean): F[ApplyCommandResult]
  def rotMove(angle:              RotatorAngle): F[ApplyCommandResult]
  def tcsConfig(config:           TcsConfig)(guide:       GuideConfig): F[ApplyCommandResult]
  def slew(slewOptions:           SlewOptions, tcsConfig: TcsConfig): F[ApplyCommandResult]
  def swapTarget(swapConfig:      SwapConfig): F[ApplyCommandResult]
  def restoreTarget(config:       TcsConfig): F[ApplyCommandResult]
  def instrumentSpecifics(config: InstrumentSpecifics): F[ApplyCommandResult]
  def pwfs1Target(target:         Target): F[ApplyCommandResult]
  def pwfs2Target(target:         Target): F[ApplyCommandResult]
  def oiwfsTarget(target:         Target): F[ApplyCommandResult]
  def rotIaa(angle:               Angle): F[ApplyCommandResult]
  def rotTrackingConfig(cfg:      RotatorTrackConfig): F[ApplyCommandResult]
  def pwfs1ProbeTracking(config:  TrackingConfig): F[ApplyCommandResult]
  def pwfs1Park: F[ApplyCommandResult]
  def pwfs1Unwrap: F[ApplyCommandResult]
  def pwfs1Follow(enable:         Boolean): F[ApplyCommandResult]
  def pwfs2ProbeTracking(config:  TrackingConfig): F[ApplyCommandResult]
  def pwfs2Park: F[ApplyCommandResult]
  def pwfs2Unwrap: F[ApplyCommandResult]
  def pwfs2Follow(enable:         Boolean): F[ApplyCommandResult]
  def oiwfsProbeTracking(config:  TrackingConfig): F[ApplyCommandResult]
  def oiwfsPark: F[ApplyCommandResult]
  def oiwfsFollow(enable:         Boolean): F[ApplyCommandResult]

  /**
   * Enable the guide loops. `altair` has the Altair parameters, which are required if Altair is a
   * source of the corrections.
   */
  def enableGuide(
    config: TelescopeGuideConfig,
    altair: Option[AltairGuideConfig]
  ): F[ApplyCommandResult]
  def disableGuide: F[ApplyCommandResult]
  def pwfs1Observe(exposureTime:        TimeSpan): F[ApplyCommandResult]
  def pwfs1StopObserve: F[ApplyCommandResult]
  def pwfs1CircularBuffer(enable:       Boolean): F[ApplyCommandResult]
  def pwfs1QlMode(mode:                 QlMode): F[ApplyCommandResult]
  def pwfs1Sky(exposureTime:            TimeSpan)(guide: GuideConfig): F[ApplyCommandResult]
  def pwfs2Observe(exposureTime:        TimeSpan): F[ApplyCommandResult]
  def pwfs2CircularBuffer(enable:       Boolean): F[ApplyCommandResult]
  def pwfs2QlMode(mode:                 QlMode): F[ApplyCommandResult]
  def pwfs2StopObserve: F[ApplyCommandResult]
  def pwfs2Sky(exposureTime:            TimeSpan)(guide: GuideConfig): F[ApplyCommandResult]
  def oiwfsCircularBuffer(enable:       Boolean): F[ApplyCommandResult]
  def oiwfsQlMode(mode:                 QlMode): F[ApplyCommandResult]
  def oiwfsObserve(exposureTime:        TimeSpan): F[ApplyCommandResult]
  def oiwfsStopObserve: F[ApplyCommandResult]
  def oiwfsSky(exposureTime:            TimeSpan)(guide: GuideConfig): F[ApplyCommandResult]
  def hrwfsObserve(exposureTime:        TimeSpan): F[ApplyCommandResult]
  def hrwfsStopObserve: F[ApplyCommandResult]
  def baffles(
    central:    CentralBafflePosition,
    deployable: DeployableBafflePosition
  ): F[ApplyCommandResult]
  def scsFollow(enable:                 Boolean): F[ApplyCommandResult]
  def lightPath(from:                   LightSource, to: LightSink): F[ApplyCommandResult]
  def m1Park: F[ApplyCommandResult]
  def m1Unpark: F[ApplyCommandResult]
  def m1UpdateOn: F[ApplyCommandResult]
  def m1UpdateOff: F[ApplyCommandResult]
  def m1ZeroFigure: F[ApplyCommandResult]
  def m1LoadAoFigure: F[ApplyCommandResult]
  def m1LoadNonAoFigure: F[ApplyCommandResult]
  def acquisitionAdj(offset: Offset, ipa: Option[Angle], iaa: Option[Angle])(
    guide: GuideConfig
  ): F[ApplyCommandResult]
  def targetAdjust(
    target:            VirtualTelescope,
    handsetAdjustment: HandsetAdjustment,
    openLoops:         Boolean
  )(guide: GuideConfig): F[ApplyCommandResult]
  def targetOffsetAbsorb(target:        VirtualTelescope): F[ApplyCommandResult]
  def targetOffsetClear(target: VirtualTelescope, openLoops: Boolean)(
    guide: GuideConfig
  ): F[ApplyCommandResult]
  def originAdjust(handsetAdjustment: HandsetAdjustment, openLoops: Boolean)(
    guide: GuideConfig
  ): F[ApplyCommandResult]
  def offset(offset: Offset, guiding: Boolean)(
    guide:       GuideConfig,
    wfsTracking: WfsGuideStates
  ): F[ApplyCommandResult]
  def centralWavelength(wavelength:     Wavelength): F[ApplyCommandResult]
  def configureStep(
    offset:      Option[Offset],
    wavelength:  Option[Wavelength],
    lightPath:   Option[LightPath],
    defocus:     Option[Distance],
    guiding:     Boolean
  )(
    guide:       GuideConfig,
    wfsTracking: WfsGuideStates
  ): F[ApplyCommandResult]
  def originOffsetAbsorb: F[ApplyCommandResult]
  def originOffsetClear(openLoops:      Boolean)(guide:  GuideConfig): F[ApplyCommandResult]
  def pointingAdjust(handsetAdjustment: HandsetAdjustment): F[ApplyCommandResult]
  def pointingOffsetClearLocal: F[ApplyCommandResult]
  def pointingOffsetAbsorbGuide: F[ApplyCommandResult]
  def pointingOffsetClearGuide: F[ApplyCommandResult]

  // AG commmands
  def agScienceFoldPark: F[ApplyCommandResult]
  def agPickoffMirrorPark: F[ApplyCommandResult]
  def agAoFoldPark: F[ApplyCommandResult]
  def agAllPark: F[ApplyCommandResult]
  // ECS commands
  def ecsEnableDome(mode:           DomeMode): F[ApplyCommandResult]
  def ecsDisableDome: F[ApplyCommandResult]
  def ecsDomePark: F[ApplyCommandResult]
  def ecsEnableShutters(mode:       ShutterMode): F[ApplyCommandResult]
  def ecsDisableShutters: F[ApplyCommandResult]
  def ecsShuttersPark: F[ApplyCommandResult]
  def ecsMoveEastVentGate(position: IntPercent): F[ApplyCommandResult]
  def ecsCloseEastVentGate: F[ApplyCommandResult]
  def ecsMoveWestVentGate(position: IntPercent): F[ApplyCommandResult]
  def ecsCloseWestVentGate: F[ApplyCommandResult]

  val acCommands: AcCommands[F]

  val pwfs1Mechs: PwfsMechanismCommands[F]
  val pwfs2Mechs: PwfsMechanismCommands[F]

  // Queries
  def getGuideState: F[GuideState]
  def getGuideQuality: F[GuidersQualityValues]
  def getTelescopeState: F[TelescopeState]
  def getInstrumentPort(instrument: Instrument): F[Option[Int]]
  def getTargetAdjustments: F[TargetOffsets]
  def getPointingCorrections: F[PointingCorrections]
  def getOriginOffset: F[FocalPlaneOffset]
  def getPwfs1Mechs: F[PwfsMechsState]
  def getPwfs2Mechs: F[PwfsMechsState]
  def getBaffles: F[BafflesState]
  def getPwfs1Config: F[WfsConfiguration]
  def getPwfs2Config: F[WfsConfiguration]
  def getOiwfsConfig: F[WfsConfiguration]
  def pwfs1ConfigStream: Resource[F, Stream[F, WfsConfiguration]]
  def pwfs2ConfigStream: Resource[F, Stream[F, WfsConfiguration]]
  def oiwfsConfigStream: Resource[F, Stream[F, WfsConfiguration]]
}

object TcsBaseController {

  val SystemDefault: String  = "FK5"
  val EquinoxDefault: String = "J2000"
  val FixedSystem: String    = "Fixed"

  trait AcCommands[F[_]] {
    def lens(l:            AcLens): F[ApplyCommandResult]
    def ndFilter(ndFilter: AcNdFilter): F[ApplyCommandResult]
    def filter(filter:     AcFilter): F[ApplyCommandResult]
    def windowSize(size:   AcWindow): F[ApplyCommandResult]

    def getState: F[AcMechsState]
  }

  trait PwfsMechanismCommands[F[_]] {
    def filter(f:     PwfsFilter): F[ApplyCommandResult]
    def fieldStop(fs: PwfsFieldStop): F[ApplyCommandResult]
  }

}
