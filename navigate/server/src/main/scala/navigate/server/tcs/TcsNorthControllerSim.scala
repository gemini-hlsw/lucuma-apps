// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.Async
import cats.syntax.all.*
import fs2.concurrent.SignallingRef
import lucuma.core.enums.Instrument
import lucuma.core.model.TelescopeGuideConfig
import monocle.syntax.all.focus
import mouse.boolean.*
import navigate.model.AltairGuideConfig
import navigate.model.AltairGuideMode
import navigate.model.AltairGuideState
import navigate.model.GuideState
import navigate.model.MechSystemState
import navigate.model.enums.AcNdFilter
import navigate.model.enums.FollowStatus.Following
import navigate.model.enums.FollowStatus.NotFollowing
import navigate.model.enums.ParkStatus.NotParked
import navigate.model.enums.ParkStatus.Parked
import navigate.server.ApplyCommandResult

class TcsNorthControllerSim[F[_]: Async](stateRef: SignallingRef[F, TcsSimState])
    extends TcsBaseControllerSim[F](stateRef)
    with TcsNorthController[F] {

  override val acValidNdFilters: List[AcNdFilter] = List(AcNdFilter.Open,
                                                         AcNdFilter.Nd100,
                                                         AcNdFilter.Nd1000,
                                                         AcNdFilter.Filt04,
                                                         AcNdFilter.Filt06,
                                                         AcNdFilter.Filt08
  )

  override def getInstrumentPort(instrument: Instrument): F[Option[Int]] = (instrument match {
    case Instrument.AcqCamNorth  => 1
    case Instrument.Alopeke      => 2
    case Instrument.GmosNorth    => 5
    case Instrument.Gnirs        => 3
    case Instrument.Gpi          => 0
    case Instrument.Igrins2      => 1
    case Instrument.MaroonX      => 0
    case Instrument.VisitorNorth => 0
    case _                       => 0
  }).some.filter(_ =!= 0).pure[F]

  override def altairFollow(enable: Boolean): F[ApplyCommandResult] =
    stateRef
      .update(
        TcsSimState.telescope.modify(
          _.focus(_.altair)
            .replace(MechSystemState(NotParked, enable.fold(Following, NotFollowing)))
        )
      )
      .as(ApplyCommandResult.Completed)

  override def altairPark: F[ApplyCommandResult] =
    stateRef
      .update(
        TcsSimState.telescope.modify(
          _.focus(_.altair).replace(MechSystemState(Parked, NotFollowing))
        )
      )
      .as(ApplyCommandResult.Completed)

  override def altairUnpark: F[ApplyCommandResult] =
    stateRef
      .update(
        TcsSimState.telescope.modify(
          _.focus(_.altair).replace(MechSystemState(NotParked, NotFollowing))
        )
      )
      .as(ApplyCommandResult.Completed)

  /**
   * Besides the M1 and M2 guide, the Altair state follows the Altair parameters, if there are any.
   * Everything settles at once and the sensors the parameters ask for are on and closed, as if the
   * real ones had done it.
   */
  override def enableGuide(
    config: TelescopeGuideConfig,
    altair: Option[AltairGuideConfig]
  ): F[ApplyCommandResult] =
    super.enableGuide(config, altair) <*
      altair.traverse_(a => stateRef.update(TcsSimState.altair.replace(altairGuideState(a))))

  /** Disabling the guide also opens the AO loop, as the real controller does */
  override def disableGuide: F[ApplyCommandResult] =
    super.disableGuide <*
      stateRef.update(
        TcsSimState.altair.modify(_.copy(aoLoopClosed = false, aoLoopSettled = false))
      )

  override def getGuideState: F[GuideState] =
    (super.getGuideState, stateRef.get.map(_.altair)).mapN((g, a) => g.copy(altair = a.some))

  private def altairGuideState(config: AltairGuideConfig): AltairGuideState = {
    val default = AltairGuideState.default
    val base    = default.copy(aoLoopClosed = config.correct, aoLoopSettled = config.correct)
    config.mode match {
      case AltairGuideMode.Ngs(oiBlend)   => base.copy(oiBlend = oiBlend)
      case AltairGuideMode.Lgs(ttgs, sfo) =>
        base.copy(
          laserMode = true,
          strapOn = ttgs.isDefined,
          sfoOn = sfo.isDefined,
          strapLoopClosed = ttgs.isDefined,
          sfoLoopClosed = sfo.isDefined
        )
      case AltairGuideMode.LgsP1(p1)      => base.copy(laserMode = true, lgsP1Source = p1)
    }
  }

}

object TcsNorthControllerSim {
  def build[F[_]: Async]: F[TcsNorthControllerSim[F]] =
    SignallingRef.of[F, TcsSimState](TcsSimState.default).map(new TcsNorthControllerSim(_))
}
