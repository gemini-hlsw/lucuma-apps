// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.MonadThrow
import cats.effect.Ref
import cats.syntax.all.*
import lucuma.core.enums.AltairNdFilter
import monocle.Focus
import navigate.epics.VerifiedEpics
import navigate.epics.VerifiedEpics.VerifiedEpics
import navigate.model.enums.AltairBeamSplitter
import navigate.model.enums.FollowStatus
import navigate.model.enums.ParkStatus
import navigate.server.ApplyCommandResult
import navigate.server.acm.CarState

import scala.concurrent.duration.FiniteDuration

object TestAltairEpicsSystem {

  /**
   * The statuses are what Altair reports, and the commands are recorded in the order they are
   * executed.
   */
  case class State(
    usingLaserWfs:   Boolean,
    uStageIn:        Boolean,
    zoomTracking:    Boolean,
    zoomBusy:        Boolean,
    zoomInPosition:  Boolean,
    wfsPositionBusy: Boolean,
    busy:            Boolean,
    matrixPrepState: CarState,
    matrixPrepMess:  String,
    flattenBusy:     Boolean,
    aoLoopRunning:   Boolean,
    aoLoopSettled:   Boolean,
    strapOn:         Boolean,
    sfoOn:           Boolean,
    strapLoopClosed: Boolean,
    sfoLoopClosed:   Boolean,
    oiBlend:         Boolean,
    lgsP1Source:     Boolean,
    lgsOiSource:     Boolean,
    follow:          FollowStatus,
    parked:          ParkStatus,
    useLaserWfs:     Option[Boolean],
    initWfs:         Option[Boolean],
    beamSplitter:    Option[AltairBeamSplitter],
    ngsNdFilter:     Option[AltairNdFilter],
    lgsNdFilter:     Option[AltairNdFilter],
    commands:        List[String],
    unreachable:     Boolean,
    sfoUnreachable:  Boolean = false
  )

  val defaultState: State = State(
    usingLaserWfs = false,
    uStageIn = false,
    zoomTracking = false,
    zoomBusy = false,
    zoomInPosition = false,
    wfsPositionBusy = false,
    busy = false,
    matrixPrepState = CarState.IDLE,
    matrixPrepMess = "",
    flattenBusy = false,
    aoLoopRunning = false,
    aoLoopSettled = false,
    strapOn = false,
    sfoOn = false,
    strapLoopClosed = false,
    sfoLoopClosed = false,
    oiBlend = false,
    lgsP1Source = false,
    lgsOiSource = false,
    follow = FollowStatus.NotFollowing,
    parked = ParkStatus.Parked,
    useLaserWfs = none,
    initWfs = none,
    beamSplitter = none,
    ngsNdFilter = none,
    lgsNdFilter = none,
    commands = Nil,
    unreachable = false
  )

  /**
   * @param tcs
   *   if it is given, the AO loop follows the `aoCorrect` command of the TCS, as the real one does:
   *   it is closed if the last command was `ON`, and opened if it was anything else. Until a
   *   command is given it is as the state says.
   */
  def build[F[_]: MonadThrow](
    s:   Ref[F, State],
    tcs: Option[Ref[F, TestTcsEpicsSystem.State]] = none
  ): AltairEpicsSystem[F] =
    new AltairEpicsSystem[F] {
      private def record[A](
        name: String
      )(f: State => State): VerifiedEpics[F, F, ApplyCommandResult] =
        VerifiedEpics.liftF(
          s.update(f.andThen(Focus[State](_.commands).modify(_ :+ name)))
            .as(ApplyCommandResult.Completed: ApplyCommandResult)
        )

      /** Reading the status fails if Altair is unreachable */
      private def read[A](f: State => A): VerifiedEpics[F, F, A] =
        VerifiedEpics.liftF(
          s.get.flatMap(st =>
            if (st.unreachable) MonadThrow[F].raiseError[A](new Exception("Altair unreachable"))
            else f(st).pure[F]
          )
        )

      private def readF[A](f: State => F[A]): VerifiedEpics[F, F, A] =
        VerifiedEpics.liftF(
          s.get.flatMap(st =>
            if (st.unreachable) MonadThrow[F].raiseError[A](new Exception("Altair unreachable"))
            else f(st)
          )
        )

      private def aoLoopRunningNow(st: State): F[Boolean] =
        tcs.fold(st.aoLoopRunning.pure[F])(
          _.get.map(_.aoCorrect.value.fold(st.aoLoopRunning)(_ === "ON"))
        )

      override val status: AltairEpicsSystem.AltairStatus[F] =
        new AltairEpicsSystem.AltairStatus[F] {
          override def usingLaserWfs: VerifiedEpics[F, F, Boolean]           =
            read(_.usingLaserWfs)
          override def uStageIn: VerifiedEpics[F, F, Boolean]                =
            read(_.uStageIn)
          override def zoomTracking: VerifiedEpics[F, F, Boolean]            =
            read(_.zoomTracking)
          override def zoomBusy: VerifiedEpics[F, F, Boolean]                =
            read(_.zoomBusy)
          override def zoomInPosition: VerifiedEpics[F, F, Boolean]          =
            read(_.zoomInPosition)
          override def wfsPositionBusy: VerifiedEpics[F, F, Boolean]         =
            read(_.wfsPositionBusy)
          override def busy: VerifiedEpics[F, F, Boolean]                    =
            read(_.busy)
          override def matrixPreparationState: VerifiedEpics[F, F, CarState] =
            read(_.matrixPrepState)
          override def matrixPreparationMessage: VerifiedEpics[F, F, String] =
            read(_.matrixPrepMess)
          override def flattenBusy: VerifiedEpics[F, F, Boolean]             =
            read(_.flattenBusy)
          override def aoLoopRunning: VerifiedEpics[F, F, Boolean]           =
            readF(aoLoopRunningNow)
          override def aoLoopSettled: VerifiedEpics[F, F, Boolean]           =
            read(_.aoLoopSettled)
          override def strapOn: VerifiedEpics[F, F, Boolean]                 =
            read(_.strapOn)
          override def sfoOn: VerifiedEpics[F, F, Boolean]                   =
            readF(st =>
              if (st.sfoUnreachable)
                MonadThrow[F].raiseError[Boolean](new Exception("SFO unreachable"))
              else st.sfoOn.pure[F]
            )
          override def strapLoopClosed: VerifiedEpics[F, F, Boolean]         =
            read(_.strapLoopClosed)
          override def sfoLoopClosed: VerifiedEpics[F, F, Boolean]           =
            read(_.sfoLoopClosed)
          override def oiBlend: VerifiedEpics[F, F, Boolean]                 =
            read(_.oiBlend)
          override def lgsP1Source: VerifiedEpics[F, F, Boolean]             =
            read(_.lgsP1Source)
          override def lgsOiSource: VerifiedEpics[F, F, Boolean]             =
            read(_.lgsOiSource)
          override def follow: VerifiedEpics[F, F, FollowStatus]             =
            read(_.follow)
          override def parked: VerifiedEpics[F, F, ParkStatus]               =
            read(_.parked)
        }

      override val commands: AltairEpicsSystem.AltairCommands[F] =
        new AltairEpicsSystem.AltairCommands[F] {
          override def useLaserWfs(
            enable:  Boolean,
            timeout: FiniteDuration
          ): VerifiedEpics[F, F, ApplyCommandResult] =
            record("useLaserWfs")(Focus[State](_.useLaserWfs).replace(enable.some))

          override def initWfs(
            laser:   Boolean,
            timeout: FiniteDuration
          ): VerifiedEpics[F, F, ApplyCommandResult] =
            record("initWfs")(Focus[State](_.initWfs).replace(laser.some))

          override def beamSplitter(
            position: AltairBeamSplitter
          ): VerifiedEpics[F, F, ApplyCommandResult] =
            record("beamSplitter")(Focus[State](_.beamSplitter).replace(position.some))

          override def calibrationSourceOff: VerifiedEpics[F, F, ApplyCommandResult] =
            record("calibrationSourceOff")(identity)

          override def deformableMirrorVoltageOn: VerifiedEpics[F, F, ApplyCommandResult] =
            record("deformableMirrorVoltageOn")(identity)

          override def ngsNdFilter(
            position: AltairNdFilter,
            timeout:  FiniteDuration
          ): VerifiedEpics[F, F, ApplyCommandResult] =
            record("ngsNdFilter")(Focus[State](_.ngsNdFilter).replace(position.some))

          override def lgsNdFilter(
            position: AltairNdFilter,
            timeout:  FiniteDuration
          ): VerifiedEpics[F, F, ApplyCommandResult] =
            record("lgsNdFilter")(Focus[State](_.lgsNdFilter).replace(position.some))
        }
    }
}
