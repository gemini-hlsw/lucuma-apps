// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.MonadThrow
import cats.effect.Resource
import cats.effect.Temporal
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.AltairNdFilter
import mouse.boolean.*
import navigate.epics.EpicsService
import navigate.epics.VerifiedEpics
import navigate.epics.VerifiedEpics.*
import navigate.model.enums.AltairBeamSplitter
import navigate.model.enums.FollowStatus
import navigate.model.enums.FollowStatus.Following
import navigate.model.enums.FollowStatus.NotFollowing
import navigate.model.enums.ParkStatus
import navigate.model.enums.ParkStatus.NotParked
import navigate.model.enums.ParkStatus.Parked
import navigate.server.ApplyCommandResult
import navigate.server.acm.CadDirective
import navigate.server.acm.CarState
import navigate.server.acm.TaskControlCommand
import navigate.server.acm.writeCadParam
import navigate.server.epicsdata.BinaryOnOffCapitalized

import scala.concurrent.duration.FiniteDuration

trait AltairEpicsSystem[F[_]] {
  val status: AltairEpicsSystem.AltairStatus[F]
  val commands: AltairEpicsSystem.AltairCommands[F]
}

object AltairEpicsSystem {

  trait AltairStatus[F[_]] {

    /** Is Altair set up to use the laser wavefront sensor (LGS)? */
    def usingLaserWfs: VerifiedEpics[F, F, Boolean]

    /** Is the LGS U stage in? */
    def uStageIn: VerifiedEpics[F, F, Boolean]

    /** Is the LGS zoom tracking? */
    def zoomTracking: VerifiedEpics[F, F, Boolean]

    /** Is the LGS zoom moving? */
    def zoomBusy: VerifiedEpics[F, F, Boolean]

    /** Is the LGS zoom in position? */
    def zoomInPosition: VerifiedEpics[F, F, Boolean]

    /** Is the AOWFS probe moving, or following? This includes the gimbals. */
    def wfsPositionBusy: VerifiedEpics[F, F, Boolean]

    /** Is Altair, at its top level, busy? */
    def busy: VerifiedEpics[F, F, Boolean]

    /**
     * State of the preparation of the control matrix, the BUSY field of Altair's `prepareCm`
     * taskControl record. The TCS only forwards that command, so the TCS apply that carries it does
     * not show whether Altair accepted it. It goes to ERROR, for example, if the guide star
     * position is out of range.
     */
    def matrixPreparationState: VerifiedEpics[F, F, CarState]

    /** Message of the `prepareCm` taskControl record, which tells why it failed */
    def matrixPreparationMessage: VerifiedEpics[F, F, String]

    /** Is the deformable mirror being flattened? It is the BUSY field of Altair's `flatten`. */
    def flattenBusy: VerifiedEpics[F, F, Boolean]

    /** Is the AO loop (the inner one, of the deformable mirror) closed? */
    def aoLoopRunning: VerifiedEpics[F, F, Boolean]

    /** Has the AO loop settled? It is the `wfcs:settled` status, a double that is 0 if not. */
    def aoLoopSettled: VerifiedEpics[F, F, Boolean]

    /**
     * Is STRAP, the tip-tilt sensor of the laser mode, on? It is on if its gate level is 1 or more.
     */
    def strapOn: VerifiedEpics[F, F, Boolean]

    /** Is the slow focus sensor integrating? It is the `sfo:observing` status. */
    def sfoOn: VerifiedEpics[F, F, Boolean]

    /** Is the STRAP tip/tilt correction, used only with the laser star, closed? */
    def strapLoopClosed: VerifiedEpics[F, F, Boolean]

    /**
     * Is the SFO focus correction, used only with the laser star, closed? It is `enabled` in the
     * `lgszoomSfoLoop` status.
     */
    def sfoLoopClosed: VerifiedEpics[F, F, Boolean]

    /** Is the OI wavefront sensor blended into the Altair correction? */
    def oiBlend: VerifiedEpics[F, F, Boolean]

    /** Is PWFS1 the source of the tip-tilt in the LGS mode? */
    def lgsP1Source: VerifiedEpics[F, F, Boolean]

    /** Is the OIWFS the source of the tip-tilt in the LGS mode? */
    def lgsOiSource: VerifiedEpics[F, F, Boolean]

    /** Is the AOWFS probe following its guide star? It is the `followS` status of Altair. */
    def follow: VerifiedEpics[F, F, FollowStatus]

    /** Is Altair parked? It is the `sad:parked` status, a long that is 1 if parked, 0 if not. */
    def parked: VerifiedEpics[F, F, ParkStatus]
  }

  /**
   * Altair commands. `useLaserWfs` and `initWfs` are taskControl records, and the ND filters are
   * assemblyControl records, which behave the same way: they end when the record goes back to idle,
   * or fail if it reports an error.
   */
  trait AltairCommands[F[_]] {

    /** Switch between the natural and laser wavefront sensors */
    def useLaserWfs(
      enable:  Boolean,
      timeout: FiniteDuration
    ): VerifiedEpics[F, F, ApplyCommandResult]

    /** Initialize the wavefront sensor, laser or natural */
    def initWfs(laser: Boolean, timeout: FiniteDuration): VerifiedEpics[F, F, ApplyCommandResult]

    /**
     * Select the beam splitter. It is a CAD record without a completion status, so, as in TCC, it
     * only starts the movement and does not wait for it.
     */
    def beamSplitter(position: AltairBeamSplitter): VerifiedEpics[F, F, ApplyCommandResult]

    /**
     * Turn off the lamps of the calibration source of Altair. Like the beam splitter, it is a CAD
     * record without a completion status.
     */
    def calibrationSourceOff: VerifiedEpics[F, F, ApplyCommandResult]

    /**
     * Turn on the voltage of the deformable mirror. As in TCC, the CAD record is marked and then
     * started, and, like the beam splitter, it has no completion status.
     */
    def deformableMirrorVoltageOn: VerifiedEpics[F, F, ApplyCommandResult]

    /** Move the neutral density filter of the natural guide star wavefront sensor */
    def ngsNdFilter(
      position: AltairNdFilter,
      timeout:  FiniteDuration
    ): VerifiedEpics[F, F, ApplyCommandResult]

    /** Move the neutral density filter of the laser guide star wavefront sensor */
    def lgsNdFilter(
      position: AltairNdFilter,
      timeout:  FiniteDuration
    ): VerifiedEpics[F, F, ApplyCommandResult]
  }

  // Value of the MODE parameter of the assemblies that makes them move to the demanded position
  private val AssemblyMoveMode: String = "1"

  // Value of the MODE parameter of the calibration source selection, as in TCC
  private val CalSourceMode: String = "1"

  private def encodeNdFilter(f: AltairNdFilter): String = f match {
    case AltairNdFilter.In  => "IN"
    case AltairNdFilter.Out => "OUT"
  }

  private def encodeBeamSplitter(b: AltairBeamSplitter): String = b match {
    case AltairBeamSplitter.Bs589     => "BS_589"
    case AltairBeamSplitter.Bs8502500 => "BS_850_2500"
    case AltairBeamSplitter.Bs8505000 => "BS_850_5000"
  }

  private[tcs] def buildSystem[F[_]: {MonadThrow, Temporal}](
    ch:        AltairChannels[F],
    useLwfs:   TaskControlCommand[F],
    wfsInit:   TaskControlCommand[F],
    ngsNdFilt: TaskControlCommand[F],
    lgsNdFilt: TaskControlCommand[F]
  ): AltairEpicsSystem[F] = new AltairEpicsSystem[F] {

    private def read[A](c: navigate.epics.Channel[F, A]): VerifiedEpics[F, F, A] =
      readChannel(ch.telltale, c)

    override val status: AltairStatus[F] = new AltairStatus[F] {
      override def usingLaserWfs: VerifiedEpics[F, F, Boolean] =
        read(ch.useLwfs).map(_.equalsIgnoreCase("ON"))

      override def uStageIn: VerifiedEpics[F, F, Boolean] =
        read(ch.uStage).map(_.equalsIgnoreCase("IN"))

      override def zoomTracking: VerifiedEpics[F, F, Boolean] =
        read(ch.zoomMode).map(_.equalsIgnoreCase("TRACK"))

      override def zoomBusy: VerifiedEpics[F, F, Boolean] =
        read(ch.zoomBusy).map(_.equalsIgnoreCase("BUSY"))

      override def zoomInPosition: VerifiedEpics[F, F, Boolean] =
        read(ch.zoomInPosition).map(_ =!= 0)

      override def wfsPositionBusy: VerifiedEpics[F, F, Boolean] =
        read(ch.wfsPositionBusy).map(_ === CarState.BUSY)

      override def busy: VerifiedEpics[F, F, Boolean] =
        read(ch.gaosBusy).map(_ === CarState.BUSY)

      override def matrixPreparationState: VerifiedEpics[F, F, CarState] =
        read(ch.matrixPrepState)

      override def matrixPreparationMessage: VerifiedEpics[F, F, String] =
        read(ch.matrixPrepMessage)

      override def flattenBusy: VerifiedEpics[F, F, Boolean] =
        read(ch.flattenBusy).map(_ === CarState.BUSY)

      override def aoLoopRunning: VerifiedEpics[F, F, Boolean] =
        read(ch.aoLoopRunning).map(_ =!= 0)

      override def aoLoopSettled: VerifiedEpics[F, F, Boolean] =
        read(ch.aoLoopSettled).map(_ =!= 0.0)

      override def strapOn: VerifiedEpics[F, F, Boolean] =
        read(ch.strapGate).map(_ >= 1)

      override def sfoOn: VerifiedEpics[F, F, Boolean] =
        read(ch.sfoObserving).map(_ === 1)

      override def strapLoopClosed: VerifiedEpics[F, F, Boolean] =
        read(ch.strapLoop).map(_ === 1)

      override def sfoLoopClosed: VerifiedEpics[F, F, Boolean] =
        read(ch.sfoLoop).map(_.trim.equalsIgnoreCase("enabled"))

      override def oiBlend: VerifiedEpics[F, F, Boolean] =
        read(ch.oiBlend).map(_ === 1)

      override def lgsP1Source: VerifiedEpics[F, F, Boolean] =
        read(ch.lgsP1Source).map(_ === 1)

      override def lgsOiSource: VerifiedEpics[F, F, Boolean] =
        read(ch.lgsOiSource).map(_ === 1)

      override def follow: VerifiedEpics[F, F, FollowStatus] =
        read(ch.follow).map(f => f.trim.equalsIgnoreCase("ON").fold(Following, NotFollowing))

      override def parked: VerifiedEpics[F, F, ParkStatus] =
        read(ch.parked).map(p => (p =!= 0).fold(Parked, NotParked))
    }

    override val commands: AltairCommands[F] = new AltairCommands[F] {
      override def useLaserWfs(
        enable:  Boolean,
        timeout: FiniteDuration
      ): VerifiedEpics[F, F, ApplyCommandResult] =
        useLwfs.post(
          timeout,
          writeCadParam(ch.telltale, ch.useLwfsParam)(
            enable.fold(BinaryOnOffCapitalized.On, BinaryOnOffCapitalized.Off)
          )
        )

      override def initWfs(
        laser:   Boolean,
        timeout: FiniteDuration
      ): VerifiedEpics[F, F, ApplyCommandResult] =
        wfsInit.post(
          timeout,
          writeCadParam(ch.telltale, ch.wfsInitParam)(laser.fold(1, 0))
        )

      override def beamSplitter(
        position: AltairBeamSplitter
      ): VerifiedEpics[F, F, ApplyCommandResult] =
        writeCadParam(ch.telltale, ch.beamSplitterParam)(encodeBeamSplitter(position)) *>
          writeChannel(ch.telltale, ch.beamSplitterDir)(CadDirective.START.pure[F]) *>
          VerifiedEpics.liftF(
            Temporal[F].sleep(OiwfsEpicsSystem.commandWaitTime).as(ApplyCommandResult.Completed)
          )

      override def calibrationSourceOff: VerifiedEpics[F, F, ApplyCommandResult] =
        writeCadParam(ch.telltale, ch.calSourceDemand)("OFF") *>
          writeCadParam(ch.telltale, ch.calSourceMode)(CalSourceMode) *>
          writeChannel(ch.telltale, ch.calSourceDir)(CadDirective.START.pure[F]) *>
          VerifiedEpics.liftF(
            Temporal[F].sleep(OiwfsEpicsSystem.commandWaitTime).as(ApplyCommandResult.Completed)
          )

      override def deformableMirrorVoltageOn: VerifiedEpics[F, F, ApplyCommandResult] =
        writeChannel(ch.telltale, ch.dmVoltDir)(CadDirective.MARK.pure[F]) *>
          writeChannel(ch.telltale, ch.dmVoltDir)(CadDirective.START.pure[F]) *>
          VerifiedEpics.liftF(
            Temporal[F].sleep(OiwfsEpicsSystem.commandWaitTime).as(ApplyCommandResult.Completed)
          )

      private def moveNdFilter(
        cmd:      TaskControlCommand[F],
        params:   AltairChannels.NdFilterParamChannels[F],
        position: AltairNdFilter,
        timeout:  FiniteDuration
      ): VerifiedEpics[F, F, ApplyCommandResult] =
        cmd.post(
          timeout,
          writeCadParam(ch.telltale, params.position)(encodeNdFilter(position)) *>
            writeCadParam(ch.telltale, params.mode)(AssemblyMoveMode)
        )

      override def ngsNdFilter(
        position: AltairNdFilter,
        timeout:  FiniteDuration
      ): VerifiedEpics[F, F, ApplyCommandResult] =
        moveNdFilter(ngsNdFilt, ch.ngsNdFilterParams, position, timeout)

      override def lgsNdFilter(
        position: AltairNdFilter,
        timeout:  FiniteDuration
      ): VerifiedEpics[F, F, ApplyCommandResult] =
        moveNdFilter(lgsNdFilt, ch.lgsNdFilterParams, position, timeout)
    }
  }

  def build[F[_]: {Dispatcher, Temporal}](
    service: EpicsService[F],
    top:     NonEmptyString,
    sfoTop:  NonEmptyString
  ): Resource[F, AltairEpicsSystem[F]] = for {
    ch  <- AltairChannels.build(service, top, sfoTop)
    ul  <- TaskControlCommand.build(
             service,
             ch.telltale,
             s"${top.value}${AltairChannels.UseLwfsRecord}"
           )
    wi  <- TaskControlCommand.build(
             service,
             ch.telltale,
             s"${top.value}${AltairChannels.WfsInitRecord}"
           )
    ngs <- TaskControlCommand.build(
             service,
             ch.telltale,
             s"${top.value}${AltairChannels.NgsNdFilterRecord}"
           )
    lgs <- TaskControlCommand.build(
             service,
             ch.telltale,
             s"${top.value}${AltairChannels.LgsNdFilterRecord}"
           )
  } yield buildSystem(ch, ul, wi, ngs, lgs)

}
