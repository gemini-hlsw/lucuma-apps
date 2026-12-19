// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.Parallel
import cats.effect.Async
import cats.effect.Ref
import cats.effect.syntax.all.*
import cats.syntax.all.*
import lucuma.core.enums.AltairMode
import lucuma.core.math.Angle
import lucuma.core.util.TimeSpan
import mouse.boolean.*
import navigate.epics.VerifiedEpics
import navigate.epics.VerifiedEpics.*
import navigate.epics.given
import navigate.model.AltairConfig
import navigate.model.AltairGuideConfig
import navigate.model.AltairGuideMode
import navigate.model.AltairGuideState
import navigate.model.RotatorAngle.toDoubleDegrees
import navigate.model.ShortcircuitTargetFilter
import navigate.server.ApplyCommandResult
import navigate.server.ConnectionTimeout
import navigate.server.acm.CarState
import navigate.server.acm.GeminiApplyCommand
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

/**
 * Operations on Altair, at the level the telescope controller needs them. The details of how Altair
 * is driven (which records are written, in which order, and what has to be checked first) stay
 * inside the implementation.
 *
 * The parts of the Altair configuration that go in the TCS slew or configuration command (the AO
 * flag, the AO guide star and the field lens) are not here: they have to be in the same TCS apply
 * as the target, so the TCS controller adds them itself.
 */
trait AltairController[F[_]] {

  /**
   * Set Altair up for the given configuration, in the order TCC does: natural or laser guide star
   * sensor, neutral density filter, beam splitter, and then the atmospheric dispersion corrector
   * and the control matrix, which go in a TCS apply. With `force` the sensor is set up again even
   * if it seems to be as needed. If there is no Altair configuration, it is remembered that Altair
   * is not in use.
   *
   * The TCS apply uses the positions the TCS calculated for the target, so it has to be called
   * after the targets have been applied.
   *
   * It does not wait for Altair to prepare the control matrix, see `awaitControlMatrix`.
   */
  def configure(altair: Option[AltairConfig]): F[Unit]

  /**
   * Wait until Altair has prepared the control matrix that `configure` asked for, and fail if it
   * could not, for example because the guide star is out of range. The TCS only forwards that
   * command, so its apply does not tell. It is separate from `configure` so that it can be called
   * at the very end of the operation, while Altair computes the matrix during the rest of it.
   * Nothing is done if Altair is not in use, or if it has not been configured since Navigate
   * started.
   */
  def awaitControlMatrix: F[Unit]

  /**
   * Make the AOWFS probe follow the guide star, or stop doing it.
   *
   * The probe must never be commanded in LGS with P1 (REL-4159), because the AOWFS has no target
   * there, so this fails in that mode. It also fails if Altair has not been configured since
   * Navigate started, because the mode is not known.
   */
  def follow(enable: Boolean): F[ApplyCommandResult]

  /**
   * Park Altair, as TCC does: stop following, wait for it to be idle, and tell the TCS to park it.
   * Only the natural guide star mode is supported for now.
   */
  def park: F[ApplyCommandResult]

  /**
   * Unpark Altair, as TCC does: turn on the voltage of the deformable mirror and open the entrance
   * and exit shutters. It does not depend on the Altair mode, and it can be called when Altair is
   * parked and has not been configured.
   */
  def unpark: F[ApplyCommandResult]

  /**
   * The Altair part of enabling the guide that has to be done before the M1 and M2 guide (the outer
   * loop): the OI blending and the sources for the laser modes, and then the wavefront sensors and
   * the AO loop (the inner one), as `startAltairWFS` does in TCC. Parameters that are not supported
   * yet are logged and ignored.
   *
   * In the natural guide star mode, the AO loop is closed or opened as `config` asks. To close it,
   * `stopGuiding` is run first, which must stop the wavefront sensors and turn off the M1 and M2
   * guide (the outer loop), as TCC does before it closes the AO loop. It is not run if the AO loop
   * is already closed. Before that the control matrix is prepared again, as TCC does, with the
   * magnitude of the exposure of the wavefront sensor, which is `config.aoExposure` or, if it is
   * not given, the one for the magnitude of the guide star. The mirror is flattened before the AO
   * loop is closed, and after it is opened.
   *
   * It fails if the Altair mode is not known, or if it needs the laser parameters and they are not
   * given.
   */
  def enableGuide(config: AltairGuideConfig, stopGuiding: F[Unit]): F[Unit]

  /**
   * The Altair part of disabling the guide, which has to be done after the M1 and M2 guide (the
   * outer loop) was turned off, as `disable` does in TCC: open the AO loop (the inner one, between
   * the Altair wavefront sensor and its deformable mirror), if it is closed, and flatten the
   * mirror. It does not depend on what Navigate remembers about the last configuration, because
   * Altair may have been left closed by a Navigate that was restarted, or by TCC. If the mode is
   * not known, Altair is read anyway, and if it cannot be read that is logged and ignored, so an
   * Altair that is not there (or not used) does not get in the way of a slew. If the mode is known
   * to use Altair, a failure to read it fails the call. Only the natural guide star mode is
   * supported when the mode is known to be a laser one, in which case it is logged that the AO loop
   * is left as it is.
   */
  def disableGuide: F[Unit]

  /**
   * The state of Altair that TCC shows in its guide picture and in its Altair panel. It is `None`,
   * without reading Altair, if the observation does not use it, which is when it was not configured
   * since Navigate started or it was configured without Altair. It fails if Altair is used and
   * cannot be read. SFO is only read with the laser, and if that fails it is taken as off.
   */
  def guideState: F[Option[AltairGuideState]]

  /**
   * The Altair part of enabling the guide that has to be done after the M1 and M2 guide (the outer
   * loop) was turned on: the STRAP (tip/tilt) and SFO (focus) corrections, which are subsystems
   * inside Altair that are used only with the laser star, as `startAltairLoops` does in TCC.
   * Parameters that are not supported yet are logged and ignored.
   */
  def startLgsCorrections(config: AltairGuideConfig): F[Unit]

  /**
   * Put the target filter back as the Altair configuration needs it, after a sky exposure disabled
   * it. Nothing is done if Altair is not in use, or if it has not been configured since Navigate
   * started and the mode is not known.
   */
  def restoreTargetFilter: F[Unit]

}

object AltairController {

  /** A request that Altair cannot, or must not, execute in its current situation. */
  final class AltairException(msg: String) extends GeminiApplyCommand.ApplyCommandException(msg)

  // Maximum time to wait for the changes between the natural and laser sensors, as in TCC
  private val UseLaserWfsTimeout = FiniteDuration(90, SECONDS)
  private val InitWfsTimeout     = FiniteDuration(20, SECONDS)
  private val NdFilterTimeout    = FiniteDuration(60, SECONDS)

  // Settings of the target filter that limit the speed of the offsets with Altair, as in TCC
  private val TargetFilterBandwidth   = 200.0
  private val TargetFilterGrabRadius  = 0.1
  private val TargetFilterMaxVelocity = 2.0

  /**
   * XY deadband of M2, in microns. TCC uses 100 only for the gaos configuration named `LGS+TTGS`
   * and 50 for everything else, including no AO. Navigate has no equivalent of that configuration.
   */
  private val M2Deadband = 50.0

  /**
   * Maximum time to wait for the control matrix. Seqexec uses 10 s, but it waits later, and the Tcl
   * code of TCC does not have a limit, so this one is only meant to catch a record that is stuck.
   */
  private val MatrixPrepTimeout = FiniteDuration(60, SECONDS)

  // How long, and how often, to check that the probe and Altair are idle when parking, as in TCC
  private val IdleTimeout       = FiniteDuration(10, SECONDS)
  private val IdleCheckInterval = FiniteDuration(200, MILLISECONDS)

  // How long to wait for the mirror to be flattened, and for the AO loop to change state, as in TCC
  private val FlattenTimeout = FiniteDuration(15, SECONDS)
  private val AoLoopTimeout  = FiniteDuration(20, SECONDS)

  /**
   * @param tcs
   *   the TCS, which is the one that executes the commands for the AOWFS probe
   * @param tcsTimeout
   *   time to wait for the TCS commands
   */
  def fromEpics[F[_]: {Async, Parallel, Logger}](
    sys:        AltairEpicsSystem[F],
    tcs:        TcsEpicsSystem[F],
    scs:        ScsEpicsSystem[F],
    tcsTimeout: FiniteDuration
  ): F[AltairController[F]] =
    (Ref.of[F, Option[AltairMode]](none), Ref.of[F, Option[Double]](none)).mapN {
      (modeRef, magnitudeRef) =>
        new AltairController[F] {

          /**
           * Altair is set up for natural or laser guide stars with the same checks that TCC does.
           * The sensor is changed only if it is not already as needed: that is the case if the
           * laser state is wrong, or if any of the LGS mechanisms are not as they should be in LGS
           * (the U stage and the zoom) or are not at rest in NGS.
           */
          private def selectWfs(laser: Boolean, force: Boolean): F[Unit] =
            (
              sys.status.usingLaserWfs,
              sys.status.uStageIn,
              sys.status.zoomTracking,
              sys.status.zoomBusy,
              sys.status.zoomInPosition
            ).tupled
              .verifiedRun(ConnectionTimeout)
              .flatMap { case (usingLaser, uStageIn, zoomTrack, zoomBusy, zoomInPos) =>
                val mustChange = force || (if (laser) {
                                             !usingLaser || !uStageIn || !zoomTrack || !zoomBusy ||
                                             !zoomInPos
                                           } else usingLaser || uStageIn || zoomBusy)
                (Logger[F].debug(s"Switching Altair to ${laser.fold("LGS", "NGS")}") *>
                  sys.commands
                    .useLaserWfs(laser, UseLaserWfsTimeout)
                    .verifiedRun(ConnectionTimeout) *>
                  sys.commands
                    .initWfs(laser, InitWfsTimeout)
                    .verifiedRun(ConnectionTimeout)).whenA(mustChange)
              }

          private def calibrationSourceOff: F[Unit] =
            sys.commands.calibrationSourceOff.verifiedRun(ConnectionTimeout).void

          private def setM2Deadband: F[Unit] =
            scs.setDeadband(M2Deadband).verifiedRun(ConnectionTimeout)

          private def flattenMirror: F[Unit] =
            tcs
              .startCommand(tcsTimeout)
              .aoConfigCommand
              .flatten
              .post
              .verifiedRun(ConnectionTimeout)
              .void

          /**
           * With NGS and LGS the target filter is enabled (its short circuit open) with these
           * settings, to limit the speed of the offsets. TCC does that in every Altair mode, but
           * the filter must not be enabled when P1 provides the tip/tilt, so there it is disabled.
           */
          private def setTargetFilter(mode: AltairMode): F[Unit] =
            (if (mode === AltairMode.LgsP1)
               tcs
                 .startCommand(tcsTimeout)
                 .targetFilter
                 .shortcircuit(ShortcircuitTargetFilter(true))
             else
               tcs
                 .startCommand(tcsTimeout)
                 .targetFilter
                 .bandwidth(TargetFilterBandwidth)
                 .targetFilter
                 .maxVelocity(TargetFilterMaxVelocity)
                 .targetFilter
                 .grabRadius(TargetFilterGrabRadius)
                 .targetFilter
                 .shortcircuit(ShortcircuitTargetFilter(false))).post
              .verifiedRun(ConnectionTimeout)
              .void

          override def restoreTargetFilter: F[Unit] =
            modeRef.get.flatMap(_.traverse_(setTargetFilter))

          private def selectNdFilter(altair: AltairConfig): F[Unit] =
            (if (altair.mode.usesLaser) sys.commands.lgsNdFilter(altair.ndFilter, NdFilterTimeout)
             else sys.commands.ngsNdFilter(altair.ndFilter, NdFilterTimeout))
              .verifiedRun(ConnectionTimeout)
              .void

          private def selectBeamSplitter(altair: AltairConfig): F[Unit] =
            sys.commands
              .beamSplitter(altair.beamSplitter)
              .verifiedRun(ConnectionTimeout)
              .void

          /** In LGS the position of the guide star is always zero, as in TCC. */
          private def guideStarPosition(
            altair: AltairConfig
          ): VerifiedEpics[F, F, (Double, Double)] =
            if (altair.mode.usesLaser) VerifiedEpics.pureF[F, F, (Double, Double)]((0.0, 0.0))
            else (tcs.status.aoDemandX, tcs.status.aoDemandY).tupled

          /**
           * The corrector and the control matrix use what the TCS calculated for the target: the
           * rotator position, the zenith distance, the wavelength and the position of the guide
           * star. In LGS the position of the guide star is always zero, as in TCC. The control
           * matrix is prepared in all modes, as TCC does.
           */
          private def applyTcsParameters(altair: AltairConfig): F[Unit] =
            (
              tcs.status.rotatorDemand,
              tcs.status.elevationDemand,
              tcs.status.sourceAWavelength,
              guideStarPosition(altair)
            ).tupled
              .verifiedRun(ConnectionTimeout)
              .flatMap { case (rotator, elevation, wavelength, (x, y)) =>
                Logger[F].info(
                  s"Altair control matrix inputs: guide star position ($x, $y) " +
                    s"(from drives:driveAOS VALC, VALB), seeing ${altair.seeing}, " +
                    s"magnitude ${altair.guideStarMagnitude}, wind speed ${altair.windSpeed}, " +
                    s"rotator ${rotator.toDoubleDegrees}, elevation ${elevation.toDoubleDegrees}"
                ) *>
                  tcs
                    .startCommand(tcsTimeout)
                    .aoConfigCommand
                    .deployAdc(altair.deployAdc)
                    .aoConfigCommand
                    .moveAdc(
                      Angle.fromDoubleDegrees(rotator.toDoubleDegrees),
                      Angle.Angle90 - elevation,
                      wavelength,
                      altair.adjustAdc
                    )
                    .aoConfigCommand
                    .prepareControlMatrix(
                      x,
                      y,
                      altair.seeing,
                      altair.guideStarMagnitude,
                      altair.windSpeed
                    )
                    .post
                    .verifiedRun(ConnectionTimeout)
                    .void
              }

          /**
           * The TCS applies the command to prepare the control matrix as soon as it forwards it,
           * but Altair can still reject it afterwards, and then only the state of its `prepareCm`
           * taskControl record tells. So it is checked when the caller asks for it, which is at the
           * end of its operation. A failed preparation is an error, and stays so until a later one
           * works.
           */
          private val checkControlMatrix: F[Unit] =
            Async[F]
              .tailRecM(())(_ =>
                sys.status.matrixPreparationState
                  .verifiedRun(ConnectionTimeout)
                  .flatMap {
                    case CarState.ERROR =>
                      sys.status.matrixPreparationMessage
                        .verifiedRun(ConnectionTimeout)
                        .flatMap(m =>
                          fail[Either[Unit, Unit]](
                            s"Altair failed to prepare the control matrix: $m"
                          )
                        )
                    case CarState.BUSY  => Async[F].sleep(IdleCheckInterval).as(().asLeft[Unit])
                    case _              => ().asRight[Unit].pure[F]
                  }
              )
              .timeoutTo(
                MatrixPrepTimeout,
                fail[Unit]("Timed out waiting for Altair to prepare the control matrix")
              )

          /**
           * Same order as TCC. The deadband of M2 is set even when Altair is not used. The mirror
           * is flattened, and the target filter set, after the rest was applied.
           */
          override def configure(altair: Option[AltairConfig]): F[Unit] =
            setM2Deadband *>
              altair.fold(modeRef.set(none) *> magnitudeRef.set(none)) { a =>
                selectWfs(a.mode.usesLaser, a.force) *> calibrationSourceOff *> selectNdFilter(a) *>
                  selectBeamSplitter(a) *> applyTcsParameters(
                    a
                  ) *> flattenMirror *> setTargetFilter(a.mode) *>
                  modeRef.set(a.mode.some) *> magnitudeRef.set(a.guideStarMagnitude.some)
              }

          override def awaitControlMatrix: F[Unit] =
            modeRef.get.flatMap(_.traverse_(_ => checkControlMatrix))

          private def notImplemented(what: String): F[Unit] =
            Logger[F].warn(s"Altair guide: $what is not implemented yet, so it is ignored")

          /**
           * The guide parameters are for one Altair mode, which must be the one that was
           * configured.
           */
          private def checkMode(config: AltairGuideConfig): F[Unit] =
            currentMode.flatMap { mode =>
              fail[Unit](
                s"The Altair guide parameters are for the mode ${config.mode.altairMode}, " +
                  s"but Altair is configured in the mode $mode"
              ).unlessA(config.mode.altairMode === mode)
            }

          private val waitForFlatten: F[Unit] =
            waitWhileBusy("Altair to flatten the mirror",
                          sys.status.flattenBusy.verifiedRun(ConnectionTimeout),
                          FlattenTimeout
            )

          private def tcsCorrect(enable: Boolean): F[Unit] =
            tcs
              .startCommand(tcsTimeout)
              .aoConfigCommand
              .correct(enable)
              .post
              .verifiedRun(ConnectionTimeout)
              .void

          private def waitForAoLoop(closed: Boolean): F[Unit] =
            waitWhileBusy(
              s"the AO loop to be ${closed.fold("closed", "opened")}",
              sys.status.aoLoopRunning.verifiedRun(ConnectionTimeout).map(_ =!= closed),
              AoLoopTimeout
            )

          private val aoLoopClosed: F[Boolean] =
            sys.status.aoLoopRunning.verifiedRun(ConnectionTimeout)

          /**
           * As TCC does: the control matrix is prepared again, with the magnitude that goes with
           * the exposure of the wavefront sensor, and Altair is waited for. The rest of its
           * parameters are the ones that `configure` set. Then the wavefront sensors are stopped
           * and the M1 and M2 guide (the outer loop) is turned off, the mirror is flattened, and
           * only then the AO loop is closed.
           */
          private def closeAoLoop(exposure: TimeSpan, stopGuiding: F[Unit]): F[Unit] =
            prepareControlMatrix(exposure) *> checkControlMatrix *> stopGuiding *>
              flattenMirror *> waitForFlatten *> tcsCorrect(true) *> waitForAoLoop(true)

          private def prepareControlMatrix(exposure: TimeSpan): F[Unit] = {
            val magnitude = AltairGuideDefaults.aoMagnitude(exposure)
            Logger[F].info(
              s"Altair control matrix inputs: magnitude $magnitude, for a wavefront sensor " +
                s"exposure of ${exposure.toMicroseconds / 1000} ms"
            ) *>
              tcs
                .startCommand(tcsTimeout)
                .aoConfigCommand
                .prepareControlMatrixMagnitude(magnitude)
                .post
                .verifiedRun(ConnectionTimeout)
                .void
          }

          private val openAoLoop: F[Unit] =
            tcsCorrect(false) *> waitForAoLoop(false) *> flattenMirror

          override def enableGuide(config: AltairGuideConfig, stopGuiding: F[Unit]): F[Unit] =
            checkMode(config) *> guideStarMagnitude.flatMap { magnitude =>
              // What the client leaves out is derived from the magnitude of the guide star
              val modeParameters = config.mode match {
                case AltairGuideMode.Ngs(oiBlend)   =>
                  notImplemented("the OI blending").whenA(oiBlend) *>
                    aoLoopClosed.flatMap { closed =>
                      val exposure =
                        config.aoExposure.getOrElse(AltairGuideDefaults.aoExposure(magnitude))
                      if (config.correct) closeAoLoop(exposure, stopGuiding).unlessA(closed)
                      else openAoLoop.whenA(closed)
                    }
                case AltairGuideMode.Lgs(ttgs, sfo) =>
                  ttgs.traverse_ { t =>
                    val m = t.magnitude.getOrElse(AltairGuideDefaults.ttgsMagnitude(magnitude))
                    notImplemented(
                      s"the STRAP configuration (magnitude $m, " +
                        s"exposure ${AltairGuideDefaults.ttgsExposure(m)})"
                    )
                  } *>
                    sfo.traverse_ { s =>
                      val e = s.exposure.getOrElse(AltairGuideDefaults.sfoExposure(magnitude))
                      notImplemented(s"the SFO configuration (exposure $e)")
                    } *>
                    notImplemented(
                      s"the ${config.correct.fold("closing", "opening")} of the AO loop"
                    )
                case AltairGuideMode.LgsP1(p1)      =>
                  notImplemented("the use of PWFS1 as tip/tilt and focus source").whenA(p1) *>
                    notImplemented(
                      s"the ${config.correct.fold("closing", "opening")} of the AO loop"
                    )
              }

              modeParameters
            }

          override def guideState: F[Option[AltairGuideState]] =
            modeRef.get.flatMap(_.traverse(_ => readGuideState))

          private val readGuideState: F[AltairGuideState] =
            (
              sys.status.aoLoopRunning,
              sys.status.aoLoopSettled,
              sys.status.usingLaserWfs,
              sys.status.strapOn,
              sys.status.strapLoopClosed,
              sys.status.sfoLoopClosed,
              sys.status.oiBlend,
              sys.status.lgsP1Source,
              sys.status.lgsOiSource
            ).mapN { (loop, settled, laser, strap, strapLoop, sfoLoop, oi, p1, loi) =>
              (
                laser,
                (sfo: Boolean) =>
                  AltairGuideState(loop,
                                   settled,
                                   laser,
                                   strap,
                                   sfo,
                                   strapLoop,
                                   sfoLoop,
                                   oi,
                                   p1,
                                   loi
                  )
              )
            }.verifiedRun(ConnectionTimeout)
              .flatMap { (laser, state) =>
                sfoOn(laser).map(state)
              }

          /** SFO is only used with the laser, and its status is not always reachable */
          private def sfoOn(laser: Boolean): F[Boolean] =
            if (laser)
              sys.status.sfoOn
                .verifiedRun(ConnectionTimeout)
                .handleErrorWith(e =>
                  Logger[F].warn(e)("Cannot read if SFO is integrating, so it is taken as off") *>
                    false.pure[F]
                )
            else false.pure[F]

          override def disableGuide: F[Unit] = {
            val open = aoLoopClosed.flatMap(openAoLoop.whenA)
            modeRef.get.flatMap {
              case None => // Altair may have been left closed by a previous Navigate or by TCC, or may not be there at all
                open.handleErrorWith(e =>
                  Logger[F].warn(e)("Altair guide: cannot check or open the AO loop, ignored")
                )
              case _    => open
            }
          }

          override def startLgsCorrections(config: AltairGuideConfig): F[Unit] =
            checkMode(config) *> {
              config.mode match {
                case AltairGuideMode.Lgs(ttgs, sfo) =>
                  ttgs.traverse_(_ => notImplemented("closing the STRAP correction")) *>
                    sfo.traverse_(_ => notImplemented("closing the SFO correction"))
                case _                              => ().pure[F]
              }
            }

          private def fail[A](msg: String): F[A] = new AltairException(msg).raiseError[F, A]

          private def guideStarMagnitude: F[Double] =
            magnitudeRef.get.flatMap(
              _.fold(
                fail[Double](
                  "Altair has not been configured since Navigate started, so its guide star " +
                    "magnitude is not known"
                )
              )(_.pure[F])
            )

          private def currentMode: F[AltairMode] =
            modeRef.get.flatMap(
              _.fold(
                fail[AltairMode](
                  "Altair has not been configured since Navigate started, so its mode is not known"
                )
              )(_.pure[F])
            )

          /**
           * Commanding the AOWFS probe in LGS with P1 made the Altair stage hit its limit and
           * damaged the hardware (REL-4159), because there is no AOWFS target in that mode. Seqexec
           * does not command it in either direction in that mode, so neither does Navigate.
           */
          private def followAllowed(mode: AltairMode): Boolean = mode =!= AltairMode.LgsP1

          private def tcsFollow(enable: Boolean): F[ApplyCommandResult] =
            tcs
              .startCommand(tcsTimeout)
              .aoProbeCommands
              .follow(enable)
              .post
              .verifiedRun(ConnectionTimeout)

          override def follow(enable: Boolean): F[ApplyCommandResult] =
            currentMode.flatMap { mode =>
              if (followAllowed(mode)) tcsFollow(enable)
              else fail(s"The AOWFS probe cannot be commanded in Altair mode $mode")
            }

          /** Wait, as long as TCC does, while `busy` is true. */
          private def waitWhileBusy(
            what:    String,
            busy:    F[Boolean],
            timeout: FiniteDuration = IdleTimeout
          ): F[Unit] =
            Async[F]
              .tailRecM(())(_ =>
                busy.flatMap(
                  _.fold(Async[F].sleep(IdleCheckInterval).as(().asLeft[Unit]),
                         ().asRight[Unit].pure[F]
                  )
                )
              )
              .timeoutTo(timeout, fail[Unit](s"Timed out waiting for $what"))

          private val waitForProbeToStop: F[Unit] =
            waitWhileBusy("Altair to stop following",
                          sys.status.wfsPositionBusy.verifiedRun(ConnectionTimeout)
            )

          private val waitForAltairIdle: F[Unit] =
            waitWhileBusy("Altair to go idle", sys.status.busy.verifiedRun(ConnectionTimeout))

          private val tcsPark: F[ApplyCommandResult] =
            tcs
              .startCommand(tcsTimeout)
              .aoProbeCommands
              .park
              .post
              .verifiedRun(ConnectionTimeout)

          override def park: F[ApplyCommandResult] =
            currentMode.flatMap {
              case AltairMode.Ngs =>
                // TCC repeats the follow command because "the first attempt often fails"
                tcsFollow(false) *> waitForProbeToStop *>
                  tcsFollow(false) *> waitForProbeToStop *>
                  waitForAltairIdle *>
                  tcsPark
              case mode           =>
                fail(s"Parking Altair is not supported yet in mode $mode")
            }

          override def unpark: F[ApplyCommandResult] =
            sys.commands.deformableMirrorVoltageOn.verifiedRun(ConnectionTimeout) *>
              tcs
                .startCommand(tcsTimeout)
                .aoConfigCommand
                .openShutters
                .post
                .verifiedRun(ConnectionTimeout)
        }
    }

}
