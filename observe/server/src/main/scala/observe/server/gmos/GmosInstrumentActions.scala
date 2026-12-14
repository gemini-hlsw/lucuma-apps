// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.gmos

import cats.effect.Ref
import cats.effect.Temporal
import cats.syntax.all.*
import fs2.Stream
import lucuma.core.enums.StepGuideState
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import observe.model.NsSubexposure
import observe.model.dhs.*
import observe.model.enums.NodAndShuffleStage.*
import observe.model.enums.ObserveCommandResult
import observe.server.*
import observe.server.InstrumentActions.*
import observe.server.InstrumentHandler.ElapsedTime
import observe.server.ObserveActions.*
import observe.server.engine.ParallelActions
import observe.server.engine.Response
import observe.server.engine.Result
import observe.server.gmos.GmosController.Config.*
import observe.server.gmos.NSObserveCommand.*
import observe.server.gmos.NSPartial.*
import observe.server.tcs.*
import org.typelevel.log4cats.Logger

/**
 * Gmos needs different actions for N&S
 */
class GmosInstrumentActions[F[_]: {Temporal, Logger}, A <: GmosController.GmosSite](
  inst:       Gmos[F, A],
  controller: GmosController[F, A]
) extends InstrumentActions[F] {
  override def observationProgressStream(
    env: ObserveEnvironment[F]
  ): Stream[F, Result] =
    ObserveActions.observationProgressStream(env)

  // This tail is based on ObserveActions.observeTail
  // But it can understand how to process Partial observations
  // And can eventually return more than one result
  private def observeTail(
    fileId: ImageFileId,
    stepId: Step.Id,
    env:    ObserveEnvironment[F],
    nsCfg:  NsConfig.NodAndShuffle
  )(r: ObserveCommandResult): F[Result] =
    r match {
      case ObserveCommandResult.Success =>
        okTail(fileId, stopped = false, env)
          .as(Result.Partial(NSFinalObs)) // For normally completed observations send a partial
      case ObserveCommandResult.Stopped =>
        okTail(fileId, stopped = true, env)
      case ObserveCommandResult.Aborted =>
        abortTail(env.odb, env.obsId, stepId, fileId)
      case ObserveCommandResult.Paused  =>
        Result
          .Paused(
            ObserveContext(
              (_: TimeSpan) => resumeExposure(fileId, stepId, env, nsCfg),
              (_: ElapsedTime) => observationProgressStream(env),
              stopPausedObserve(fileId, stepId, env, nsCfg),
              abortPausedObserve(fileId, stepId, env, nsCfg),
              env.inst.calcObserveTime
            )
          )
          .pure[F]
          .widen

    }

  private def initialObserve(
    fileId:   ImageFileId,
    stepId:   Step.Id,
    env:      ObserveEnvironment[F],
    nsCfg:    NsConfig.NodAndShuffle,
    subExp:   NsSubexposure,
    nsObsCmd: Ref[F, Option[NSObserveCommand]]
  ): F[Result] =
    // Essentially the same as default observation but with a custom tail
    (for {
      result <- observePreamble(fileId, stepId, env)
      nsCmd  <- nsObsCmd.get
      ret    <- continueResult(fileId, stepId, env, nsCfg, subExp, nsCmd)(result)
    } yield ret).safeResult

  private def lastObserve(
    fileId: ImageFileId,
    stepId: Step.Id,
    env:    ObserveEnvironment[F],
    nsCfg:  NsConfig.NodAndShuffle
  ): F[Result] =
    // the last step completes the observations doing an observeTail
    (for {
      ret <- controller.resumePaused(inst.calcObserveTime)
      t   <- observeTail(fileId, stepId, env, nsCfg)(ret)
    } yield t).safeResult

  private def continueResult(
    fileId:   ImageFileId,
    stepId:   Step.Id,
    env:      ObserveEnvironment[F],
    nsCfg:    NsConfig.NodAndShuffle,
    subExp:   NsSubexposure,
    nsObsCmd: Option[NSObserveCommand]
  )(obsResult: ObserveCommandResult): F[Result] =
    (nsObsCmd, obsResult) match {
      case (Some(PauseImmediately), ObserveCommandResult.Paused) |
          (_, ObserveCommandResult.Success) | (_, ObserveCommandResult.Aborted) |
          (_, ObserveCommandResult.Stopped) =>
        observeTail(fileId, stepId, env, nsCfg)(obsResult)

      // Pause if this was the last subexposure of a cycle
      case (Some(PauseGracefully), ObserveCommandResult.Paused)
          if subExp.stageIndex.value === NsSequence.length - 1 =>
        observeTail(fileId, stepId, env, nsCfg)(obsResult)

      case (Some(StopImmediately), ObserveCommandResult.Paused) =>
        controller.stopPaused
          .flatMap(observeTail(fileId, stepId, env, nsCfg))

      // Stop if this was the last subexposure of a cycle
      case (Some(StopGracefully), ObserveCommandResult.Paused)
          if subExp.stageIndex.value === NsSequence.length - 1 =>
        // The detector is stopped first, so that an ODB failure cannot leave it paused.
        controller.stopPaused
          .flatTap: _ =>
            env.odb
              .stepStop(env.obsId, stepId)
              .void
              .handleErrorWith: e =>
                Logger[F].error(e)(s"Failed to tell the ODB of the stop of step $stepId")
          .flatMap(observeTail(fileId, stepId, env, nsCfg))

      case (Some(AbortImmediately), ObserveCommandResult.Paused) =>
        controller.abortPaused
          .flatMap(observeTail(fileId, stepId, env, nsCfg))

      // Abort if this was the last subexposure of a cycle
      case (Some(AbortGracefully), ObserveCommandResult.Paused)
          if subExp.stageIndex.value === NsSequence.length - 1 =>
        controller.abortPaused
          .flatMap(observeTail(fileId, stepId, env, nsCfg))

      // We reach here only if the result was Paused and no command made it stop/pause/abort
      case _ => Result.Partial(NSContinue).pure[F].widen[Result]

    }

  private def continueObserve(
    fileId:      ImageFileId,
    stepId:      Step.Id,
    env:         ObserveEnvironment[F],
    nsCfg:       NsConfig.NodAndShuffle,
    subExp:      NsSubexposure,
    nsObsCmdRef: Ref[F, Option[NSObserveCommand]]
  ): F[Result] = (
    for {
      r     <- controller.resumePaused(inst.calcObserveTime)
      nsCmd <- nsObsCmdRef.get
      x     <- continueResult(fileId, stepId, env, nsCfg, subExp, nsCmd)(r)
    } yield x
  ).safeResult

  /**
   * Stream of actions of one sub exposure
   */
  def oneSubExposure(
    fileId:    ImageFileId,
    stepId:    Step.Id,
    sub:       NsSubexposure,
    positions: Vector[NSPosition],
    env:       ObserveEnvironment[F],
    nsCfg:     NsConfig.NodAndShuffle,
    nsCmd:     Ref[F, Option[NSObserveCommand]]
  ): Stream[F, Result] = {
    val nsPositionO = positions.find(_.stage === sub.stage)
    // TCS Nod
    (env.getTcs, nsPositionO).mapN { case (tcs, nsPos) =>
      Stream.emit(Result.Partial(NSTCSNodStart(sub))) ++
        Stream.eval(
          tcs
            .nod(
              sub.stage,
              nsPos.offset.toInstrumentOffset,
              nsPos.guiding === StepGuideState.Enabled
            )
            .as(Result.Partial(NSTCSNodComplete(sub)))
            .widen[Result]
            .safeResult
        )
    }.orEmpty ++
      // Observes for each subexposure
      observationProgressStream(env)
        .mergeHaltR(
          Stream.emit(Result.Partial(NsSubexposureStart(sub))) ++
            (if (sub.firstSubexposure) {
               Stream.eval(initialObserve(fileId, stepId, env, nsCfg, sub, nsCmd))
             } else if (sub.lastSubexposure) {
               Stream.eval(lastObserve(fileId, stepId, env, nsCfg))
             } else {
               Stream.eval(continueObserve(fileId, stepId, env, nsCfg, sub, nsCmd))
             }) ++
            Stream.emit(Result.Partial(NsSubexposureEnd(sub)))
        )
        .handleErrorWith(catchObsErrors[F])
  }

  private def doObserve(
    fileId: ImageFileId,
    stepId: Step.Id,
    env:    ObserveEnvironment[F]
  ): Stream[F, Result] =
    inst.config.ns match {
      case NsConfig.NoNodAndShuffle                            =>
        Stream.empty
      case c @ NsConfig.NodAndShuffle(cycles, _, positions, _) =>
        val nsZero =
          NsSubexposure
            .subexposures(cycles.value)
            .headOption
            .getOrElse(NsSubexposure.Zero)
        val nsLast =
          NsSubexposure
            .subexposures(cycles.value)
            .lastOption
            .getOrElse(NsSubexposure.Zero)

        // Clean NS command Ref
        Stream.eval(inst.nsCmdRef.set(none)) *>
          // Initial notification of N&S Starting
          Stream.emit(Result.Partial(NSStart(nsZero))) ++
          // each subexposure actions
          NsSubexposure
            .subexposures(cycles.value)
            .map:
              oneSubExposure(fileId, stepId, _, positions, env, c, inst.nsCmdRef)
            .reduceOption(_ ++ _)
            .orEmpty ++
          Stream.emit(Result.Partial(NSComplete(nsLast))) ++
          Stream.emit(Result.OK(Response.Observed(fileId)))
    }

  def resumeExposure(
    fileId:   ImageFileId,
    stepId:   Step.Id,
    env:      ObserveEnvironment[F],
    nsConfig: NsConfig.NodAndShuffle
  ): Stream[F, Result] = {

    val nsLast =
      NsSubexposure
        .subexposures(nsConfig.cycles.value)
        .lastOption
        .getOrElse(NsSubexposure.Zero)

    Stream.eval(controller.nsCount).flatMap { cnt =>
      Stream.eval(inst.nsCmdRef.set(none)) *>
        NsSubexposure
          .subexposures(nsConfig.cycles.value)
          .map:
            oneSubExposure(fileId, stepId, _, nsConfig.positions, env, nsConfig, inst.nsCmdRef)
          .drop(cnt)
          .reduceOption(_ ++ _)
          .orEmpty ++
        Stream.emit(Result.Partial(NSComplete(nsLast))) ++
        Stream.emit(Result.OK(Response.Observed(fileId)))
    }
  }

  def stopPausedObserve(
    fileId: ImageFileId,
    stepId: Step.Id,
    env:    ObserveEnvironment[F],
    nsCfg:  NsConfig.NodAndShuffle
  ): Stream[F, Result] = Stream.eval(
    controller.stopPaused.flatMap(observeTail(fileId, stepId, env, nsCfg))
  )

  def abortPausedObserve(
    fileId: ImageFileId,
    stepId: Step.Id,
    env:    ObserveEnvironment[F],
    nsCfg:  NsConfig.NodAndShuffle
  ): Stream[F, Result] = Stream.eval(
    controller.abortPaused.flatMap(observeTail(fileId, stepId, env, nsCfg))
  )

  def launchObserve(
    stepId: Step.Id,
    env:    ObserveEnvironment[F]
  ): Stream[F, Result] =
    Stream
      .eval(FileIdProvider.fileId(env))
      .flatMap: fileId =>
        Stream.emit(Result.Partial(FileIdAllocated(fileId))) ++ doObserve(fileId, stepId, env)
      .handleErrorWith(catchObsErrors[F])

  override def observeActions(
    stepId: Step.Id,
    env:    ObserveEnvironment[F]
  ): List[ParallelActions[F]] =
    env.stepType match
      case StepKind.NodAndShuffle(i) if i === inst.subsystem =>
        defaultObserveActions(launchObserve(stepId, env))
      case StepKind.DarkOrBiasNS(i) if i === inst.subsystem  =>
        defaultObserveActions(launchObserve(stepId, env))

      case _ =>
        // Regular GMOS observations behave as any instrument
        defaultInstrumentActions[F].observeActions(stepId, env)

  def runInitialAction(stepType: StepKind): Boolean = true

}
