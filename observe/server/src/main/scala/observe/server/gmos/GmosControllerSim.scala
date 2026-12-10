// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.gmos

import cats.Show
import cats.effect.Async
import cats.effect.Ref
import cats.effect.Temporal
import cats.syntax.all.*
import fs2.Stream
import lucuma.core.util.TimeSpan
import monocle.Focus
import monocle.Optional
import monocle.std.option.some
import monocle.syntax.all.*
import observe.model.GmosParameters.NsCycles
import observe.model.GmosParameters.NsStageIndex
import observe.model.NsSubexposure
import observe.model.ObserveStage
import observe.model.dhs.ImageFileId
import observe.model.enums.NodAndShuffleStage.*
import observe.model.enums.ObserveCommandResult
import observe.server.InstrumentControllerSim
import observe.server.InstrumentHandler.ElapsedTime
import observe.server.ObsProgress
import observe.server.Progress
import observe.server.ProgressUtil.countdown
import observe.server.RemainingTime
import observe.server.gmos.GmosController.Config.NsConfig
import observe.server.gmos.GmosController.GmosConfig
import org.typelevel.log4cats.Logger

/**
 * Keep track of the current execution state
 */
/**
 * @param exposureCount
 *   the index of the sub-exposure being taken
 * @param completed
 *   how many sub-exposures finished, as the detector controller counts them in `AExpCount` and
 *   `BExpCount` ("Completed A/B Nod counts this step")
 */
final case class NsCurrent(
  fileId:        ImageFileId,
  totalCycles:   Int,
  exposureCount: Int,
  expTime:       TimeSpan,
  completed:     Int = 0
) {
  def lastSubexposure: Boolean =
    (exposureCount + 1) === totalCycles * NsSequence.length

  def firstSubexposure: Boolean = exposureCount === 0

  val cycle: Int = exposureCount / NsSequence.length

  val stageIndex: Int = exposureCount % NsSequence.length
}

object NsCurrent {
  given Show[NsCurrent] = Show.show { a =>
    s"NS State: file=${a.fileId}, cycle=${a.cycle + 1}, stage=${NsSequence.toList
        .lift(a.exposureCount % NsSequence.length)
        .getOrElse("Unknown")}/${(a.exposureCount % NsSequence.length) + 1}, subexposure=${a.exposureCount + 1}, expTime=${a.expTime}"
  }
}

/**
 * Used to keep the internal state of NS
 */
final case class NsObsState(config: NsConfig, current: Option[NsCurrent])

object NsObsState {
  def fromConfig(c: NsConfig): NsObsState =
    NsObsState(c, None)

  val Zero: NsObsState = NsObsState(NsConfig.NoNodAndShuffle, None)

  val fileId: Optional[NsObsState, ImageFileId] =
    Focus[NsObsState](_.current).andThen(some[NsCurrent]).andThen(Focus[NsCurrent](_.fileId))

  val exposureCount: Optional[NsObsState, Int] =
    Focus[NsObsState](_.current).andThen(some[NsCurrent]).andThen(Focus[NsCurrent](_.exposureCount))

  val completed: Optional[NsObsState, Int] =
    Focus[NsObsState](_.current).andThen(some[NsCurrent]).andThen(Focus[NsCurrent](_.completed))

  val expTime: Optional[NsObsState, TimeSpan] =
    Focus[NsObsState](_.current).andThen(some[NsCurrent]).andThen(Focus[NsCurrent](_.expTime))

}

object GmosControllerSim {
  def apply[F[_]: Temporal, T <: GmosController.GmosSite](
    sim:      InstrumentControllerSim[F],
    nsConfig: Ref[F, NsObsState]
  ): GmosController[F, T] =
    new GmosController[F, T] {
      override def observe(
        fileId:  ImageFileId,
        expTime: TimeSpan
      ): F[ObserveCommandResult] =
        nsConfig.modify {
          case s @ NsObsState(NsConfig.NoNodAndShuffle, _)                =>
            (s, s)
          case s @ NsObsState(NsConfig.NodAndShuffle(cycles, _, _, _), _) =>
            // Initialize the current state
            val update = s
              .focus(_.current)
              .replace(NsCurrent(fileId, cycles.value, 0, expTime).some)

            (update, update)
        } >>= {
          case NsObsState(NsConfig.NodAndShuffle(_, _, _, _), Some(curr)) =>
            sim.log(s"Simulate Gmos N&S observation ${curr.show}") *>
              // Initial N&S obs
              subexposure(fileId, expTime).as(ObserveCommandResult.Paused)
          case NsObsState(_, _)                                           =>
            sim.observe(fileId, expTime) // Regular observation
        }

      // A sub-exposure that runs to its end counts as completed; one interrupted does not.
      private def subexposure(fileId: ImageFileId, expTime: TimeSpan): F[ObserveCommandResult] =
        sim
          .observe(fileId, expTime)
          .flatTap: result =>
            nsConfig
              .update(NsObsState.completed.modify(_ + 1))
              .whenA(result === ObserveCommandResult.Success)

      override def applyConfig(config: GmosConfig[T]): F[Unit] =
        nsConfig.set(NsObsState.fromConfig(config.ns)) *> // Keep the state of NS Config
          sim.applyConfig(config)

      override def stopExposure: F[Unit] = sim.stopExposure

      override def abortExposure: F[Unit] = sim.abortExposure

      override def endObserve: F[Unit] = sim.endObserve

      override def pauseExposure: F[Unit] = sim.pauseExposure

      override def resumePaused(expTime: TimeSpan): F[ObserveCommandResult] =
        nsConfig.modify {
          case s @ NsObsState(NsConfig.NodAndShuffle(_, _, _, _), Some(curr))
              if !curr.lastSubexposure =>
            // Goes on with the first sub-exposure that did not finish: the next one, or the same
            // again after an immediate pause.
            val upd = NsObsState.exposureCount.replace(curr.completed)

            (upd(s), upd(s))
          case s =>
            (s, s)
        } >>= {
          case NsObsState(NsConfig.NodAndShuffle(_, _, _, _), Some(curr))
              if !curr.lastSubexposure =>
            sim.log(s"Next Nod ${curr.show}") *>
              subexposure(curr.fileId, expTime).as(ObserveCommandResult.Paused)
          case NsObsState(NsConfig.NodAndShuffle(_, _, _, _), Some(curr)) if curr.lastSubexposure =>
            sim.log(s"Final Nod ${curr.show}") *>
              subexposure(curr.fileId, expTime)
          case _                                                                                  =>
            // Regular observation
            sim.resumePaused
        }

      override def stopPaused: F[ObserveCommandResult] = sim.stopPaused

      override def abortPaused: F[ObserveCommandResult] = sim.abortPaused

      private def classicObserveProgress(
        total:   TimeSpan,
        elapsed: ElapsedTime
      ): Stream[F, Progress] = sim.observeCountdown(total, elapsed)

      /**
       * The progress of a sub-exposure, as the detector controller reports it: of the nod under way
       * at each report, which it reads from its counters, from the first nod on.
       */
      private def nsObserveProgress(
        total:   TimeSpan,
        elapsed: ElapsedTime,
        cycles:  Int
      ): Stream[F, Progress] =
        val completed: F[Int]     = nsConfig.get.map(_.current.foldMap(_.completed))
        val now: F[NsSubexposure] =
          nsConfig.get.map: state =>
            state.current
              .flatMap: curr =>
                NsSubexposure(
                  NsCycles(curr.totalCycles),
                  NsCycles(curr.cycle),
                  NsStageIndex(curr.stageIndex)
                )
              .orElse(NsSubexposure(NsCycles(cycles), NsCycles(0), NsStageIndex(0)))
              .getOrElse(NsSubexposure.Zero)
        val subexposures: Int     = cycles * NsSequence.length
        Stream
          .eval(completed)
          .flatMap: done =>
            if done === 0 then
              Stream.emit(ObsProgress(total, RemainingTime(total), ObserveStage.Preparing))
                ++ countdown[F](total, elapsed.value)
            else
              Stream.empty
                ++ countdown[F](total, elapsed.value)
                ++ Stream
                  .eval(completed)
                  .flatMap: done =>
                    if done + 1 === subexposures then
                      Stream.emit(
                        ObsProgress(total, RemainingTime(TimeSpan.Zero), ObserveStage.ReadingOut)
                      )
                    else Stream.empty
          .evalMap(p => now.map(p.toNSProgress))

      override def observeProgress(
        total:   TimeSpan,
        elapsed: ElapsedTime
      ): Stream[F, Progress] =
        Stream.eval(nsConfig.get).flatMap {
          // N&S as soon as the controller is set up for it, as it reports from its N&S state.
          case NsObsState(NsConfig.NodAndShuffle(cycles, _, _, _), _) =>
            nsObserveProgress(total, elapsed, cycles.value)
          case _                                                      => classicObserveProgress(total, elapsed)
        }

      // As the controller reports it: the sub-exposures completed at A and at B.
      override def nsCount: F[Int] = nsConfig.get.map(_.current.foldMap(_.completed))
    }

  def south[F[_]: {Async, Logger}]: F[GmosController[F, GmosController.GmosSite.South.type]] =
    (Ref.of(NsObsState.Zero), InstrumentControllerSim[F](s"GMOS South")).mapN { (nsConfig, sim) =>
      GmosControllerSim[F, GmosController.GmosSite.South.type](sim, nsConfig)
    }

  def north[F[_]: {Async, Logger}]: F[GmosController[F, GmosController.GmosSite.North.type]] =
    (Ref.of(NsObsState.Zero), InstrumentControllerSim[F](s"GMOS North")).mapN { (nsConfig, sim) =>
      GmosControllerSim[F, GmosController.GmosSite.North.type](sim, nsConfig)
    }
}
