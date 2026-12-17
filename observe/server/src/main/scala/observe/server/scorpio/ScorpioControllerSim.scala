// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Async
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.implicits.parallelForGenSpawn
import cats.effect.std.MapRef
import cats.effect.syntax.all.*
import cats.syntax.all.*
import edu.gemini.aspen.giapi.data.ObservationEvent
import fs2.Stream
import fs2.concurrent.Topic
import giapi.client.ObsEvent
import lucuma.core.util.TimeSpan
import observe.model.dhs.ImageFileId
import observe.model.enums.ObserveCommandResult
import observe.server.InstrumentControllerSim
import observe.server.keywords.GdsClient
import observe.server.keywords.KeywordBag
import org.typelevel.log4cats.Logger

import java.time.temporal.ChronoUnit
import scala.concurrent.duration.*

final case class ScorpioControllerSim[F[_]: {Async, Logger}] private (
  sim:         InstrumentControllerSim[F],
  configRef:   Ref[F, Option[ScorpioConfig]],
  accumulator: MapRef[F, ImageFileId, Option[KeywordBag]],
  events:      Topic[F, ObsEvent],
  status:      Topic[F, ChannelStatus]
) extends ScorpioController[F]:

  override def gdsClient: GdsClient[F] =
    GdsClient.simulatedClient(ScorpioController.Name, accumulator)

  override def obsEvents: Resource[F, Stream[F, ObsEvent]] = events.subscribeAwait(1024)

  override def channelStatus: Stream[F, ChannelStatus] = status.subscribe(1024)

  override def applyConfig(config: ScorpioConfig): F[Unit] =
    configRef.set(config.some) *> sim.applyConfig(config.configuration.toString)

  // Each planned channel writes its files one after the other, numbered across the channels
  private def files(label: ImageFileId, config: ScorpioConfig): F[Unit] =
    Ref
      .of[F, Int](0)
      .flatMap: counter =>
        config.channels.toList.parTraverse_ : (c, v) =>
          List
            .fill(v.exposureCount.value)(())
            .traverse_ : _ =>
              counter
                .updateAndGet(_ + 1)
                .flatMap: n =>
                  val file                      = f"${label.value}_$n%03d"
                  def send(e: ObservationEvent) =
                    events.publish1(ObsEvent(e, file, label.value)).void
                  status.publish1(ChannelStatus.FileName(c, file)) *>
                    send(ObservationEvent.OBS_PREP) *>
                    send(ObservationEvent.OBS_START_ACQ) *>
                    Async[F].sleep(v.exposureTime.toMicroseconds.micros) *>
                    send(ObservationEvent.OBS_END_ACQ) *>
                    send(ObservationEvent.OBS_START_DSET_WRITE) *>
                    send(ObservationEvent.OBS_END_DSET_WRITE)

  // An observe that ends early, as when aborted, stops the files; otherwise it waits for them
  override def observe(fileId: ImageFileId, expTime: TimeSpan): F[ImageFileId] =
    configRef.get.flatMap: cfg =>
      cfg
        .traverse_(files(fileId, _))
        .background
        .use: written =>
          sim
            .observe(fileId, cfg.map(_.exposureTime).getOrElse(expTime))
            .flatTap(r => written.void.whenA(r === ObserveCommandResult.Success))
        .as(fileId)

  override def endObserve: F[Unit] = sim.endObserve

  override def abort: F[Unit] = sim.abortExposure

object ScorpioControllerSim:
  def apply[F[_]: {Async, Logger}]: F[ScorpioController[F]] =
    for
      cfgRef <- Ref.of[F, Option[ScorpioConfig]](none)
      accRef <- MapRef.apply[F, ImageFileId, KeywordBag]
      events <- Topic[F, ObsEvent]
      status <- Topic[F, ChannelStatus]
    yield ScorpioControllerSim(
      InstrumentControllerSim.unsafeWithTimes(
        ScorpioController.Name,
        TimeSpan.Zero,
        TimeSpan.unsafeFromDuration(1500, ChronoUnit.MILLIS),
        TimeSpan.unsafeFromDuration(5, ChronoUnit.SECONDS)
      ),
      cfgRef,
      accRef,
      events,
      status
    )
