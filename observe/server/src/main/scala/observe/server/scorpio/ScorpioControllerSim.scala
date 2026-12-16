// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Async
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.std.MapRef
import cats.syntax.all.*
import fs2.Stream
import giapi.client.ObsEvent
import lucuma.core.util.TimeSpan
import observe.model.dhs.ImageFileId
import observe.server.InstrumentControllerSim
import observe.server.keywords.GdsClient
import observe.server.keywords.KeywordBag
import org.typelevel.log4cats.Logger

import java.time.temporal.ChronoUnit

final case class ScorpioControllerSim[F[_]: {Async, Logger}] private (
  sim:         InstrumentControllerSim[F],
  configRef:   Ref[F, Option[ScorpioConfig]],
  accumulator: MapRef[F, ImageFileId, Option[KeywordBag]]
) extends ScorpioController[F]:

  override def gdsClient: GdsClient[F] =
    GdsClient.simulatedClient(ScorpioController.Name, accumulator)

  override def obsEvents: Resource[F, Stream[F, ObsEvent]] = Resource.pure(Stream.empty)

  override def applyConfig(config: ScorpioConfig): F[Unit] =
    configRef.set(config.some) *> sim.applyConfig(config.configuration.toString)

  override def observe(fileId: ImageFileId, expTime: TimeSpan): F[ImageFileId] =
    configRef.get.flatMap: cfg =>
      sim.observe(fileId, cfg.map(_.exposureTime).getOrElse(expTime)).as(fileId)

  override def endObserve: F[Unit] = sim.endObserve

  override def abort: F[Unit] = sim.abortExposure

object ScorpioControllerSim:
  def apply[F[_]: {Async, Logger}]: F[ScorpioController[F]] =
    for
      cfgRef <- Ref.of[F, Option[ScorpioConfig]](none)
      accRef <- MapRef.apply[F, ImageFileId, KeywordBag]
    yield ScorpioControllerSim(
      InstrumentControllerSim.unsafeWithTimes(
        ScorpioController.Name,
        TimeSpan.Zero,
        TimeSpan.unsafeFromDuration(1500, ChronoUnit.MILLIS),
        TimeSpan.unsafeFromDuration(5, ChronoUnit.SECONDS)
      ),
      cfgRef,
      accRef
    )
