// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.Applicative
import cats.effect.Resource
import cats.syntax.all.*
import fs2.Stream
import giapi.client.ObsEvent
import lucuma.core.util.TimeSpan
import observe.model.dhs.ImageFileId
import observe.server.keywords.GdsClient
import observe.server.overrideLogMessage
import org.typelevel.log4cats.Logger

class ScorpioControllerDisabled[F[_]: {Logger, Applicative}] extends ScorpioController[F]:
  private val name = ScorpioController.Name

  override def gdsClient: GdsClient[F] = GdsClient.loggingClient(name)

  override def obsEvents: Resource[F, Stream[F, ObsEvent]] = Resource.pure(Stream.empty)

  override def channelStatus: Stream[F, ChannelStatus] = Stream.empty

  override def applyConfig(config: ScorpioConfig): F[Unit] = overrideLogMessage(name, "applyConfig")

  override def observe(fileId: ImageFileId, expTime: TimeSpan): F[ImageFileId] =
    overrideLogMessage(name, s"observe $fileId").as(fileId)

  override def endObserve: F[Unit] = overrideLogMessage(name, "endObserve")

  override def abort: F[Unit] = overrideLogMessage(name, "abort")
