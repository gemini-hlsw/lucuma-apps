// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Sync
import cats.syntax.all.*
import giapi.client.GiapiClient
import giapi.client.commands.Configuration
import giapi.client.scorpio.ScorpioClient
import lucuma.core.util.TimeSpan
import observe.server.AbstractGiapiInstrumentController
import observe.server.GiapiInstrumentController
import observe.server.keywords.GdsClient
import org.typelevel.log4cats.Logger

trait ScorpioConfig:
  def configuration: Configuration
  def exposureTime: TimeSpan

trait ScorpioController[F[_]] extends GiapiInstrumentController[F, ScorpioConfig]:
  def gdsClient: GdsClient[F]

  def abort: F[Unit]

object ScorpioController:
  val Name: String = "Scorpio"

  def apply[F[_]: {Sync, Logger}](
    client: ScorpioClient[F],
    gds:    GdsClient[F]
  ): ScorpioController[F] =
    new AbstractGiapiInstrumentController[F, ScorpioConfig, ScorpioClient[F]](
      client,
      TimeSpan.unsafeFromMicroseconds(GiapiClient.DefaultCommandTimeout.toMicros)
    ) with ScorpioController[F]:
      override val gdsClient: GdsClient[F] = gds

      override val name: String = Name

      override def abort: F[Unit] = client.abort.void

      override def configuration(config: ScorpioConfig): F[Configuration] =
        config.configuration.pure[F]
