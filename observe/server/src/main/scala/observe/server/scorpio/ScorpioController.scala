// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Sync
import cats.syntax.all.*
import giapi.client.GiapiClient
import giapi.client.commands.Configuration
import giapi.client.scorpio.ScorpioClient
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.util.TimeSpan
import observe.server.AbstractGiapiInstrumentController
import observe.server.GiapiInstrumentController
import observe.server.keywords.GdsClient
import observe.server.toDuration
import org.typelevel.log4cats.Logger

import scala.annotation.unused

trait ScorpioConfig:
  def configuration: Configuration
  def exposureTime: TimeSpan

object ScorpioConfig:
  // The GIAPI keys of Scorpio are not defined yet
  def giapiConfiguration(@unused d: ScorpioDynamicConfig): Configuration = Configuration.Zero

  def apply(d: ScorpioDynamicConfig): ScorpioConfig =
    new ScorpioConfig:
      override val configuration: Configuration = giapiConfiguration(d)
      override val exposureTime: TimeSpan       = d.totalExposureTime

trait ScorpioController[F[_]] extends GiapiInstrumentController[F, ScorpioConfig]:
  def gdsClient: GdsClient[F]

  def abort: F[Unit]

object ScorpioController:
  val Name: String = "Scorpio"

  def apply[F[_]: {Sync, Logger}](
    client: ScorpioClient[F],
    gds:    GdsClient[F]
  ): ScorpioController[F] =
    val configureTimeout: TimeSpan =
      TimeSpan.unsafeFromMicroseconds(GiapiClient.DefaultCommandTimeout.toMicros)

    new AbstractGiapiInstrumentController[F, ScorpioConfig, ScorpioClient[F]](
      client,
      configureTimeout
    ) with ScorpioController[F]:
      override val gdsClient: GdsClient[F] = gds

      override val name: String = Name

      override def abort: F[Unit] = client.abort.void

      override def configuration(config: ScorpioConfig): F[Configuration] =
        config.configuration.pure[F]

      // Unlike the base controller, an empty configuration is still sent to the instrument
      override def applyConfig(config: ScorpioConfig): F[Unit] =
        client
          .genericApply(config.configuration, configureTimeout.toDuration)
          .void
          .adaptError(adaptGiapiError)
