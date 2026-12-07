// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Sync
import cats.syntax.all.*
import giapi.client.GiapiClient
import giapi.client.GiapiConfig
import giapi.client.commands.Configuration
import giapi.client.scorpio.ScorpioClient
import lucuma.core.math.Angle
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.util.TimeSpan
import observe.server.AbstractGiapiInstrumentController
import observe.server.GiapiInstrumentController
import observe.server.keywords.GdsClient
import org.typelevel.log4cats.Logger

import scala.math.BigDecimal.RoundingMode

trait ScorpioConfig:
  def configuration: Configuration
  def exposureTime: TimeSpan

object ScorpioConfig:
  private given GiapiConfig[Boolean] = _.toString

  private def item[A: GiapiConfig](i: ScorpioApplyItem, value: A): Configuration =
    Configuration.single(i.applyItem, value)

  private def slitName(width: Angle): String =
    Angle.signedDecimalArcseconds.get(width).setScale(2, RoundingMode.HALF_UP).toString

  def giapiConfiguration(d: ScorpioDynamicConfig): Configuration =
    d.fpu match
      case ScorpioFpuMask.LongSlit(fpu) =>
        item(ScorpioApplyItem.ArrayEnabled, true) |+|
          item(ScorpioApplyItem.SlitArray, slitName(fpu.slitWidth))
      case ScorpioFpuMask.Imaging       => item(ScorpioApplyItem.ArrayEnabled, false)
      // shortcut: the cold block item is not wired, the focal plane stays open. Send it once known
      case ScorpioFpuMask.ColdBlock     => item(ScorpioApplyItem.ArrayEnabled, false)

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
