// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Sync
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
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
import observe.server.ObserveFailure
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

  def giapiConfiguration(
    d:       ScorpioDynamicConfig,
    repeats: Option[PosInt]
  ): Either[ObserveFailure, Configuration] =
    d.fpu match
      case ScorpioFpuMask.LongSlit(fpu) =>
        repeats
          .toRight(ObserveFailure.Unexpected("Scorpio long slit step without repeats"))
          .map: n =>
            item(ScorpioApplyItem.ArrayEnabled, true) |+|
              item(ScorpioApplyItem.SlitArray, slitName(fpu.slitWidth)) |+|
              item(ScorpioApplyItem.ObsMode, "Spectroscopy") |+|
              item(ScorpioApplyItem.ObsStrategy, "Nod-and-Read") |+|
              item(ScorpioApplyItem.NAbbaSequences, n.value)
      case ScorpioFpuMask.Imaging       => item(ScorpioApplyItem.ArrayEnabled, false).asRight
      // shortcut: the cold block item is not wired, the focal plane stays open. Send it once known
      case ScorpioFpuMask.ColdBlock     => item(ScorpioApplyItem.ArrayEnabled, false).asRight

  def apply(
    d:       ScorpioDynamicConfig,
    repeats: Option[PosInt]
  ): Either[ObserveFailure, ScorpioConfig] =
    giapiConfiguration(d, repeats).map: c =>
      new ScorpioConfig:
        override val configuration: Configuration = c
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
