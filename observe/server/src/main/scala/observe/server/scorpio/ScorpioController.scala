// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.Async
import cats.effect.Resource
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import fs2.Stream
import giapi.client.GiapiClient
import giapi.client.GiapiConfig
import giapi.client.ItemGetter
import giapi.client.ObsEvent
import giapi.client.commands.Configuration
import giapi.client.scorpio.ScorpioClient
import lucuma.core.math.Angle
import lucuma.core.model.sequence.scorpio.ScorpioChannelConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.util.TimeSpan
import observe.model.ScorpioChannel
import observe.server.AbstractGiapiInstrumentController
import observe.server.GiapiInstrumentController
import observe.server.ObserveFailure
import observe.server.keywords.GdsClient
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory

import scala.math.BigDecimal.RoundingMode

trait ScorpioConfig:
  def configuration: Configuration
  // The planned channels, each with the settings it exposes with
  def channels: Map[ScorpioChannel, ScorpioChannelConfig.Vis]

  // The longest channel, with the settings the detectors are sent
  def exposureTime: TimeSpan =
    channels.values.toList
      .map(v => v.exposureTime *| v.exposureCount.value)
      .maximumOption
      .getOrElse(TimeSpan.Zero)

  // Each planned channel writes a file for each of its exposures
  def fileCount: Int = channels.values.toList.foldMap(_.exposureCount.value)

  def channelTime(c: ScorpioChannel): Option[TimeSpan] = channels.get(c).map(_.exposureTime)

object ScorpioConfig:
  private given GiapiConfig[Boolean] = _.toString

  private def item[A: GiapiConfig](i: ScorpioApplyItem, value: A): Configuration =
    Configuration.single(i.applyItem, value)

  private def slitName(width: Angle): String =
    Angle.signedDecimalArcseconds.get(width).setScale(2, RoundingMode.HALF_UP).toString

  private def detector(
    channel:  Option[ScorpioChannelConfig.Vis],
    enabled:  ScorpioApplyItem,
    intTime:  ScorpioApplyItem,
    intCount: ScorpioApplyItem
  ): Configuration =
    channel.fold(item(enabled, false)): c =>
      item(enabled, true) |+|
        item(intTime, c.exposureTime.toMilliseconds.intValue) |+|
        item(intCount, c.exposureCount.value)

  // The channels of a pair share a detector controller, so either one describes it
  private def detectors(d: ScorpioDynamicConfig): Configuration =
    detector(
      d.g.orElse(d.r),
      ScorpioApplyItem.VisGrEnabled,
      ScorpioApplyItem.VisGrIntTime,
      ScorpioApplyItem.VisGrIntegrationCount
    ) |+| detector(
      d.z.orElse(d.i),
      ScorpioApplyItem.VisZiEnabled,
      ScorpioApplyItem.VisZiIntTime,
      ScorpioApplyItem.VisZiIntegrationCount
    )

  def giapiConfiguration(
    d:       ScorpioDynamicConfig,
    repeats: Option[PosInt]
  ): Either[ObserveFailure, Configuration] =
    mask(d, repeats).map(_ |+| detectors(d))

  private def mask(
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
      case ScorpioFpuMask.ColdBlock     => item(ScorpioApplyItem.ArrayEnabled, false).asRight

  def apply(
    d:       ScorpioDynamicConfig,
    repeats: Option[PosInt]
  ): Either[ObserveFailure, ScorpioConfig] =
    giapiConfiguration(d, repeats).map: c =>
      new ScorpioConfig:
        override val configuration: Configuration                            = c
        // A planned channel exposes with the settings of its pair, see detectors
        override val channels: Map[ScorpioChannel, ScorpioChannelConfig.Vis] =
          val gr = d.g.orElse(d.r)
          val zi = d.z.orElse(d.i)
          List(
            ScorpioChannel.G -> (d.g *> gr),
            ScorpioChannel.R -> (d.r *> gr),
            ScorpioChannel.I -> (d.i *> zi),
            ScorpioChannel.Z -> (d.z *> zi)
          ).collect { case (c, Some(v)) => c -> v }.toMap

/** A change of a status item of one channel of the detectors. */
enum ChannelStatus:
  case FileName(channel: ScorpioChannel, file: String)
  case TimeRemaining(channel: ScorpioChannel, remaining: TimeSpan)

trait ScorpioController[F[_]] extends GiapiInstrumentController[F, ScorpioConfig]:
  def gdsClient: GdsClient[F]

  def obsEvents: Resource[F, Stream[F, ObsEvent]]

  def channelStatus: Stream[F, ChannelStatus]

  def abort: F[Unit]

object ScorpioController:
  val Name: String = "Scorpio"

  def statusItem(c: ScorpioChannel, item: String): String = s"SCO:DC:VIS_${c.tag}.$item"

  def apply[F[_]: {Async, Logger, LoggerFactory}](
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

      override def obsEvents: Resource[F, Stream[F, ObsEvent]] = client.giapi.obsEvents

      override def channelStatus: Stream[F, ChannelStatus] =
        def item[A: ItemGetter](c: ScorpioChannel, name: String): Stream[F, A] =
          Stream.eval(client.giapi.stream[A](statusItem(c, name))).flatten

        Stream
          .emits(ScorpioChannel.values.toList)
          .map: c =>
            item[String](c, "fileName")
              .map(ChannelStatus.FileName(c, _))
              .merge(item[Int](c, "timeRemaining").map: ms =>
                ChannelStatus.TimeRemaining(c, TimeSpan.unsafeFromMicroseconds(ms.max(0) * 1000L)))
          .parJoinUnbounded

      override val name: String = Name

      override def abort: F[Unit] = client.abort.void

      override def configuration(config: ScorpioConfig): F[Configuration] =
        config.configuration.pure[F]
