// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.data.Kleisli
import cats.effect.Temporal
import cats.syntax.all.*
import fs2.Stream
import lucuma.core.enums.Instrument
import lucuma.core.enums.LightSinkName
import lucuma.core.enums.ScorpioFilter
import lucuma.core.math.Wavelength
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.util.TimeSpan
import observe.model.Observation
import observe.model.SubsystemOverrides
import observe.model.dhs.ImageFileId
import observe.model.enums.ObserveCommandResult
import observe.server.*
import observe.server.keywords.GdsClient
import observe.server.keywords.GdsInstrument
import observe.server.keywords.Header
import observe.server.keywords.KeywordBag
import observe.server.keywords.KeywordsClient
import observe.server.keywords.dummyHeader
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*

import java.time.temporal.ChronoUnit

final case class Scorpio[F[_]: {Logger, Temporal as F}](
  controller: ScorpioController[F],
  config:     ScorpioConfig
) extends GdsInstrument[F]
    with InstrumentHandler[F] { self =>

  override val gdsClient: GdsClient[F] = controller.gdsClient

  // GDS needs the open to complete the required events of each Scorpio file
  override def openImage(obsId: Observation.Id, id: ImageFileId): F[Unit] =
    gdsClient.openImage(obsId, id, KeywordBag.empty)

  override val keywordsClient: KeywordsClient[F] = this

  override val subsystem: Instrument = Instrument.Scorpio

  override val contributorName: String = "scorpio"

  override def observeControl: InstrumentHandler.ObserveControl[F] =
    InstrumentHandler.UnpausableControl(
      InstrumentHandler.StopObserveCmd(_ => F.unit),
      InstrumentHandler.AbortObserveCmd(controller.abort)
    )

  override def observe: Kleisli[F, ImageFileId, ObserveCommandResult] =
    Kleisli: fileId =>
      controller
        .observe(fileId, calcObserveTime +| Scorpio.ObserveTimeoutMargin)
        .as(ObserveCommandResult.Success: ObserveCommandResult)

  override def configure: F[ConfigResult[F]] =
    trace"Apply config ${config.configuration.toGiapi}" *>
      controller
        .applyConfig(config)
        .as(ConfigResult[F](self))

  override def notifyObserveEnd: F[Unit] =
    controller.endObserve

  override def notifyObserveStart: F[Unit] = F.unit

  override def calcObserveTime: TimeSpan = config.exposureTime

  // Scorpio does not report exposure progress yet
  override def observeProgress(
    total:   TimeSpan,
    elapsed: InstrumentHandler.ElapsedTime
  ): Stream[F, Progress] = Stream.empty

  override def instrumentActions: InstrumentActions[F] =
    ScorpioInstrumentActions[F](controller, config.fileCount)

}

object Scorpio:
  // Time allowed after the exposure for the instrument to complete the observe command
  val ObserveTimeoutMargin: TimeSpan = TimeSpan.unsafeFromDuration(60, ChronoUnit.SECONDS)

  // Reference wavelength for the telescope, whatever channels a step exposes
  val ReferenceWavelength: Wavelength = ScorpioFilter.R.wavelength

  def build[F[_]: {Temporal, Logger}] =
    new InstrumentStepBuilder[F, ScorpioStaticConfig, ScorpioDynamicConfig] {
      override def build(
        ctx: StepBuildContext[F, ScorpioStaticConfig, ScorpioDynamicConfig]
      ): Either[ObserveFailure, InstrumentStep[F]] =
        import ctx.*
        for
          kind   <- ctx.stepKind(Instrument.Scorpio)
          config <- ScorpioConfig(step.instrumentConfig, scorpioRepeats)
        yield new InstrumentStep[F]:
          override def stepType: StepKind = kind

          override def sfName: LightSinkName = LightSinkName.Scorpio

          override def instrumentHandler(
            subsystemOverrides: SubsystemOverrides
          ): InstrumentHandler[F] =
            Scorpio(services.scorpio(subsystemOverrides), config)

          override def instrumentHeader(client: KeywordsClient[F]): Header[F] =
            dummyHeader[F]

          override def instrument: Instrument = Instrument.Scorpio

          override def centralWavelength: Option[Wavelength] =
            ReferenceWavelength.some
    }.pure
