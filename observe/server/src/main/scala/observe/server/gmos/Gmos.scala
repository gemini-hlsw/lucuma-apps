// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.gmos

import cats.*
import cats.data.Kleisli
import cats.effect.Async
import cats.effect.Ref
import cats.effect.Temporal
import cats.syntax.all.*
import eu.timepit.refined.api.Refined.*
import lucuma.core.enums.GmosAdc
import lucuma.core.enums.GmosGratingOrder
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.Instrument
import lucuma.core.enums.LightSinkName
import lucuma.core.enums.MosPreImaging
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Wavelength
import lucuma.core.model.MaskDefinition
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.util.TimeSpan
import monocle.Getter
import observe.model.GmosParameters.*
import observe.model.SubsystemOverrides
import observe.model.dhs.ImageFileId
import observe.model.enums.Guiding
import observe.model.enums.NodAndShuffleStage
import observe.model.enums.NodAndShuffleStage.*
import observe.model.enums.ObserveCommandResult
import observe.server.*
import observe.server.gmos.GmosController.Config
import observe.server.gmos.GmosController.Config.*
import observe.server.gmos.GmosController.GmosSite
import observe.server.gmos.NSObserveCommand
import observe.server.keywords.DhsClient
import observe.server.keywords.DhsClientProvider
import observe.server.keywords.DhsInstrument
import observe.server.keywords.Header
import observe.server.keywords.KeywordsClient
import org.typelevel.log4cats.Logger

import java.time.temporal.ChronoUnit

abstract class Gmos[F[_]: {Temporal, Logger}, T <: GmosSite](
  val controller:    GmosController[F, T],
  dhsClientProvider: DhsClientProvider[F],
  nsCmdR:            Ref[F, Option[NSObserveCommand]],
  val config:        GmosController.GmosConfig[T]
) extends DhsInstrument[F]
    with InstrumentHandler[F] {

  import InstrumentHandler._

  override val contributorName: String = "gmosdc"

  override val keywordsClient: KeywordsClient[F] = this

  val nsCmdRef: Ref[F, Option[NSObserveCommand]] = nsCmdR

  val nsCount: F[Int] = controller.nsCount

  override def observeControl: InstrumentHandler.CompleteControl[F] =
    if (isNodAndShuffle)
      CompleteControl(
        StopObserveCmd(stopNS),
        AbortObserveCmd(abortNS),
        PauseObserveCmd(pauseNS),
        ContinuePausedCmd(controller.resumePaused),
        StopPausedCmd(controller.stopPaused),
        AbortPausedCmd(controller.abortPaused)
      )
    else
      CompleteControl(
        StopObserveCmd(_ => controller.stopExposure),
        AbortObserveCmd(controller.abortExposure),
        PauseObserveCmd(_ => controller.pauseExposure),
        ContinuePausedCmd(controller.resumePaused),
        StopPausedCmd(controller.stopPaused),
        AbortPausedCmd(controller.abortPaused)
      )

  private def stopNS(gracefully: Boolean): F[Unit] =
    if (gracefully)
      nsCmdRef.set(NSObserveCommand.StopGracefully.some)
    else
      nsCmdRef.set(NSObserveCommand.StopImmediately.some) *> controller.stopExposure

  private def abortNS: F[Unit] =
    nsCmdRef.set(NSObserveCommand.AbortImmediately.some) *> controller.abortExposure

  private def pauseNS(gracefully: Boolean): F[Unit] =
    if (gracefully)
      nsCmdRef.set(NSObserveCommand.PauseGracefully.some)
    else
      nsCmdRef.set(NSObserveCommand.PauseImmediately.some) *> controller.pauseExposure

  override def observe: Kleisli[F, ImageFileId, ObserveCommandResult] =
    Kleisli { fileId =>
      controller.observe(fileId, calcObserveTime)
    }

  override def instrumentActions: InstrumentActions[F] =
    new GmosInstrumentActions(this, controller)

  override def notifyObserveEnd: F[Unit] =
    controller.endObserve

  override def notifyObserveStart: F[Unit] = Applicative[F].unit

  override def configure: F[ConfigResult[F]] =
    controller
      .applyConfig(config)
      .as(ConfigResult(this))

  // The exposure time of the detector configuration is already that of one nod.
  override def calcObserveTime: TimeSpan = config.dc.t

  override def observeProgress(total: TimeSpan, elapsed: ElapsedTime): fs2.Stream[F, Progress] =
    controller.observeProgress(total, elapsed)

  def isNodAndShuffle: Boolean = config.ns match
    case NsConfig.NoNodAndShuffle => false
    case _                        => true

  override lazy val dhsClient: DhsClient[F] = dhsClientProvider.dhsClient(dhsInstrumentName)
}

object Gmos {

  def rowsToShuffle(stage: NodAndShuffleStage, rows: NsRows): Int =
    if (stage === StageA) 0 else rows.value

  trait ParamGetters[
    T <: GmosSite
  ] {
    type S = GmosSite.StaticConfig[T]
    type D = GmosSite.DynamicConfig[T]
    val exposure: Getter[D, TimeSpan]
    val filter: Getter[D, Option[GmosController.GmosSite.Filter[T]]]
    val grating: Getter[D, Option[GmosController.GmosSite.Grating[T]]]
    val order: Getter[D, Option[GmosController.Config.GratingOrder]]
    val wavelength: Getter[D, Option[Wavelength]]
    val builtinFpu: Getter[D, Option[GmosController.GmosSite.FPU[T]]]
    val customMask: Getter[D, Option[MaskDefinition]]
    val dtax: Getter[D, GmosController.Config.DTAX]
    val stageMode: Getter[S, GmosController.GmosSite.StageMode[T]]
    val nodAndShuffle: Getter[S, Option[GmosNodAndShuffle]]
    val roi: Getter[D, GmosRoi]
    val readout: Getter[D, GmosCcdMode]
    val isMosPreimaging: Getter[S, MosPreImaging]
    val centralWavelength: Getter[D, Option[Wavelength]]
  }

  def calcDisperser[T <: GmosSite](
    grt:   Option[GmosController.GmosSite.Grating[T]],
    order: Option[GmosGratingOrder],
    wl:    Option[Wavelength]
  ): GmosController.Config.GmosGrating[T] =
    grt
      .flatMap { disp =>
        // Workaround for missing order: Use order 1 as default
        val o = order.getOrElse(GmosGratingOrder.One)

        if (o === GmosGratingOrder.Zero)
          GmosController.Config.GmosGrating.Order0[T](disp).some
        else
          wl.map(w => GmosController.Config.GmosGrating.OrderN[T](disp, o, w))
      }
      .getOrElse(GmosController.Config.GmosGrating.Mirror())

  def fpuFromFPUnit[T <: GmosSite](
    n:           Option[GmosController.GmosSite.FPU[T]],
    m:           Option[MaskDefinition],
    customMasks: CustomMasks
  ): Either[ObserveFailure, Option[GmosFPU[T]]] =
    n.map(GmosController.Config.BuiltInFPU[T].apply.andThen(_.some.asRight))
      .orElse(
        m.map(customMasks.maskName(_).map(GmosController.Config.CustomMaskFPU[T].apply(_).some))
      )
      .getOrElse(none.asRight)

  def exposureTime(
    exp:      TimeSpan,
    nsConfig: NsConfig
  ): TimeSpan = exp /| nsConfig.exposureDivider.value

  def shutterStateObserveType(obsType: StepKind): ShutterState = obsType match {
    case StepKind.DarkOrBias(_) | StepKind.ExclusiveDarkOrBias(_) | StepKind.DarkOrBiasNS(_) =>
      ShutterState.CloseShutter
    case _                                                                                   => ShutterState.OpenShutter
  }

  /** The nod and shuffle setup of a step: that of its sequence, if the step nods and shuffles. */
  def stepNodAndShuffle[T <: GmosSite](
    stepType:  StepKind,
    staticCfg: GmosSite.StaticConfig[T]
  )(using getters: ParamGetters[T]): Option[GmosNodAndShuffle] =
    stepType match
      case StepKind.NodAndShuffle(_) | StepKind.DarkOrBiasNS(_) =>
        getters.nodAndShuffle.get(staticCfg)
      case _                                                    => none

  // A position that does not guide freezes the guide probe there, as N&S has a single guide star.
  private def nodGuiding(guideState: StepGuideState): Guiding =
    guideState match
      case StepGuideState.Enabled  => Guiding.Guide
      case StepGuideState.Disabled => Guiding.Freeze

  def calcGainSetting(r: GmosCcdMode): Double = (r.ampReadMode, r.ampGain) match {
    case _ => 2.0
  }

  def buildConfig[
    F[_],
    T <: GmosSite
  ](
    stepType:    StepKind,
    staticCfg:   GmosSite.StaticConfig[T],
    dynamicCfg:  GmosSite.DynamicConfig[T],
    customMasks: CustomMasks
  )(using
    getters:     ParamGetters[T]
  ): Either[ObserveFailure, GmosController.GmosConfig[T]] = {

    val nodAndShuffle: Option[GmosNodAndShuffle] = stepNodAndShuffle(stepType, staticCfg)

    def ccConfigFromSequenceConfig: Either[ObserveFailure, Config.CCConfig[T]] = {
      val isDarkOrBias: Boolean = stepType match {
        case StepKind.DarkOrBias(_)          => true
        case StepKind.DarkOrBiasNS(_)        => true
        case StepKind.ExclusiveDarkOrBias(_) => true
        case _                               => false
      }

      if (isDarkOrBias) Config.DarkOrBias[T]().asRight
      else
        fpuFromFPUnit[T](
          getters.builtinFpu.get(dynamicCfg),
          getters.customMask.get(dynamicCfg),
          customMasks
        ).map: fpu =>
          GmosController.Config.StandardCCConfig[T](
            getters.filter.get(dynamicCfg),
            calcDisperser[T](
              getters.grating.get(dynamicCfg),
              getters.order.get(dynamicCfg),
              getters.wavelength.get(dynamicCfg)
            ),
            fpu,
            getters.stageMode.get(staticCfg),
            getters.dtax.get(dynamicCfg),
            GmosAdc.Follow,
            nodAndShuffle.fold(UseElectronicOffsetting.False)(_.useElectronicOffsetting)
          )
    }

    def extractROIs: RegionsOfInterest =
      RegionsOfInterest.fromOCS(getters.roi.get(dynamicCfg), List.empty)

    def dcConfigFromSequenceConfig(
      nsConfig: NsConfig
    ): DCConfig = DCConfig(
      exposureTime(getters.exposure.get(dynamicCfg), nsConfig),
      shutterStateObserveType(stepType),
      CCDReadout(
        getters.readout.get(dynamicCfg).ampReadMode,
        getters.readout.get(dynamicCfg).ampGain,
        getters.readout.get(dynamicCfg).ampCount,
        calcGainSetting(getters.readout.get(dynamicCfg))
      ),
      CCDBinning(getters.readout.get(dynamicCfg).xBin, getters.readout.get(dynamicCfg).yBin),
      extractROIs
    )

    val nsConfig: NsConfig = nodAndShuffle
      .map { n =>
        NsConfig.NodAndShuffle(
          NsCycles(n.shuffleCycles.value),
          NsRows(n.shuffleOffset.value),
          Vector(
            NSPosition(NodAndShuffleStage.StageA,
                       n.telescopeConfigA.offset,
                       nodGuiding(n.telescopeConfigA.guiding)
            ),
            NSPosition(NodAndShuffleStage.StageB,
                       n.telescopeConfigB.offset,
                       nodGuiding(n.telescopeConfigB.guiding)
            )
          ),
          getters.exposure.get(dynamicCfg)
        )
      }
      .getOrElse(NsConfig.NoNodAndShuffle)

    ccConfigFromSequenceConfig.map: ccConfig =>
      GmosController.GmosConfig[T](
        ccConfig,
        dcConfigFromSequenceConfig(nsConfig),
        nsConfig
      )

  }

  final case class GmosStatusGen(ns: NsConfig) extends StepStatusGen:
    override def isNodAndShuffle: Boolean = ns.nsState === NodAndShuffleState.NodShuffle

  def isNodAndShuffle[S <: StaticConfig](
    staticConfig: S,
    l:            Getter[S, Option[GmosNodAndShuffle]]
  ): Boolean =
    l.get(staticConfig).isDefined

  def instrumentStepBuilder[F[_]: {Async, Logger}, T <: GmosSite](
    gmosInstrument: Instrument,
    sysBuilder:     (
      Services.OverriddenSubsystems[F],
      Ref[F, Option[NSObserveCommand]],
      GmosController.GmosConfig[T]
    ) => SubsystemOverrides => Gmos[F, T]
  )(using
    getters:        ParamGetters[T]
  ): F[InstrumentStepBuilder[F, GmosSite.StaticConfig[T], GmosSite.DynamicConfig[T]]] = {
    type S = GmosSite.StaticConfig[T]
    type D = GmosSite.DynamicConfig[T]

    Ref
      .of[F, Option[NSObserveCommand]](none)
      .map(r =>
        new InstrumentStepBuilder[F, S, D] {
          override def build(
            ctx: StepBuildContext[F, S, D]
          ): Either[ObserveFailure, InstrumentStep[F]] =
            import ctx.*
            for
              kind   <- StepKind.classify(
                          gmosInstrument,
                          step.stepConfig,
                          step.observeClass,
                          calibrationRole,
                          Gmos.isNodAndShuffle(staticConf, getters.nodAndShuffle)
                        )
              config <- Gmos.buildConfig[F, T](kind, staticConf, step.instrumentConfig, customMasks)
            yield new InstrumentStep[F]:
              override def stepType: StepKind = kind

              override def statusGen: StepStatusGen = GmosStatusGen(config.ns)

              override def sfName: LightSinkName = LightSinkName.Gmos

              override def instrumentHandler(
                subsystemOverrides: SubsystemOverrides
              ): InstrumentHandler[F] = sysBuilder(services, r, config)(subsystemOverrides)

              override def instrumentHeader(kwClient: KeywordsClient[F]): Header[F] =
                GmosHeader.header[F, T](
                  kwClient,
                  GmosObsKeywordsReader(
                    staticConf,
                    step.instrumentConfig,
                    Gmos.stepNodAndShuffle(kind, staticConf)
                  ),
                  services.services.gmosKeywordReader,
                  services.services.tcsKeywordReader
                )

              override def instrument: Instrument = gmosInstrument

              override def observeTimeout: TimeSpan =
                TimeSpan.unsafeFromDuration(110, ChronoUnit.SECONDS)

              override def centralWavelength: Option[Wavelength] =
                getters.centralWavelength.get(step.instrumentConfig)
        }
      )
  }

}
