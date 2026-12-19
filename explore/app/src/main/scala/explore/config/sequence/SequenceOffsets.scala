// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.sequence

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.model.sequence.ExecutionSequence
import lucuma.core.model.sequence.InstrumentExecutionConfig
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.Expansion
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.core.model.sequence.imaging.Segment
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.TelescopeConfigGenerator

/**
 * The positions the science sequence still has to visit, each one once, in visiting order.
 *
 * @param hasMore
 *   the sequence is longer than what was loaded, so positions may be missing
 */
case class SequenceOffsets(science: List[Offset], sky: List[Offset], hasMore: Boolean) derives Eq:
  def hasOffsets: Boolean = (science ++ sky).exists(_ =!= Offset.Zero)

object SequenceOffsets:
  val Empty: SequenceOffsets = SequenceOffsets(Nil, Nil, false)

  /** Exposures assumed for a filter whose number of exposures is not known. */
  val NominalExposures: PosInt = 10.refined

  private def patternGenerator(g: Option[TelescopeConfigGenerator]): PatternGenerator =
    g match
      case None                                                            => PatternGenerator.NoOffsets
      case Some(TelescopeConfigGenerator.Enumerated(values))               =>
        PatternGenerator.Enumerated(values)
      case Some(TelescopeConfigGenerator.FromOffsetGenerator(og, seed, n)) =>
        PatternGenerator.Computed(og, seed.getOrElse(0L), n)

  /**
   * The positions the variant visits, computed as the ODB does.
   *
   * @param exposures
   *   the object exposures of each filter, `None` when unknown
   */
  def fromVariant(
    variant:   ImagingVariant,
    exposures: NonEmptyList[Option[PosInt]]
  ): SequenceOffsets =
    def pattern(p: ImagingPattern): Option[Pattern] =
      Pattern.from(p.generators.map(patternGenerator), p.segments.toList).toOption

    val input: Option[(Pattern, Expansion.FilterOrder, PosInt, Boolean)] = variant match
      case ImagingVariant.Grouped(_, p, roundUp, epo)     =>
        pattern(p).map((_, Expansion.FilterOrder.Grouped, epo, roundUp))
      case ImagingVariant.Interleaved(p, roundUp, epo)    =>
        pattern(p).map((_, Expansion.FilterOrder.Interleaved, epo, roundUp))
      case ImagingVariant.PreImaging(o1, o2, o3, o4, epo) =>
        val positions = NonEmptyList
          .of(o1, o2, o3, o4)
          .map(TelescopeConfig(_, StepGuideState.Enabled, OffsetPurpose.Object))
        Pattern
          .from(
            List(PatternGenerator.Enumerated(positions)),
            List(Segment(0, OffsetPurpose.Object, none, none))
          )
          .toOption
          .map((_, Expansion.FilterOrder.Grouped, epo, false))

    input.fold(Empty): (p, order, epo, roundUp) =>
      val filters = exposures.zipWithIndex.map((n, i) => (i, n.getOrElse(NominalExposures)))
      fromTelescopeConfigs(
        Expansion.expand(Expansion.Input(p, order, filters, epo, roundUp)).map(_.telescopeConfig),
        hasMore = false
      )

  def fromTelescopeConfigs(configs: List[TelescopeConfig], hasMore: Boolean): SequenceOffsets =
    val (sky, science) = configs.partition(_.purpose === OffsetPurpose.Sky)
    SequenceOffsets(science.map(_.offset).distinct, sky.map(_.offset).distinct, hasMore)

  private def fromSequence[D](sequence: Option[ExecutionSequence[D]]): SequenceOffsets =
    sequence.fold(Empty): s =>
      fromTelescopeConfigs(
        (s.nextAtom :: s.possibleFuture)
          .flatMap(_.steps.toList)
          .filter(_.stepConfig === StepConfig.Science)
          .map(_.telescopeConfig),
        s.hasMore
      )

  def fromConfig(config: InstrumentExecutionConfig): SequenceOffsets =
    config match
      case c: InstrumentExecutionConfig.GmosNorth  => fromSequence(c.executionConfig.science)
      case c: InstrumentExecutionConfig.GmosSouth  => fromSequence(c.executionConfig.science)
      case c: InstrumentExecutionConfig.Flamingos2 => fromSequence(c.executionConfig.science)
      case c: InstrumentExecutionConfig.Gnirs      => fromSequence(c.executionConfig.science)
      case _                                       => Empty
