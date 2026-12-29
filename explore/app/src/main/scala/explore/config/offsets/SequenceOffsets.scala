// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Angle
import lucuma.core.math.Offset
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
 * The science and sky positions of an imaging sequence, each one once, in visiting order.
 *
 * @param visits
 *   where the telescope goes, with every return to a position but without staying at one
 */
case class SequenceOffsets(science: List[Offset], sky: List[Offset], visits: List[Offset])
    derives Eq:
  def all: List[Offset] = visits.distinct

  def hasOffsets: Boolean = all.exists(_ =!= Offset.Zero)

object SequenceOffsets:
  val Empty: SequenceOffsets = SequenceOffsets(Nil, Nil, Nil)

  private def withoutStays(offsets: List[Offset]): List[Offset] =
    offsets.foldRight(List.empty[Offset]): (o, visits) =>
      if visits.headOption.contains_(o) then visits else o :: visits

  /** Exposures assumed for a filter whose number of exposures is not known. */
  val NominalExposures: PosInt = 10.refined

  /** The most positions the ODB allows in a sequence. */
  val MaxPositions: Int = 10000

  /** The most exposures the ODB allows in a sequence. */
  val MaxExposures: Int = 100000

  private def patternGenerator(g: Option[TelescopeConfigGenerator]): PatternGenerator =
    g match
      case None                                                            => PatternGenerator.NoOffsets
      case Some(TelescopeConfigGenerator.Enumerated(values))               =>
        PatternGenerator.Enumerated(values)
      case Some(TelescopeConfigGenerator.FromOffsetGenerator(og, seed, n)) =>
        PatternGenerator.Computed(og, seed.getOrElse(0L), n)

  // An upper bound of the positions the expansion computes, as `stopBound` in the ODB.
  private def positionBound(in: Expansion.Input[?]): BigInt =
    def counts(ss: List[Segment]): BigInt = ss.foldMap(_.count.foldMap(n => BigInt(n.value)))

    def e(s: Segment): Int = s.exposuresPerOffset.getOrElse(in.exposuresPerOffset).value

    val stops: BigInt     = in.filters.foldMap: (_, n) =>
      in.pattern match
        case Pattern.Repeating(_, segments)            =>
          val perCycle = segments
            .filter(_.isObject)
            .foldMap(s => s.count.foldMap(c => BigInt(c.value)) * e(s))
            .max(1)
          ((BigInt(n.value) - 1) / perCycle + 1) * counts(segments.toList)
        case Pattern.SinglePass(_, before, all, after) =>
          val objects = BigInt((n.value - 1) / e(all) + 1)
          val sky     = counts(before ++ after)
          in.order match
            case Expansion.FilterOrder.Grouped     => objects + sky
            case Expansion.FilterOrder.Interleaved => objects * (sky + 1)
    // A fixed count is generated in full, even when the sequence uses fewer.
    val generated: BigInt = in.pattern.generators.foldMap:
      case PatternGenerator.Computed(_, _, n) => n.foldMap(n => BigInt(n.value))
      case _                                  => BigInt(0)
    stops.max(generated)

  private[offsets] def toPattern(p: ImagingPattern): Option[Pattern] =
    Pattern.from(p.generators.map(patternGenerator), p.segments.toList).toOption

  private def expand(
    pattern: Pattern,
    order:   Expansion.FilterOrder,
    filters: NonEmptyList[(Int, PosInt)],
    epo:     PosInt,
    roundUp: Boolean
  ): Option[SequenceOffsets] =
    val in        = Expansion.Input(pattern, order, filters, epo, roundUp)
    // shortcut: no exposure bound as in the ODB, only what keeps core's Int sums from overflowing
    val most: Int =
      pattern.segments.toList
        .flatMap(_.exposuresPerOffset)
        .map(_.value)
        .foldLeft(epo.value)(_ max _)
    Option.when(positionBound(in) <= MaxPositions && most <= MaxExposures):
      fromTelescopeConfigs(Expansion.expand(in).map(_.telescopeConfig))

  // An offset no generator gives. It stands in for the other object segments, which must stay in
  // the pattern for the cycles to come out the same.
  private val Elsewhere: Offset = Offset(Angle.Angle180.p, Angle.Angle180.q)

  /**
   * The positions each segment adds to the sequence, in segment order. A generator computes its
   * positions from how many the whole sequence draws, so a segment cannot be expanded alone. Empty
   * when segments share a generator.
   */
  private def bySegment(
    pattern: ImagingPattern,
    expand:  Pattern => Option[SequenceOffsets]
  ): List[Option[SequenceOffsets]] =
    val segments: List[Segment] = pattern.segments.toList
    // Segments that share a generator continue each other, which the split below cannot follow.
    val owned: Boolean          = segments.map(_.generatorIdx).distinct.sizeIs == segments.size
    segments.indices.toList
      .filter(_ => owned)
      .map: i =>
        val generators: List[PatternGenerator] = segments.zipWithIndex.map: (s, j) =>
          if j === i then patternGenerator(pattern.generators.lift(s.generatorIdx).flatten)
          else if s.isObject then
            PatternGenerator.Enumerated(
              NonEmptyList.one(TelescopeConfig.Default.copy(offset = Elsewhere))
            )
          else PatternGenerator.NoOffsets
        val alone: List[Segment]               = segments.zipWithIndex.map: (s, j) =>
          s.copy(generatorIdx = j, guiding = if j =!= i && s.isObject then none else s.guiding)
        Pattern
          .from(generators, alone)
          .toOption
          .fold(Empty.some):
            expand(_).map: o =>
              SequenceOffsets(
                o.science.filter(_ =!= Elsewhere),
                o.sky,
                withoutStays(o.visits.filter(_ =!= Elsewhere))
              )

  /** As [[fromPattern]], for each segment. */
  def segmentsFromPattern(
    pattern: ImagingPattern,
    roundUp: Boolean,
    steps:   PosInt
  ): List[Option[SequenceOffsets]] =
    bySegment(
      pattern,
      expand(_, Expansion.FilterOrder.Grouped, NonEmptyList.one(0 -> steps), 1.refined, roundUp)
    )

  /** As [[fromVariant]], for each segment. Empty for a variant without an offset pattern. */
  def segmentsFromVariant(
    variant:   ImagingVariant,
    exposures: NonEmptyList[Option[PosInt]]
  ): List[Option[SequenceOffsets]] =
    val filters: NonEmptyList[(Int, PosInt)] =
      exposures.zipWithIndex.map((n, i) => (i, n.getOrElse(NominalExposures)))
    variant match
      case ImagingVariant.Grouped(_, p, roundUp, epo)  =>
        bySegment(p, expand(_, Expansion.FilterOrder.Grouped, filters, epo, roundUp))
      case ImagingVariant.Interleaved(p, roundUp, epo) =>
        bySegment(p, expand(_, Expansion.FilterOrder.Interleaved, filters, epo, roundUp))
      case _: ImagingVariant.PreImaging                => Nil

  /**
   * The positions of a mode that takes one offset per step, such as Scorpio imaging. `None` when
   * there may be more than [[MaxPositions]].
   */
  def fromPattern(
    pattern: ImagingPattern,
    roundUp: Boolean,
    steps:   PosInt
  ): Option[SequenceOffsets] =
    toPattern(pattern).fold(Empty.some):
      expand(_, Expansion.FilterOrder.Grouped, NonEmptyList.one(0 -> steps), 1.refined, roundUp)

  /**
   * The positions the variant visits, computed as the ODB does. `None` when there may be more than
   * [[MaxPositions]], as computing them could hang the browser.
   *
   * @param exposures
   *   the object exposures of each filter, `None` when unknown
   */
  def fromVariant(
    variant:   ImagingVariant,
    exposures: NonEmptyList[Option[PosInt]]
  ): Option[SequenceOffsets] =
    val input: Option[(Pattern, Expansion.FilterOrder, PosInt, Boolean)] = variant match
      case ImagingVariant.Grouped(_, p, roundUp, epo)     =>
        toPattern(p).map((_, Expansion.FilterOrder.Grouped, epo, roundUp))
      case ImagingVariant.Interleaved(p, roundUp, epo)    =>
        toPattern(p).map((_, Expansion.FilterOrder.Interleaved, epo, roundUp))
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

    input.fold(Empty.some): (p, order, epo, roundUp) =>
      expand(p,
             order,
             exposures.zipWithIndex.map((n, i) => (i, n.getOrElse(NominalExposures))),
             epo,
             roundUp
      )

  def fromTelescopeConfigs(configs: List[TelescopeConfig]): SequenceOffsets =
    val (sky, science) = configs.partition(_.purpose === OffsetPurpose.Sky)
    SequenceOffsets(
      science.map(_.offset).distinct,
      sky.map(_.offset).distinct,
      withoutStays(configs.map(_.offset))
    )
