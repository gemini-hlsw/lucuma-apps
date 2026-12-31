// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import explore.model.display.given
import lucuma.core.enums.FixedGridOrder
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.Segment
import lucuma.core.util.Display
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.TelescopeConfigGenerator
import monocle.Focus
import monocle.Lens
import monocle.Optional

/** An offset segment together with the generator it draws from. See ADR-0014. */
case class SegmentRow(
  generator:          Option[TelescopeConfigGenerator],
  purpose:            OffsetPurpose,
  count:              Option[PosInt],
  guiding:            Option[StepGuideState],
  exposuresPerOffset: Option[PosInt]
) derives Eq:
  def isObject: Boolean   = purpose === OffsetPurpose.Object
  def isAll: Boolean      = count.isEmpty
  def isExplicit: Boolean =
    generator.exists(TelescopeConfigGenerator.enumerated.getOption(_).isDefined)

  def guideState: StepGuideState = guiding.getOrElse(SegmentRow.defaultGuiding(purpose))

  /**
   * One line that tells the segment apart from the others.
   *
   * @param perOffset
   *   what the mode takes at each offset, as "exposures"
   * @param generatorIdx
   *   shown for a pattern where segments share a generator
   */
  def summary(perOffset: String, generatorIdx: Option[Int] = None): String =
    val guide: String =
      if isExplicit then "guiding per offset"
      else if guideState === StepGuideState.Enabled then "guided"
      else "unguided"
    s"$purpose × ${count.fold("all")(_.toString)} · " +
      s"${SegmentRow.generatorSummary(generator)}${generatorIdx.foldMap(i => s" (#$i)")} · $guide" +
      exposuresPerOffset.foldMap(n => s" · $n $perOffset per offset")

object SegmentRow:
  val generator: Lens[SegmentRow, Option[TelescopeConfigGenerator]] = Focus[SegmentRow](_.generator)
  val count: Lens[SegmentRow, Option[PosInt]]                       = Focus[SegmentRow](_.count)
  val guiding: Lens[SegmentRow, Option[StepGuideState]]             = Focus[SegmentRow](_.guiding)
  val exposuresPerOffset: Lens[SegmentRow, Option[PosInt]]          =
    Focus[SegmentRow](_.exposuresPerOffset)

  /** The count of a row that may not be an all segment. */
  val fixedCount: Lens[SegmentRow, PosInt] =
    Lens[SegmentRow, PosInt](_.count.getOrElse(1.refined))(n => _.copy(count = n.some))

  private val MaxOffsetsShown: Int = 3

  // Two decimals, as the fields of the editor show.
  private def arcsec(d: BigDecimal): String =
    d.setScale(2, BigDecimal.RoundingMode.HALF_UP)
      .bigDecimal
      .stripTrailingZeros
      .toPlainString
      .replace('-', '−')

  private def size(a: Angle): String = s"${arcsec(Angle.signedDecimalArcseconds.get(a))}″"

  private def pair(o: Offset): String =
    val (p, q) = Offset.signedDecimalArcseconds.get(o)
    s"(${arcsec(p)}, ${arcsec(q)})"

  private def generatorSummary(generator: Option[TelescopeConfigGenerator]): String =
    val details: String =
      generator match
        case None                                                        => ""
        case Some(TelescopeConfigGenerator.Enumerated(values))           =>
          val n: Int = values.length
          s", $n offset${if n === 1 then "" else "s"}: " +
            values.toList.take(MaxOffsetsShown).map(c => pair(c.offset)).mkString(", ") +
            (if n > MaxOffsetsShown then ", …" else "")
        case Some(TelescopeConfigGenerator.FromOffsetGenerator(g, _, _)) =>
          g match
            case OffsetGenerator.Uniform(a, b)                                            => s", corners ${pair(a)} to ${pair(b)}"
            case OffsetGenerator.Spiral(s, center)                                        => s", size ${size(s)}, center ${pair(center)}"
            case OffsetGenerator.Random(s, center, _)                                     =>
              s", size ${size(s)}, center ${pair(center)}"
            case OffsetGenerator.FixedGrid(rows, columns, p, q, center, addCenter, order) =>
              s" ${rows.value}×${columns.value}" +
                (if addCenter then " + center" else "") +
                (if order === FixedGridOrder.Rings then ""
                 else s", ${Display[FixedGridOrder].shortName(order).toLowerCase}") +
                s", Δp ${size(p)}, Δq ${size(q)}, center ${pair(center)}"
    TelescopeConfigGeneratorType.fromTelescopeConfigGenerator(generator).shortName + details

  def defaultGuiding(purpose: OffsetPurpose): StepGuideState =
    purpose match
      case OffsetPurpose.Object => StepGuideState.Enabled
      case OffsetPurpose.Sky    => StepGuideState.Disabled

  /** A sky segment can be added to any pattern. */
  val NewSky: SegmentRow =
    SegmentRow(
      TelescopeConfigGeneratorType.FixedGrid.init,
      OffsetPurpose.Sky,
      PosInt.MinValue.some,
      StepGuideState.Disabled.some,
      none
    )

/** Edits of the rows that keep the pattern one the ODB accepts. */
object SegmentRows:
  type Rows = NonEmptyList[SegmentRow]

  /**
   * Empty for a pattern where two segments share a generator, which rows cannot express. The
   * generator of an all segment is written first, as core and the ODB expect of a sky bracket.
   */
  val rows: Optional[ImagingPattern, Rows] =
    Optional[ImagingPattern, Rows](p =>
      val idxs: List[Int] = p.segments.toList.map(_.generatorIdx)
      Option.when(idxs.distinct.length === idxs.length && idxs.forall(p.generators.isDefinedAt)):
        p.segments.map: s =>
          SegmentRow(
            p.generators(s.generatorIdx),
            s.purpose,
            s.count,
            s.guiding,
            s.exposuresPerOffset
          )
    )(rs =>
      _ =>
        val (all, counted)   = rs.toList.zipWithIndex.partition((r, _) => r.isAll)
        val order: List[Int] = (all ++ counted).map((_, i) => i)
        ImagingPattern(
          order.map(rs.toList(_).generator),
          rs.zipWithIndex.map: (r, i) =>
            Segment(order.indexOf(i), r.purpose, r.guiding, r.count, r.exposuresPerOffset)
        )
    )

  /** 53 bits, the most a JSON number keeps in the browser. */
  val SeedBound: Long = 1L << 53

  private val explicitValues =
    TelescopeConfigGenerator.enumerated.andThen(TelescopeConfigGenerator.Enumerated.values)

  private def modAt(rs: Rows, i: Int)(f: SegmentRow => SegmentRow): Rows =
    rs.zipWithIndex.map((r, j) => if j === i then f(r) else r)

  private def fromList(rs: Rows, l: List[SegmentRow]): Rows = NonEmptyList.fromList(l).getOrElse(rs)

  /** Whether the row is the only object segment, the one the pattern cannot lose. */
  def soleObject(rs: Rows, i: Int): Boolean =
    rs.toList.lift(i).exists(_.isObject) && rs.count(_.isObject) === 1

  /** With an all segment every other segment must be sky, and a pattern needs an object segment. */
  def purposeLocked(rs: Rows, i: Int): Boolean = rs.exists(_.isAll) || soleObject(rs, i)

  def canDelete(rs: Rows, i: Int): Boolean = rs.length > 1 && !soleObject(rs, i)

  /** A copy of an all segment would be a second object segment. */
  def canDuplicate(rs: Rows, i: Int): Boolean = rs.toList.lift(i).exists(!_.isAll)

  def setPurpose(i: Int, purpose: OffsetPurpose)(rs: Rows): Rows =
    if purposeLocked(rs, i) then rs
    else
      val guiding: StepGuideState = SegmentRow.defaultGuiding(purpose)
      modAt(rs, i): r =>
        r.copy(
          purpose = purpose,
          // A sky segment with no offsets has no positions. An explicit list guides by position.
          generator = r.generator
            .orElse(SegmentRow.NewSky.generator.filter(_ => purpose === OffsetPurpose.Sky))
            .map(explicitValues.modify(_.map(_.copy(guiding = guiding)))),
          guiding = Option.unless(r.isExplicit)(guiding)
        )

  /**
   * An explicit list has a guide state in each position instead of one for the segment, and starts
   * with the one the segment had.
   */
  def setType(
    i:           Int,
    tpe:         TelescopeConfigGeneratorType,
    randomShape: RandomOffsetShape = RandomOffsetShape.Square
  )(rs: Rows): Rows =
    modAt(rs, i): r =>
      val generator: Option[TelescopeConfigGenerator] =
        tpe
          .initWith(randomShape)
          .map:
            explicitValues.modify(_.map(_.copy(guiding = r.guideState)))
      val updated: SegmentRow                         = r.copy(generator = generator)
      updated.copy(guiding = Option.unless(updated.isExplicit)(r.guideState))

  def delete(i: Int)(rs: Rows): Rows =
    if canDelete(rs, i) then fromList(rs, rs.toList.patch(i, Nil, 1)) else rs

  /** The copy keeps the seed, so both rows get the same positions. */
  def duplicate(i: Int)(rs: Rows): Rows =
    if canDuplicate(rs, i) then fromList(rs, rs.toList.patch(i, List(rs.toList(i)), 0)) else rs

  def move(i: Int, delta: Int)(rs: Rows): Rows =
    val l: List[SegmentRow] = rs.toList
    if l.isDefinedAt(i) && l.isDefinedAt(i + delta) then
      fromList(rs, l.updated(i, l(i + delta)).updated(i + delta, l(i)))
    else rs

  def add(rs: Rows): Rows = rs :+ SegmentRow.NewSky

  /** Gives each random or spiral generator without a seed its own. */
  def seeded(newSeed: => Long)(rs: Rows): Rows =
    rs.map(SegmentRow.generator.modify(_.map(_.seeded(newSeed))))
