// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.refined.*
import monocle.Focus
import monocle.Lens
import monocle.Optional

/**
 * A number of positions taken from one generator of the pattern.
 *
 * @param count
 *   positions per repetition, or `None` to take as many as the object exposures need
 * @param guiding
 *   `None` for an enumerated generator, where each position has its own guide state
 */
case class ImagingSegment(
  generator: NonNegInt,
  purpose:   OffsetPurpose,
  count:     Option[PosInt],
  guiding:   Option[StepGuideState]
) derives Eq:
  def hasDefaultGuiding: Boolean = guiding.forall(_ === ImagingSegment.defaultGuiding(purpose))

object ImagingSegment:
  def defaultGuiding(purpose: OffsetPurpose): StepGuideState =
    purpose match
      case OffsetPurpose.Object => StepGuideState.Enabled
      case OffsetPurpose.Sky    => StepGuideState.Disabled

/** Offset generators, where `None` means no offsets, and the segments that draw from them. */
case class ImagingPattern(
  generators: List[Option[TelescopeConfigGenerator]],
  segments:   NonEmptyList[ImagingSegment]
) derives Eq

object ImagingPattern:
  val Default: ImagingPattern = SkyBracket(none, 0.refined, none).toPattern

  val generators: Lens[ImagingPattern, List[Option[TelescopeConfigGenerator]]] =
    Focus[ImagingPattern](_.generators)
  val segments: Lens[ImagingPattern, NonEmptyList[ImagingSegment]]             =
    Focus[ImagingPattern](_.segments)

  /**
   * The pattern that existed before segments: every object position alone, or bracketed by
   * `skyCount` positions of the same sky generator before and after.
   */
  case class SkyBracket(
    offsets:    Option[TelescopeConfigGenerator],
    skyCount:   NonNegInt,
    skyOffsets: Option[TelescopeConfigGenerator]
  ) derives Eq:
    def toPattern: ImagingPattern =
      def segment(
        idx:     NonNegInt,
        purpose: OffsetPurpose,
        count:   Option[PosInt],
        g:       Option[TelescopeConfigGenerator]
      )       =
        ImagingSegment(
          idx,
          purpose,
          count,
          g match
            case Some(_: TelescopeConfigGenerator.Enumerated) => none
            case _                                            => ImagingSegment.defaultGuiding(purpose).some
        )
      val obj = segment(0.refined, OffsetPurpose.Object, none, offsets)
      PosInt
        .from(skyCount.value)
        .toOption
        .fold(ImagingPattern(List(offsets), NonEmptyList.one(obj))): n =>
          ImagingPattern(
            List(offsets, skyOffsets, skyOffsets),
            NonEmptyList.of(
              segment(1.refined, OffsetPurpose.Sky, n.some, skyOffsets),
              obj,
              segment(2.refined, OffsetPurpose.Sky, n.some, skyOffsets)
            )
          )

  object SkyBracket:
    val offsets: Lens[SkyBracket, Option[TelescopeConfigGenerator]]    = Focus[SkyBracket](_.offsets)
    val skyCount: Lens[SkyBracket, NonNegInt]                          = Focus[SkyBracket](_.skyCount)
    val skyOffsets: Lens[SkyBracket, Option[TelescopeConfigGenerator]] =
      Focus[SkyBracket](_.skyOffsets)

  // Must agree with `OffsetPattern.skyBracket` in the ODB, which compares the seeds too.
  private def bracketOf(p: ImagingPattern): Option[SkyBracket] =
    def gen(i: Int): Option[TelescopeConfigGenerator] = p.generators.lift(i).flatten
    def all(s: ImagingSegment): Boolean               =
      s.purpose === OffsetPurpose.Object && s.count.isEmpty && s.generator.value === 0 &&
        s.hasDefaultGuiding
    def sky(s: ImagingSegment, g: Int): Boolean       =
      s.purpose === OffsetPurpose.Sky && s.generator.value === g && s.hasDefaultGuiding
    p.segments.toList match
      case List(a) if all(a) =>
        SkyBracket(gen(0), 0.refined, none).some
      case List(b, a, c)
          if sky(b, 1) && all(a) && sky(c, 2) && b.count === c.count && gen(1) === gen(2) =>
        b.count.map(n => SkyBracket(gen(0), NonNegInt.unsafeFrom(n.value), gen(1)))
      case _                 => none

  /** Writing a bracket replaces a pattern that is one, and leaves any other pattern alone. */
  val skyBracket: Optional[ImagingPattern, SkyBracket] =
    Optional[ImagingPattern, SkyBracket](bracketOf)(b =>
      p => bracketOf(p).fold(p)(_ => b.toPattern)
    )
