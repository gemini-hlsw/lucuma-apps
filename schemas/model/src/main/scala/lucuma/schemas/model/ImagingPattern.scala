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
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.Segment
import lucuma.refined.*
import monocle.Focus
import monocle.Lens
import monocle.Optional

/** Offset generators, where `None` means no offsets, and the segments that draw from them. */
case class ImagingPattern(
  generators: List[Option[TelescopeConfigGenerator]],
  segments:   NonEmptyList[Segment]
) derives Eq

object ImagingPattern:
  val Default: ImagingPattern = SkyBracket(none, 0.refined, none).toPattern

  val generators: Lens[ImagingPattern, List[Option[TelescopeConfigGenerator]]] =
    Focus[ImagingPattern](_.generators)
  val segments: Lens[ImagingPattern, NonEmptyList[Segment]]                    =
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
        idx:     Int,
        purpose: OffsetPurpose,
        count:   Option[PosInt],
        g:       Option[TelescopeConfigGenerator]
      ): Segment =
        val s = Segment(idx, purpose, none, count)
        g match
          case Some(_: TelescopeConfigGenerator.Enumerated) => s
          case _                                            => s.copy(guiding = s.guideState.some)
      val obj    = segment(0, OffsetPurpose.Object, none, offsets)
      PosInt
        .from(skyCount.value)
        .toOption
        .fold(ImagingPattern(List(offsets), NonEmptyList.one(obj))): n =>
          ImagingPattern(
            List(offsets, skyOffsets, skyOffsets),
            NonEmptyList.of(
              segment(1, OffsetPurpose.Sky, n.some, skyOffsets),
              obj,
              segment(2, OffsetPurpose.Sky, n.some, skyOffsets)
            )
          )

  object SkyBracket:
    val offsets: Lens[SkyBracket, Option[TelescopeConfigGenerator]]    = Focus[SkyBracket](_.offsets)
    val skyCount: Lens[SkyBracket, NonNegInt]                          = Focus[SkyBracket](_.skyCount)
    val skyOffsets: Lens[SkyBracket, Option[TelescopeConfigGenerator]] =
      Focus[SkyBracket](_.skyOffsets)

  private def bracketOf(p: ImagingPattern): Option[SkyBracket] =
    def gen(i: Int): Option[TelescopeConfigGenerator] = p.generators.lift(i).flatten
    Pattern
      .skyBracket(gen, p.segments)
      .map(n => SkyBracket(gen(0), n, if n.value === 0 then none else gen(1)))

  /** Writing a bracket replaces a pattern that is one, and leaves any other pattern alone. */
  val skyBracket: Optional[ImagingPattern, SkyBracket] =
    Optional[ImagingPattern, SkyBracket](bracketOf)(b =>
      p => bracketOf(p).fold(p)(_ => b.toPattern)
    )
