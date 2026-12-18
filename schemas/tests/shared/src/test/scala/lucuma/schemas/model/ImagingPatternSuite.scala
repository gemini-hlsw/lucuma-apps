// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.Segment
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern.SkyBracket
import lucuma.schemas.model.arb.ArbImagingVariant.given
import munit.ScalaCheckSuite
import org.scalacheck.Prop.forAll

class ImagingPatternSuite extends ScalaCheckSuite:
  private def random(seed: Long): Option[TelescopeConfigGenerator] =
    TelescopeConfigGenerator
      .FromOffsetGenerator(OffsetGenerator.Random(Angle.Angle0, Offset.Zero), seed.some)
      .some

  private val bracket: ImagingPattern = SkyBracket(none, 2.refined, random(1)).toPattern

  property("a bracket written over a bracket is the bracket read"):
    forAll: (b: SkyBracket, c: SkyBracket) =>
      assertEquals(
        ImagingPattern.skyBracket.getOption(ImagingPattern.skyBracket.replace(b)(c.toPattern)),
        b.some
      )

  property("writing a bracket leaves any other pattern alone"):
    forAll: (b: SkyBracket, p: ImagingPattern) =>
      if ImagingPattern.skyBracket.getOption(p).isEmpty then
        assertEquals(ImagingPattern.skyBracket.replace(b)(p), p)

  property("writing back the bracket read changes nothing"):
    forAll: (b: SkyBracket) =>
      val p = b.toPattern
      assertEquals(ImagingPattern.skyBracket.modify(identity)(p), p)

  test("the default pattern is a bracket with no sky"):
    assertEquals(
      ImagingPattern.skyBracket.getOption(ImagingPattern.Default),
      SkyBracket(none, 0.refined, none).some
    )

  test("sky copies with different seeds are not a bracket"):
    val p = ImagingPattern.generators.modify(_.updated(2, random(2)))(bracket)
    assertEquals(ImagingPattern.skyBracket.getOption(p), none)

  test("different sky counts are not a bracket"):
    val p = ImagingPattern.segments
      .modify: s =>
        NonEmptyList(s.head.copy(count = PosInt.unsafeFrom(3).some), s.tail)
      .apply(bracket)
    assertEquals(ImagingPattern.skyBracket.getOption(p), none)

  test("guided sky is not a bracket"):
    val p = ImagingPattern.segments
      .modify: s =>
        NonEmptyList(s.head.copy(guiding = StepGuideState.Enabled.some), s.tail)
      .apply(bracket)
    assertEquals(ImagingPattern.skyBracket.getOption(p), none)

  test("an object segment with a count is not a bracket"):
    val p = ImagingPattern(
      List(none),
      NonEmptyList.one(
        Segment(0, OffsetPurpose.Object, none, PosInt.unsafeFrom(5).some)
      )
    )
    assertEquals(ImagingPattern.skyBracket.getOption(p), none)
