// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas

import cats.data.NonEmptyList
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.literal.*
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.Segment
import lucuma.refined.*
import lucuma.schemas.decoders.given
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingPattern.SkyBracket
import lucuma.schemas.model.TelescopeConfigGenerator
import munit.FunSuite

class ImagingPatternDecoderSuite extends FunSuite:
  private val zero = json"""{ "microarcseconds": 0 }"""

  private def random(seed: Long, count: Option[Int]) =
    json"""
      {
        "generatorType": "RANDOM",
        "random": {
          "size": $zero,
          "center": { "p": $zero, "q": $zero },
          "seed": $seed,
          "count": $count,
          "shape": "SQUARE"
        }
      }
    """

  private def randomGen(seed: Long, count: Option[Int]): Option[TelescopeConfigGenerator] =
    TelescopeConfigGenerator
      .FromOffsetGenerator(
        OffsetGenerator.Random(Angle.Angle0, Offset.Zero),
        seed.some,
        count.map(PosInt.unsafeFrom)
      )
      .some

  test("a sky bracket as the ODB returns it"):
    val json = json"""
      {
        "generators": [ { "generatorType": "NONE" }, ${random(7, none)}, ${random(7, none)} ],
        "segments": [
          { "generator": 1, "purpose": "SKY", "count": 2, "guiding": "DISABLED" },
          { "generator": 0, "purpose": "OBJECT", "count": null, "guiding": "ENABLED" },
          { "generator": 2, "purpose": "SKY", "count": 2, "guiding": "DISABLED" }
        ]
      }
    """
    assertEquals(
      json.as[ImagingPattern].map(ImagingPattern.skyBracket.getOption),
      Right(SkyBracket(none, 2.refined, randomGen(7, none)).some)
    )

  test("a pattern that is not a sky bracket"):
    val json     = json"""
      {
        "generators": [ ${random(1, 3.some)} ],
        "segments": [ { "generator": 0, "purpose": "OBJECT", "count": 5, "guiding": "ENABLED" } ]
      }
    """
    val expected = ImagingPattern(
      List(randomGen(1, 3.some)),
      NonEmptyList.one(
        Segment(
          0,
          OffsetPurpose.Object,
          StepGuideState.Enabled.some,
          PosInt.unsafeFrom(5).some
        )
      )
    )
    assertEquals(json.as[ImagingPattern], Right(expected))
    assertEquals(json.as[ImagingPattern].map(ImagingPattern.skyBracket.getOption), Right(none))
