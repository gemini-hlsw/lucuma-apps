// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.decoders

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.parser.decode
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.schemas.decoders.given
import lucuma.schemas.model.TelescopeConfigGenerator

class TelescopeConfigGeneratorDecodersSuite extends munit.FunSuite:
  private def random(shape: String): String =
    s"""{
      "generatorType": "RANDOM",
      "random": {
        "size": { "microarcseconds": 10000000 },
        "center": { "p": { "microarcseconds": 0 }, "q": { "microarcseconds": 0 } },
        "seed": 7,
        "count": null,
        "shape": "$shape"
      }
    }"""

  test("a random generator decodes its shape"):
    List("SQUARE" -> RandomOffsetShape.Square, "CIRCLE" -> RandomOffsetShape.Circle).foreach:
      (wire, shape) =>
        assertEquals(
          decode[Option[TelescopeConfigGenerator]](random(wire)),
          TelescopeConfigGenerator
            .FromOffsetGenerator(
              OffsetGenerator.Random(Angle.fromDoubleArcseconds(10), Offset.Zero, shape),
              7L.some
            )
            .some
            .asRight
        )

  private val zero: String = """{ "p": { "microarcseconds": 0 }, "q": { "microarcseconds": 0 } }"""

  private def decoded(json: String): Option[TelescopeConfigGenerator] =
    decode[Option[TelescopeConfigGenerator]](json).fold(e => fail(e.getMessage), identity)

  private def countOf(json: String): Option[PosInt] =
    decoded(json).flatMap(TelescopeConfigGenerator.fromOffsetGenerator.getOption).flatMap(_.count)

  test("spiral and uniform generators decode their count"):
    def spiral(count: String): String  =
      s"""{
        "generatorType": "SPIRAL",
        "spiral": {
          "size": { "microarcseconds": 10000000 }, "center": $zero, "seed": 7, "count": $count
        }
      }"""
    def uniform(count: String): String =
      s"""{
        "generatorType": "UNIFORM",
        "uniform": { "cornerA": $zero, "cornerB": $zero, "count": $count }
      }"""
    List(spiral, uniform).foreach: json =>
      assertEquals(countOf(json("4")), PosInt.unsafeFrom(4).some)
      assertEquals(countOf(json("null")), none)
