// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.decoders

import cats.syntax.all.*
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
