// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas

import cats.syntax.option.*
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.enums.FixedGridOrder
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.schemas.decoders.given
import lucuma.schemas.model.TelescopeConfigGenerator
import munit.FunSuite

class TelescopeConfigGeneratorDecoderSuite extends FunSuite:

  private def µas(n: Long): Json = Json.obj("microarcseconds" -> n.asJson)

  test("decode a fixed grid generator"):
    val json: Json = Json.obj(
      "generatorType" -> "FIXED_GRID".asJson,
      "fixedGrid"     -> Json.obj(
        "rows"      -> 4.asJson,
        "columns"   -> 2.asJson,
        "stepP"     -> µas(15_000_000),
        "stepQ"     -> µas(10_000_000),
        "center"    -> Json.obj("p" -> µas(1_000_000), "q" -> µas(-2_000_000)),
        "addCenter" -> true.asJson,
        "order"     -> "SERPENTINE".asJson
      )
    )

    assertEquals(
      json.as[Option[TelescopeConfigGenerator]],
      Right(
        TelescopeConfigGenerator
          .FromOffsetGenerator(
            OffsetGenerator.FixedGrid(
              OffsetGenerator.FixedGrid.Size.unsafeFrom(4),
              OffsetGenerator.FixedGrid.Size.unsafeFrom(2),
              Angle.fromMicroarcseconds(15_000_000),
              Angle.fromMicroarcseconds(10_000_000),
              Offset.signedMicroarcseconds.reverseGet((1_000_000L, -2_000_000L)),
              addCenter = true,
              order = FixedGridOrder.Serpentine
            )
          )
          .some
      )
    )
