// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.arb.ArbGroupProgress.given
import lucuma.core.model.group.arb.ArbGroupStanding.given
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.odb.json.groupprogress.given
import munit.ScalaCheckSuite
import org.scalacheck.Prop.forAll

// Explore's Group reads the progress and standing in the shape the ODB writes them.
class GroupDecoderSuite extends ScalaCheckSuite:

  private val GroupId: Group.Id = Group.Id.fromLong(1L).get

  private def groupJson(progress: Json, standing: Json, strict: Boolean): Json =
    Json.obj(
      "id"                          -> GroupId.asJson,
      "name"                        -> Json.Null,
      "minimumRequired"             -> Json.Null,
      "minimumInterval"             -> Json.Null,
      "maximumInterval"             -> Json.Null,
      "strictIntervals"             -> strict.asJson,
      "ordered"                     -> false.asJson,
      "sameNight"                   -> false.asJson,
      "minimumObservationsPerNight" -> Json.Null,
      "maximumObservationsPerNight" -> Json.Null,
      "system"                      -> false.asJson,
      "calibrationRoles"            -> Json.arr(),
      "parentId"                    -> Json.Null,
      "parentIndex"                 -> 0.asJson,
      "timeEstimateRange"           -> Json.Null,
      "progress"                    -> progress,
      "standing"                    -> standing
    )

  private def calculated[A: io.circe.Encoder](state: CalculationState, value: A): Json =
    Json.obj("calculationState" -> state.asJson, "value" -> value.asJson)

  property("a group decodes the progress and standing the ODB encodes"):
    forAll:
      (
        state:    CalculationState,
        progress: Option[GroupProgress],
        standing: GroupStanding,
        strict:   Boolean
      ) =>
        val json = groupJson(calculated(state, progress), calculated(state, standing), strict)
        assertEquals(
          json.as[Group].map(g => (g.strictIntervals, g.progress, g.standing)),
          (
            strict,
            CalculatedValue(state, progress).some,
            CalculatedValue(state, standing).some
          ).asRight
        )

  test("a deleted group has no progress or standing"):
    assertEquals(
      groupJson(Json.Null, Json.Null, false).as[Group].map(g => (g.progress, g.standing)),
      (none, none).asRight
    )
