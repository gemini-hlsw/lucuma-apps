// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosShort
import io.circe.Json
import io.circe.syntax.*
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.arb.ArbGroupConstraintWaiver.given
import lucuma.core.model.group.arb.ArbGroupConstraints.given
import lucuma.core.model.group.arb.ArbGroupProgress.given
import lucuma.core.model.group.arb.ArbGroupStanding.given
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.odb.json.groupconstraints.query.given
import lucuma.odb.json.groupprogress.given
import munit.ScalaCheckSuite
import org.scalacheck.Prop.forAll

// Explore's Group reads its constraints, progress, standing and waivers as the ODB writes them.
class GroupDecoderSuite extends ScalaCheckSuite:

  private val GroupId: Group.Id = Group.Id.fromLong(1L).get

  private def groupJson(
    constraints:                GroupConstraints,
    progress:                   Json,
    standing:                   Json,
    waivers:                    Json = Json.arr()
  ): Json =
    Json.obj(
      "id"                -> GroupId.asJson,
      "name"              -> Json.Null,
      "constraints"       -> constraints.asJson,
      "system"            -> false.asJson,
      "calibrationRoles"  -> Json.arr(),
      "parentId"          -> Json.Null,
      "parentIndex"       -> 0.asJson,
      "timeEstimateRange" -> Json.Null,
      "progress"          -> progress,
      "standing"          -> standing,
      "waivers"           -> waivers
    )

  private def calculated[A: io.circe.Encoder](state: CalculationState, value: A): Json =
    Json.obj("calculationState" -> state.asJson, "value" -> value.asJson)

  property("a group decodes the constraints, progress and standing the ODB encodes"):
    forAll:
      (
        constraints: GroupConstraints,
        state:       CalculationState,
        progress:    Option[GroupProgress],
        standing:    GroupStanding
      ) =>
        val json = groupJson(constraints, calculated(state, progress), calculated(state, standing))
        assertEquals(
          json.as[Group].map(g => (g.constraints, g.progress, g.standing)),
          (
            constraints,
            CalculatedValue(state, progress).some,
            CalculatedValue(state, standing).some
          ).asRight
        )

  property("a group decodes its waivers, revoked ones included"):
    forAll: (waivers: List[GroupConstraintWaiver]) =>
      assertEquals(
        groupJson(GroupConstraints.Default, Json.Null, Json.Null, waivers.asJson)
          .as[Group]
          .map(_.waivers),
        waivers.asRight
      )

  test("an OR group requires its minimum, and an AND group has no minimum"):
    val or  = GroupConstraints.Or(PosShort.unsafeFrom(2))
    val and = GroupConstraints.And.Default.copy(strictIntervals = true)
    assertEquals(
      groupJson(or, Json.Null, Json.Null)
        .as[Group]
        .map(g => (g.isAnd, g.minimumRequired, g.strictIntervals)),
      (false, PosShort.unsafeFrom(2).some, false).asRight
    )
    assertEquals(
      groupJson(and, Json.Null, Json.Null)
        .as[Group]
        .map(g => (g.isAnd, g.minimumRequired, g.strictIntervals)),
      (true, none, true).asRight
    )

  test("a deleted group has no progress or standing"):
    assertEquals(
      groupJson(GroupConstraints.Default, Json.Null, Json.Null)
        .as[Group]
        .map(g => (g.progress, g.standing)),
      (none, none).asRight
    )
