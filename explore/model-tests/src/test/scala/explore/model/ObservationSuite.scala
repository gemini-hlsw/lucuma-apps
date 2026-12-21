// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Order.given
import cats.kernel.laws.discipline.EqTests
import cats.syntax.all.*
import crystal.Pot
import eu.timepit.refined.types.numeric.NonNegShort
import explore.model.arb.ArbObservation
import io.circe.parser.parse
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.arb.ArbGroupStanding.given
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.schemas.model.BasicConfiguration
import lucuma.schemas.model.ObservingMode
import munit.DisciplineSuite
import org.scalacheck.Prop.*

import scala.collection.immutable.SortedMap

class ObservationSuite extends DisciplineSuite:
  import ArbObservation.given

  checkAll("Eq[Observation]", EqTests[Observation].eqv)

  property("a suspended observation is ongoing, and so executed"):
    forAll: (obs: Observation, state: ObservationWorkflowState) =>
      val o = Observation.workflowState.replace(state)(obs)
      assertEquals(
        o.isOngoing,
        state === ObservationWorkflowState.Ongoing || state === ObservationWorkflowState.Suspended
      )
      assertEquals(o.isExecuted, o.isOngoing || state === ObservationWorkflowState.Completed)

  private def decodeModes(json: String) =
    Observation.decodeObservingModes(parse(json).toOption.get.hcursor)

  test("a summary-only daytime calibration mode is pending"):
    assertEquals(
      decodeModes("""{ "daytimeCalibration": { "instrument": "GMOS_NORTH" } }"""),
      Right((BasicConfiguration.DaytimeCalibration(Instrument.GmosNorth).some, Pot.Pending))
    )

  test("a hydrated daytime calibration mode is ready"):
    assertEquals(
      decodeModes(
        """{ "daytimeCalibration": { "instrument": "GMOS_NORTH", "calibrationSets": [] } }"""
      ),
      Right(
        (BasicConfiguration.DaytimeCalibration(Instrument.GmosNorth).some,
         Pot.Ready(ObservingMode.DaytimeCalibration(Instrument.GmosNorth, Nil).some)
        )
      )
    )

  test("a GHOST daytime calibration mode carries its resolution mode"):
    assertEquals(
      decodeModes(
        """{ "daytimeCalibration": { "instrument": "GHOST", "calibrationSets": [], "ghost": { "resolutionMode": "HIGH" } } }"""
      ).map(_._2),
      Right(
        Pot.Ready(
          ObservingMode
            .DaytimeCalibration(Instrument.Ghost, Nil, GhostResolutionMode.High.some)
            .some
        )
      )
    )

  test("a GNIRS daytime calibration mode carries its well depth"):
    assertEquals(
      decodeModes(
        """{ "daytimeCalibration": { "instrument": "GNIRS", "calibrationSets": [], "ghost": null, "gnirs": { "wellDepth": "DEEP" } } }"""
      ).map(_._2),
      Right(
        Pot.Ready(
          ObservingMode
            .DaytimeCalibration(Instrument.Gnirs, Nil, none, GnirsWellDepth.Deep.some)
            .some
        )
      )
    )

  test("a daytime calibration mode of another instrument has a null ghost block"):
    assertEquals(
      decodeModes(
        """{ "daytimeCalibration": { "instrument": "GMOS_NORTH", "calibrationSets": [], "ghost": null } }"""
      ).map(_._2),
      Right(Pot.Ready(ObservingMode.DaytimeCalibration(Instrument.GmosNorth, Nil).some))
    )

  private val GroupId: Group.Id = Group.Id.fromLong(1L).get

  private def group(standing: CalculatedValue[GroupStanding]): Group =
    Group(
      GroupId,
      none,
      GroupConstraints.Default,
      false,
      Nil,
      none,
      NonNegShort.unsafeFrom(0),
      none,
      none,
      standing.some,
      Nil
    )

  property("an observation outside any group is viable and ready"):
    forAll: (obs: Observation) =>
      assertEquals(
        Observation.groupId.replace(none)(obs).groupStanding(SortedMap.empty),
        CalculatedValue[GroupStanding](CalculationState.Ready, GroupStanding.Viable).some
      )

  property("a grouped observation stands as its group does, however far it's calculated"):
    forAll: (obs: Observation, state: CalculationState, standing: GroupStanding) =>
      val calculated = CalculatedValue(state, standing)
      assertEquals(
        Observation.groupId
          .replace(GroupId.some)(obs)
          .groupStanding(SortedMap(GroupId -> group(calculated))),
        calculated.some
      )

  property("an observation whose group isn't loaded has no standing"):
    forAll: (obs: Observation) =>
      assertEquals(Observation.groupId.replace(GroupId.some)(obs).groupStanding(SortedMap.empty),
                   none
      )
