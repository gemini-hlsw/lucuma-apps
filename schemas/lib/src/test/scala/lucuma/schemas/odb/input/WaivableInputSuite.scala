// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb.input

import cats.syntax.all.*
import io.circe.literal.*
import io.circe.syntax.*
import lucuma.core.enums.Site
import lucuma.core.model.Group
import lucuma.core.model.Observation
import lucuma.core.model.ObservingNight
import lucuma.core.model.group.GroupConstraintViolation.Waivable

import java.time.LocalDate

// A waivable violation is sent as the ODB identifies it: its code, and its element or its night.
class WaivableInputSuite extends munit.FunSuite:

  private val ObsId: Observation.Id = Observation.Id.fromLong(1L).get
  private val SubId: Group.Id       = Group.Id.fromLong(2L).get
  private val Night: ObservingNight =
    ObservingNight.fromSiteAndLocalDate(Site.GS, LocalDate.of(2026, 11, 21))

  test("an element's violation sends the element"):
    assertEquals(
      Waivable.RejectedElement(ObsId.asRight).toInput.asJson,
      json"""{ "code": "REJECTED_ELEMENT", "element": { "observationId": "o-1" } }"""
    )
    assertEquals(
      Waivable.Order(SubId.asLeft).toInput.asJson,
      json"""{ "code": "ORDER", "element": { "groupId": "g-2" } }"""
    )

  test("a night's violation sends the night, by the date it ends"):
    assertEquals(
      Waivable.ObservationsPerNightMaximum(Night).toInput.asJson,
      json"""{
        "code": "OBSERVATIONS_PER_NIGHT_MAXIMUM",
        "night": { "site": "GS", "date": "2026-11-21" }
      }"""
    )
