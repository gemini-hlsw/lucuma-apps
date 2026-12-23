// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import explore.model.GroupViolationDisplay.*
import lucuma.core.model.group.GroupConstraintViolation.Waivable

class GroupViolationDisplaySuite extends munit.FunSuite:

  private val ObsId: Observation.Id = Observation.Id.fromLong(1L).get

  test("waiving a rejection says the group will no longer need the element"):
    assertEquals(
      waiveConsequence(Waivable.RejectedElement(ObsId.asRight), "o-102"),
      "The group will no longer need o-102. Any other violation is still caught."
    )
    assert(waiveConsequence(Waivable.Order(ObsId.asRight), "o-102").startsWith("The constraint"))

  test("making intervals strict says how many misses will block the group"):
    assertEquals(strictConfirmation(1), "This miss will block the group:")
    assertEquals(strictConfirmation(2), "These 2 misses will block the group:")

  test("acknowledging a miss says it doesn't stop observing"):
    assertEquals(
      AcknowledgeConsequence,
      "This miss doesn't stop observing. Acknowledging it records that you have seen it."
    )
