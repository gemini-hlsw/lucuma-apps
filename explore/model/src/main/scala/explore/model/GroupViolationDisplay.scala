// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import lucuma.core.model.group.GroupConstraintViolation.Waivable

/**
 * What Explore says before the user acts on a violation of a group's constraints. How a violation
 * is described, in Explore and in the ODB's emails, is `GroupViolationView` in lucuma-core.
 */
object GroupViolationDisplay:

  /**
   * What waiving `violation` does, shown before the user confirms. `element` names the rejected
   * element of a `REJECTED_ELEMENT`.
   */
  def waiveConsequence(violation: Waivable, element: String): String =
    violation match
      case Waivable.RejectedElement(_) =>
        s"The group will no longer need $element. Any other violation is still caught."
      case _                           =>
        "The constraint stays as written. This violation will no longer make the group unschedulable. Any other violation is still caught."

  /**
   * What making a group's intervals strict does to its `n` permitted interval misses, shown before
   * the user confirms, above the list of misses.
   */
  def strictConfirmation(n: Int): String =
    if n === 1 then "This miss will block the group:"
    else s"These $n misses will block the group:"

  /**
   * What acknowledging a miss the group's settings let pass does, shown before the user confirms.
   */
  val AcknowledgeConsequence: String =
    "This miss doesn't stop observing. Acknowledging it records that you have seen it."
