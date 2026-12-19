// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import lucuma.core.enums.ObservationQaState
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Unwaivable
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraints
import lucuma.core.util.TimeSpan

import GroupProgressDisplay.formatDuration
import GroupProgressDisplay.formatNight

/**
 * How a violation of a group's constraints is described: its message, the element it names, and
 * what can be done about it. The messages follow the catalog in the group progress epic (sc-11825).
 */
object GroupViolationDisplay:

  /**
   * A violation as shown to the user. The message is `before`, then the element it names, if any,
   * then `after`, so that the element can be shown as a link.
   *
   * @param howToFix
   *   what to do about a violation that can't be waived
   * @param hint
   *   advice shown with the message, for a violation that can be waived
   * @param waivable
   *   the violation, when it can be waived
   */
  case class ViolationView(
    before:   String,
    element:  Option[Either[Group.Id, Observation.Id]],
    after:    String,
    howToFix: Option[String],
    hint:     Option[String],
    waivable: Option[Waivable]
  ):
    /** The message, with the element named by `name`. */
    def message(name: Either[Group.Id, Observation.Id] => String): String =
      before + element.foldMap(name) + after

  private def interval(t: Option[TimeSpan], otherwise: String): String =
    t.fold(otherwise)(t => formatDuration(t.toDuration))

  /**
   * How to show `violation` of a group with `constraints`. `qaState` gives the QA state of a
   * rejected observation.
   */
  def view(
    violation:   GroupConstraintViolation,
    constraints: GroupConstraints,
    qaState:     Observation.Id => Option[ObservationQaState]
  ): ViolationView =
    val and = constraints.fold(_.some, _ => none)

    def waivable(
      w:      Waivable,
      before: String,
      e:      Option[Either[Group.Id, Observation.Id]],
      after:  String,
      hint:   Option[String] = none
    ): ViolationView =
      ViolationView(before, e, after, none, hint, w.some)

    def unwaivable(
      before:   String,
      e:        Option[Either[Group.Id, Observation.Id]],
      after:    String,
      howToFix: String
    ): ViolationView =
      ViolationView(before, e, after, howToFix.some, none, none)

    violation match
      case w @ Waivable.Order(e)                        =>
        waivable(w, "", e.some, " completed before an earlier element in this ordered group.")
      case w @ Waivable.MinimumInterval(e)              =>
        val min = interval(and.flatMap(_.minimumInterval), "the minimum interval")
        waivable(w, s"The next observation started less than $min after ", e.some, " completed.")
      case w @ Waivable.MaximumInterval(e)              =>
        val max = interval(and.flatMap(_.maximumInterval), "the maximum interval")
        waivable(w, s"The next observation didn't complete within $max of ", e.some, ".")
      case w @ Waivable.SameNight(n)                    =>
        waivable(
          w,
          s"Observations completed on ${formatNight(n)}, but the group wasn't finished that night.",
          none,
          ""
        )
      case w @ Waivable.ObservationsPerNightMinimum(n)  =>
        val min = and
          .flatMap(_.minimumObservationsPerNight)
          .fold("the minimum number of")(_.value.toString)
        waivable(w, s"Fewer than $min observations completed on ${formatNight(n)}.", none, "")
      case w @ Waivable.ObservationsPerNightMaximum(n)  =>
        val max = and
          .flatMap(_.maximumObservationsPerNight)
          .fold("the maximum number of")(_.value.toString)
        waivable(w, s"More than $max observations completed on ${formatNight(n)}.", none, "")
      case w @ Waivable.RejectedElement(e @ Right(oid)) =>
        val state = qaState(oid).fold("")(s => s" (${s.name})")
        waivable(
          w,
          "",
          e.some,
          s" was rejected in QA$state, so it can't count toward this group.",
          "Waive this if the group no longer needs it. To replace it, add a new observation to the group, then waive this one.".some
        )
      case w @ Waivable.RejectedElement(e @ Left(_))    =>
        waivable(
          w,
          "Every element of subgroup ",
          e.some,
          " was rejected in QA.",
          "Waive this if the group no longer needs it, or open the subgroup and waive its rejections there.".some
        )
      case Unwaivable.SameNightMultipleSites            =>
        unwaivable(
          "This same-night group has observations at both Gemini North and Gemini South.",
          none,
          "",
          "Move all observations to one site, or turn off “same night”."
        )
      case Unwaivable.ObservationsPerNightMultipleSites =>
        unwaivable(
          "Per-night limits need all observations at one site, but this group uses both.",
          none,
          "",
          "Move all observations to one site, or remove the per-night limits."
        )
      case Unwaivable.InsufficientElements              =>
        val minimum = constraints.fold(_ => none, _.minimumRequired.value.some)
        unwaivable(
          minimum.fold("Too few observations remain to complete this group.")(n =>
            s"Too few observations remain to reach this group's minimum of $n."
          ),
          none,
          "",
          "Add or reactivate observations, or lower the minimum required."
        )
      case Unwaivable.SubgroupUnschedulable(g)          =>
        unwaivable(
          "Subgroup ",
          g.asLeft.some,
          " can no longer be completed. This group clears once its violations are waived or fixed.",
          "Open the subgroup and waive or fix its violations."
        )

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
