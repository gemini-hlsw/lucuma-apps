// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.Order
import cats.syntax.all.*
import lucuma.core.model.Attribution
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.util.Timestamp
import lucuma.core.util.time.format.formatTimestamp

import GroupProgressDisplay.isAcknowledgement

/**
 * How a group's waivers are described in its Waivers section: the state of each, the order they're
 * listed in, and the text around them. A waiver that hasn't been revoked applies only while its
 * violation is found, when the group's progress lists it in `waived`. While the progress is being
 * recalculated, for example just after a waiver is granted, a waiver it doesn't list is Updating
 * rather than Not applying, since the new progress may yet list it.
 */
object GroupWaiverDisplay:

  enum WaiverState(val label: String, val meaning: String):
    case InEffect extends WaiverState("In effect", "The violation is present and accepted.")

    /** A waiver in effect that only acknowledges a miss the group's settings already let pass. */
    case Acknowledged
        extends WaiverState(
          "Acknowledged",
          "The miss is recorded but doesn't block the group, because its intervals aren't strict."
        )

    case NotApplying
        extends WaiverState(
          "Not applying",
          "The violation is no longer found, for example after a constraint edit or a QA rejection. It will apply again if the violation returns."
        )

    /** A waiver the stale progress doesn't list, which the recalculated progress may. */
    case Updating
        extends WaiverState(
          "Updating",
          "The group's progress is being recalculated, so whether this waiver applies isn't known yet."
        )

    case Revoked extends WaiverState("Revoked", "The violation counts against the group again.")

  object WaiverState:
    given Eq[WaiverState] = Eq.fromUniversalEquals

  /**
   * The state of `waiver` of a group with `progress`, whose intervals are `strictIntervals`, and
   * which is `stale` while the ODB recalculates it.
   */
  def state(
    waiver:          GroupConstraintWaiver,
    progress:        GroupProgress,
    strictIntervals: Boolean,
    stale:           Boolean
  ): WaiverState =
    if waiver.revoked.isDefined then WaiverState.Revoked
    else if progress.waived.exists(_.id === waiver.id) then
      if isAcknowledgement(waiver, strictIntervals) then WaiverState.Acknowledged
      else WaiverState.InEffect
    else if stale then WaiverState.Updating
    else WaiverState.NotApplying

  /**
   * The waivers of a group, split as the section lists them.
   *
   * @param active
   *   the waivers that haven't been revoked, newest first
   * @param revoked
   *   the revoked waivers, most recently revoked first
   */
  case class WaiverSections(
    active:  List[(GroupConstraintWaiver, WaiverState)],
    revoked: List[GroupConstraintWaiver]
  ):
    def count(s: WaiverState): Int =
      if s === WaiverState.Revoked then revoked.size else active.count(_._2 === s)

    /** The counts in the section's heading, leaving out states with none. */
    def countsText: String =
      WaiverState.values.toList
        .map(s => (count(s), s.label.toLowerCase))
        .collect { case (n, l) if n > 0 => s"$n $l" }
        .mkString(" · ")

  private val NewestFirst: Ordering[Timestamp] = Order[Timestamp].toOrdering.reverse

  def sections(
    waivers:         List[GroupConstraintWaiver],
    progress:        GroupProgress,
    strictIntervals: Boolean,
    stale:           Boolean
  ): WaiverSections =
    val (revoked, active) = waivers.partition(_.revoked.isDefined)
    WaiverSections(
      active
        .sortBy(_.granted.at)(using NewestFirst)
        .map(w => (w, state(w, progress, strictIntervals, stale))),
      revoked.sortBy(_.revoked.map(_.at))(using Ordering.Option(using NewestFirst))
    )

  /**
   * Who took an action and when, in UTC, then why, for example "u-1a2b · 2026 Nov 18 04:12 UTC · No
   * reason given".
   */
  def attributionText(a: Attribution): String =
    val reason = a.reason.fold("No reason given")(r => s"“${r.value}”")
    s"${a.by.show} · ${formatTimestamp(a.at, none)} · $reason"

  /** What revoking `waiver` does, in the Revoke dialog. */
  def revokeConsequence(waiver: GroupConstraintWaiver, strictIntervals: Boolean): String =
    if isAcknowledgement(waiver, strictIntervals) then
      "The miss stays recorded. It doesn't block the group unless the interval is made strict."
    else "If this violation is still present, the group will become unschedulable again."
