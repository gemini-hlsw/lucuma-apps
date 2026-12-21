// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosInt
import explore.model.GroupProgressDisplay.*
import explore.model.arb.ArbObservation.given
import explore.model.display.given
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.Site
import lucuma.core.model.Attribution
import lucuma.core.model.ObservingNight
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.GroupWindow
import lucuma.core.syntax.display.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import org.scalacheck.Arbitrary.arbitrary

import java.time.Duration
import java.time.Instant
import java.time.LocalDate

class GroupProgressDisplaySuite extends munit.FunSuite:

  private val GroupId: Group.Id     = Group.Id.fromLong(1L).get
  private val ObsId: Observation.Id = Observation.Id.fromLong(1L).get
  private val Granted: Attribution  =
    Attribution(User.Id.fromLong(1L).get, Timestamp.Min, None)
  private val Two: NonNegInt        = NonNegInt.unsafeFrom(2)
  private val Three: PosInt         = PosInt.unsafeFrom(3)
  private val Zero: NonNegInt       = NonNegInt.MinValue
  private val ThreeDone: NonNegInt  = NonNegInt.unsafeFrom(3)

  private def waiver(id: Long, violation: GroupConstraintViolation.Waivable) =
    GroupConstraintWaiver(GroupConstraintWaiver.Id.fromLong(id).get,
                          GroupId,
                          violation,
                          Granted,
                          None
    )

  private val minimumIntervalWaiver =
    waiver(1L, GroupConstraintViolation.Waivable.MinimumInterval(Right(ObsId)))
  private val maximumIntervalWaiver =
    waiver(2L, GroupConstraintViolation.Waivable.MaximumInterval(Right(ObsId)))
  private val orderWaiver           =
    waiver(3L, GroupConstraintViolation.Waivable.Order(Right(ObsId)))
  private val rejectionWaiver       =
    waiver(5L, GroupConstraintViolation.Waivable.RejectedElement(Right(ObsId)))

  private val waivedProgress: GroupProgress =
    GroupProgress.Complete(ThreeDone,
                           Three,
                           waived = List(minimumIntervalWaiver, maximumIntervalWaiver, orderWaiver)
    )

  private def night(site: Site, end: String): ObservingNight =
    ObservingNight.fromSiteAndLocalDate(site, LocalDate.parse(end))

  test("a night shows its site and both dates"):
    assertEquals(formatNight(night(Site.GN, "2026-11-21")), "Gemini North, night of 2026 Nov 20–21")
    assertEquals(formatNight(night(Site.GS, "2026-03-05")), "Gemini South, night of 2026 Mar 4–5")

  test("a night across two months names both months"):
    assertEquals(formatNight(night(Site.GS, "2026-12-01")),
                 "Gemini South, night of 2026 Nov 30–Dec 1"
    )

  test("a night across two years names both years"):
    assertEquals(formatNight(night(Site.GN, "2027-01-01")),
                 "Gemini North, night of 2026 Dec 31–2027 Jan 1"
    )

  test("the status labels"):
    assertEquals(
      GroupStatus.values.toList.map(_.shortName),
      List("Empty", "Not started", "In progress", "Complete", "Can't complete")
    )

  test("an empty group has no count"):
    assertEquals(GroupProgress.Empty().count, None)

  test("an empty group says whether waived rejections emptied it"):
    assertEquals(
      GroupProgress.Empty().explanation,
      "Nothing to observe. Inactive observations, daytime calibrations and empty subgroups don't count."
    )
    assertEquals(
      GroupProgress.Empty(List(rejectionWaiver)).explanation,
      "Nothing left to observe. Every element was rejected in QA, and the rejections are waived."
    )

  test("every other status counts complete out of required"):
    assertEquals(GroupProgress.Pending(Three).count, Some("0 / 3"))
    assertEquals(GroupProgress.Ongoing(Two, Three, None).count, Some("2 / 3"))
    assertEquals(GroupProgress.Complete(ThreeDone, Three).count, Some("3 / 3"))
    assertEquals(
      GroupProgress
        .Unschedulable(Zero,
                       Three,
                       NonEmptyList.one(GroupConstraintViolation.Unwaivable.InsufficientElements)
        )
        .count,
      Some("0 / 3")
    )

  test("the status in words gives the count, except for an empty group"):
    assertEquals(GroupProgress.Empty().statusInWords, "Empty")
    assertEquals(GroupProgress.Pending(Three).statusInWords, "Not started · 0 of 3 complete")
    assertEquals(GroupProgress.Ongoing(Two, Three, None).statusInWords,
                 "In progress · 2 of 3 complete"
    )
    assertEquals(GroupProgress.Complete(ThreeDone, Three).statusInWords,
                 "Complete · 3 of 3 complete"
    )
    assertEquals(
      GroupProgress
        .Unschedulable(Two,
                       Three,
                       NonEmptyList.one(GroupConstraintViolation.Unwaivable.InsufficientElements)
        )
        .statusInWords,
      "Can't complete · 2 of 3 complete"
    )

  test("violation and waiver counts in words"):
    assertEquals(violationsText(1), "1 violation")
    assertEquals(violationsText(2), "2 violations")
    assertEquals(waiversInEffectText(1), "1 waiver in effect")
    assertEquals(waiversInEffectText(3), "3 waivers in effect")
    assertEquals(missesText(1), "1 interval miss recorded, not blocking")
    assertEquals(missesText(2), "2 interval misses recorded, not blocking")

  test("an ongoing group's explanation gives its count"):
    assertEquals(GroupProgress.Ongoing(Two, Three, None).explanation, "2 of 3 complete.")

  test("interval waivers in a group whose intervals aren't strict are acknowledgements"):
    assert(isAcknowledgement(minimumIntervalWaiver, strictIntervals = false))
    assert(isAcknowledgement(maximumIntervalWaiver, strictIntervals = false))
    assertEquals(waiversInEffect(waivedProgress, strictIntervals = false), List(orderWaiver))

  test("interval waivers in a group whose intervals are strict are in effect"):
    assert(!isAcknowledgement(minimumIntervalWaiver, strictIntervals = true))
    assertEquals(waiversInEffect(waivedProgress, strictIntervals = true).size, 3)

  test("other waivers are always in effect"):
    assert(!isAcknowledgement(orderWaiver, strictIntervals = false))
    assert(!isAcknowledgement(orderWaiver, strictIntervals = true))

  private def at(s: String): Timestamp = Timestamp.unsafeFromInstant(Instant.parse(s))

  private val Now: Timestamp = at("2026-11-22T10:00:00Z")

  private def hours(h: Long): Timestamp =
    Timestamp.unsafeFromInstant(Now.toInstant.plus(Duration.ofHours(h)))

  private def interval(start: Timestamp, end: Timestamp): TimestampInterval =
    TimestampInterval.between(start, end)

  test("a duration shows its two largest units"):
    assertEquals(formatDuration(Duration.ofSeconds(30)), "< 1 min")
    assertEquals(formatDuration(Duration.ofMinutes(45)), "45 min")
    assertEquals(formatDuration(Duration.ofHours(5)), "5 h")
    assertEquals(formatDuration(Duration.ofMinutes(200)), "3 h 20 min")
    assertEquals(formatDuration(Duration.ofHours(195).plusMinutes(10)), "8 d 3 h")

  test("site time zone abbreviations"):
    assertEquals(zoneAbbreviation(Site.GN, Instant.parse("2026-07-01T00:00:00Z")), "HST")
    assertEquals(zoneAbbreviation(Site.GS, Instant.parse("2026-07-01T00:00:00Z")), "CLT")
    assertEquals(zoneAbbreviation(Site.GS, Instant.parse("2026-01-15T00:00:00Z")), "CLST")

  test("a time shows in UTC and in the site's time"):
    val t = at("2026-11-22T06:30:00Z")
    assertEquals(formatTimestamp(t, Site.GN.some), "2026 Nov 22 06:30 UTC (Nov 21 20:30 HST)")
    assertEquals(formatTimestamp(t, none), "2026 Nov 22 06:30 UTC")

  test("a target window that hasn't ended"):
    val window = interval(hours(2), hours(5))
    assertEquals(
      NextWindowView(GroupWindow(window.some, window), Now),
      NextWindowView.Target(hours(2), hours(5).some, notStrict = false)
    )

  test("a target window narrower than the allowed one isn't strict"):
    val view =
      NextWindowView(GroupWindow(interval(hours(2), hours(5)).some, interval(Now, hours(9))), Now)
    assertEquals(view, NextWindowView.Target(hours(2), hours(5).some, notStrict = true))

  test("a target window with no end"):
    val window = interval(hours(2), Timestamp.Max)
    assertEquals(
      NextWindowView(GroupWindow(window.some, window), Now),
      NextWindowView.Target(hours(2), none, notStrict = false)
    )

  test("a target window that has ended is overdue"):
    val view =
      NextWindowView(
        GroupWindow(interval(hours(-5), hours(-2)).some, interval(hours(-5), hours(9))),
        Now
      )
    assertEquals(view, NextWindowView.Overdue(Duration.ofHours(2), hours(9).some))

  test("an overdue window with no allowed end can be observed at any time"):
    val view =
      NextWindowView(
        GroupWindow(interval(hours(-5), hours(-2)).some, interval(hours(-5), Timestamp.Max)),
        Now
      )
    assertEquals(view, NextWindowView.Overdue(Duration.ofHours(2), none))
    assertEquals(view.endsIn(Now), none)

  test("with no target window, an allowed end makes the next observation due"):
    assertEquals(
      NextWindowView(GroupWindow(none, interval(Now, hours(3))), Now),
      NextWindowView.DueBy(hours(3))
    )

  test("with no target window and no allowed end, the next observation is possible later"):
    assertEquals(
      NextWindowView(GroupWindow(none, interval(hours(30), Timestamp.Max)), Now),
      NextWindowView.PossibleFrom(hours(30))
    )

  test("a window ending within a day counts down"):
    assertEquals(
      NextWindowView.Target(hours(1), hours(5).some, false).endsIn(Now),
      Duration.ofHours(5).some
    )
    assertEquals(NextWindowView.Target(hours(1), hours(30).some, false).endsIn(Now), none)
    assertEquals(NextWindowView.Target(hours(1), none, false).endsIn(Now), none)
    assertEquals(NextWindowView.DueBy(hours(3)).endsIn(Now), Duration.ofHours(3).some)

  test("an overdue window counts down to the allowed end"):
    assertEquals(
      NextWindowView.Overdue(Duration.ofHours(2), hours(5).some).endsIn(Now),
      Duration.ofHours(5).some
    )
    assertEquals(NextWindowView.Overdue(Duration.ofHours(2), hours(30).some).endsIn(Now), none)

  private def completedObs(qa: Option[ObservationQaState]): Observation =
    Observation.workflowState
      .replace(ObservationWorkflowState.Completed)
      .andThen(Observation.qa.replace(ObservationQa(qa, none)))
      .andThen(Observation.reference.replace(none))
      .andThen(Observation.calibrationRole.replace(none))(arbitrary[Observation].sample.get)

  private def subgroup(progress: GroupProgress): Group =
    Group(
      Group.Id.fromLong(2L).get,
      none,
      GroupConstraints.Default,
      false,
      Nil,
      GroupId.some,
      NonNegShort.unsafeFrom(0),
      none,
      CalculatedValue(CalculationState.Ready, progress.some).some,
      none,
      Nil
    )

  private def ongoing(completed: Int): GroupProgress =
    GroupProgress.Ongoing(NonNegInt.unsafeFrom(completed), PosInt.unsafeFrom(5), none)

  test("no explanation when the count matches what the children show"):
    val children = List(
      completedObs(ObservationQaState.Pass.some).asLeft,
      subgroup(GroupProgress.Complete(Two, PosInt.unsafeFrom(2))).asRight
    )
    assertEquals(countExplanation(ongoing(2), children), none)

  test("a completed observation rejected in QA doesn't count"):
    val failed      = completedObs(ObservationQaState.Fail.some)
    val explanation = countExplanation(
      ongoing(1),
      List(completedObs(none).asLeft, failed.asLeft)
    )
    assertEquals(
      explanation.map(_.lines),
      List(
        "2 complete; 1 count toward the group.",
        s"${failed.id.show} doesn't count: rejected in QA (Fail)."
      ).some
    )

  test("a rejected observation whose rejection is waived is no longer needed"):
    val failed      = completedObs(ObservationQaState.Fail.some)
    val progress    = GroupProgress.Complete(
      NonNegInt.unsafeFrom(1),
      PosInt.unsafeFrom(1),
      List(waiver(4L, GroupConstraintViolation.Waivable.RejectedElement(failed.id.asRight)))
    )
    val explanation = countExplanation(progress, List(completedObs(none).asLeft, failed.asLeft))
    assertEquals(
      explanation.map(_.lines),
      List(
        "2 complete; 1 count toward the group.",
        s"${failed.id.show} doesn't count: rejected in QA (Fail), and waived, so the group no longer needs it."
      ).some
    )

  test("a difference QA doesn't explain gets the general reason"):
    val explanation = countExplanation(
      ongoing(1),
      List(completedObs(none).asLeft, completedObs(ObservationQaState.Pass.some).asLeft)
    )
    assertEquals(
      explanation.map(_.lines),
      List(
        "2 complete; 1 count toward the group.",
        "Some completions don't count: out of order, after the group was complete, or marked complete without being observed."
      ).some
    )

  test("a completed daytime calibration isn't counted as complete"):
    val dayCal   = Observation.calibrationRole.replace(CalibrationRole.DaytimeFlat.some)(
      completedObs(ObservationQaState.Pass.some)
    )
    val children = List(completedObs(ObservationQaState.Pass.some).asLeft, dayCal.asLeft)
    assertEquals(countExplanation(ongoing(1), children), none)

  test("a viable standing, or one the group decides itself, says nothing"):
    val g = subgroup(ongoing(1))
    assertEquals(ancestorStanding(g, GroupStanding.Viable), none)
    assertEquals(ancestorStanding(g, GroupStanding.Complete(g.id)), none)

  test("a complete parent makes the group no longer needed"):
    assertEquals(
      ancestorStanding(subgroup(ongoing(1)), GroupStanding.Complete(GroupId)),
      AncestorStanding("No longer needed: parent group ", GroupId, " is complete.", true).some
    )

  test("an unschedulable group further up makes the group no longer schedulable"):
    val grandparent = Group.Id.fromLong(99L).get
    assertEquals(
      ancestorStanding(subgroup(ongoing(1)), GroupStanding.Unschedulable(grandparent)),
      AncestorStanding(
        "No longer schedulable: enclosing group ",
        grandparent,
        " can't be completed.",
        false
      ).some
    )
