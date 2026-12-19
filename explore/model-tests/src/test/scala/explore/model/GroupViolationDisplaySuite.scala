// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosShort
import explore.model.GroupViolationDisplay.*
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.Site
import lucuma.core.model.ObservingNight
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Unwaivable
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraints
import lucuma.core.util.TimeSpan

import java.time.Duration
import java.time.LocalDate

class GroupViolationDisplaySuite extends munit.FunSuite:

  private val ObsId: Observation.Id = Observation.Id.fromLong(1L).get
  private val SubId: Group.Id       = Group.Id.fromLong(2L).get
  private val Night: ObservingNight =
    ObservingNight.fromSiteAndLocalDate(Site.GN, LocalDate.of(2026, 11, 21))

  private val and: GroupConstraints.And =
    GroupConstraints.And.Default.copy(
      minimumInterval = TimeSpan.fromDuration(Duration.ofHours(3)),
      maximumInterval = TimeSpan.fromDuration(Duration.ofDays(2)),
      minimumObservationsPerNight = PosShort.unsafeFrom(2).some,
      maximumObservationsPerNight = PosShort.unsafeFrom(4).some
    )

  private val or: GroupConstraints = GroupConstraints.Or(PosShort.unsafeFrom(3))

  private def name(e: Either[Group.Id, Observation.Id]): String =
    e.fold(_ => "Pairs", _ => "o-102")

  private def message(
    v:           GroupConstraintViolation,
    constraints: GroupConstraints = and,
    qa:          Option[ObservationQaState] = none
  ): String =
    view(v, constraints, _ => qa).message(name)

  test("an order violation names the element"):
    assertEquals(
      message(Waivable.Order(ObsId.asRight)),
      "o-102 completed before an earlier element in this ordered group."
    )

  test("interval violations give the group's limits"):
    assertEquals(
      message(Waivable.MinimumInterval(ObsId.asRight)),
      "The next observation started less than 3 h after o-102 completed."
    )
    assertEquals(
      message(Waivable.MaximumInterval(ObsId.asRight)),
      "The next observation didn't complete within 2 d of o-102."
    )

  test("interval violations fall back to naming the limit when it's gone"):
    assertEquals(
      message(Waivable.MaximumInterval(ObsId.asRight), GroupConstraints.And.Default),
      "The next observation didn't complete within the maximum interval of o-102."
    )

  test("night violations name the night and give the per-night limits"):
    assertEquals(
      message(Waivable.SameNight(Night)),
      "Observations completed on Gemini North, night of 2026 Nov 20–21, but the group wasn't finished that night."
    )
    assertEquals(
      message(Waivable.ObservationsPerNightMinimum(Night)),
      "Fewer than 2 observations completed on Gemini North, night of 2026 Nov 20–21."
    )
    assertEquals(
      message(Waivable.ObservationsPerNightMaximum(Night), GroupConstraints.And.Default),
      "More than the maximum number of observations completed on Gemini North, night of 2026 Nov 20–21."
    )

  test("a rejected observation gives its QA state and how to replace it"):
    val v = view(Waivable.RejectedElement(ObsId.asRight), and, _ => ObservationQaState.Fail.some)
    assertEquals(
      v.message(name),
      "o-102 was rejected in QA (Fail), so it can't count toward this group."
    )
    assertEquals(v.element, ObsId.asRight.some)
    assert(v.hint.exists(_.contains("add a new observation to the group, then waive this one")))
    assertEquals(v.howToFix, none)

  test("a rejected subgroup says all of its elements were rejected"):
    val v = view(Waivable.RejectedElement(SubId.asLeft), and, _ => none)
    assertEquals(v.message(name), "Every element of subgroup Pairs was rejected in QA.")
    assert(v.hint.exists(_.contains("open the subgroup and waive its rejections")))

  test("too few elements gives the OR group's minimum and how to fix it"):
    val v = view(Unwaivable.InsufficientElements, or, _ => none)
    assertEquals(v.message(name), "Too few observations remain to reach this group's minimum of 3.")
    assertEquals(v.howToFix, "Add or reactivate observations, or lower the minimum required.".some)

  test("an unschedulable subgroup links to it and says how the parent clears"):
    val v = view(Unwaivable.SubgroupUnschedulable(SubId), and, _ => none)
    assertEquals(v.element, SubId.asLeft.some)
    assertEquals(
      v.message(name),
      "Subgroup Pairs can no longer be completed. This group clears once its violations are waived or fixed."
    )

  test("waivable violations offer a waiver, and the others how to fix them"):
    val waivable   = List(
      Waivable.Order(ObsId.asRight),
      Waivable.MinimumInterval(ObsId.asRight),
      Waivable.MaximumInterval(ObsId.asRight),
      Waivable.SameNight(Night),
      Waivable.ObservationsPerNightMinimum(Night),
      Waivable.ObservationsPerNightMaximum(Night),
      Waivable.RejectedElement(ObsId.asRight)
    )
    val unwaivable = List(
      Unwaivable.SameNightMultipleSites,
      Unwaivable.ObservationsPerNightMultipleSites,
      Unwaivable.InsufficientElements,
      Unwaivable.SubgroupUnschedulable(SubId)
    )
    waivable.foreach: w =>
      val v = view(w, and, _ => none)
      assertEquals(v.waivable, w.some)
      assertEquals(v.howToFix, none)
    unwaivable.foreach: u =>
      val v = view(u, or, _ => none)
      assertEquals(v.waivable, none)
      assert(v.howToFix.isDefined)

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
