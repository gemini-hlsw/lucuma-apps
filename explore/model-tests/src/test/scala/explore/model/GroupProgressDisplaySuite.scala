// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.data.NonEmptyList
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import explore.model.GroupProgressDisplay.*
import explore.model.display.given
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.Site
import lucuma.core.model.Attribution
import lucuma.core.model.ObservingNight
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.syntax.display.*
import lucuma.core.util.Timestamp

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
    assertEquals(GroupProgress.Empty.count, None)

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
