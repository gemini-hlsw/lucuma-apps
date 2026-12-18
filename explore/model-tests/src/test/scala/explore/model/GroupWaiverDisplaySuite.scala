// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.GroupWaiverDisplay.*
import lucuma.core.model.Attribution
import lucuma.core.model.User
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.util.Timestamp

import java.time.Instant

class GroupWaiverDisplaySuite extends munit.FunSuite:

  private val GroupId: Group.Id     = Group.Id.fromLong(1L).get
  private val ObsId: Observation.Id = Observation.Id.fromLong(0x102L).get
  private val UserId: User.Id       = User.Id.fromLong(0x1a2bL).get

  private def at(s: String): Timestamp = Timestamp.unsafeFromInstant(Instant.parse(s))

  private def attribution(s: String, reason: Option[String] = none): Attribution =
    Attribution(UserId, at(s), reason.map(NonEmptyString.unsafeFrom))

  private def waiver(
    id:        Long,
    violation: Waivable = Waivable.Order(ObsId.asRight),
    granted:   String = "2026-11-18T04:12:00Z",
    revoked:   Option[String] = none
  ): GroupConstraintWaiver =
    GroupConstraintWaiver(
      GroupConstraintWaiver.Id.fromLong(id).get,
      GroupId,
      violation,
      attribution(granted),
      revoked.map(attribution(_))
    )

  private def ongoing(waived: GroupConstraintWaiver*): GroupProgress =
    GroupProgress.Ongoing(NonNegInt.unsafeFrom(1), PosInt.unsafeFrom(3), none, waived.toList)

  private val Order    = waiver(1)
  private val Interval = waiver(2, Waivable.MaximumInterval(ObsId.asRight))

  test("a waiver the progress lists is in effect"):
    assertEquals(state(Order, ongoing(Order), strictIntervals = true, stale = false),
                 WaiverState.InEffect
    )

  test("an interval waiver in a group whose intervals aren't strict is an acknowledgement"):
    assertEquals(state(Interval, ongoing(Interval), strictIntervals = false, stale = false),
                 WaiverState.Acknowledged
    )
    assertEquals(state(Interval, ongoing(Interval), strictIntervals = true, stale = false),
                 WaiverState.InEffect
    )

  test("a waiver the progress doesn't list is not applying"):
    assertEquals(state(Order, ongoing(), strictIntervals = true, stale = false),
                 WaiverState.NotApplying
    )

  test("while the progress is stale, a waiver it doesn't list yet is updating"):
    val granted = waiver(3)
    assertEquals(state(granted, ongoing(Order), strictIntervals = true, stale = true),
                 WaiverState.Updating
    )
    assertEquals(state(Order, ongoing(Order), strictIntervals = true, stale = true),
                 WaiverState.InEffect
    )
    assertEquals(
      sections(List(Order, granted),
               ongoing(Order),
               strictIntervals = true,
               stale = true
      ).countsText,
      "1 in effect · 1 updating"
    )

  test("a revoked waiver is revoked, whatever the progress says"):
    val revoked = waiver(3, revoked = "2026-11-19T00:00:00Z".some)
    assertEquals(state(revoked, ongoing(revoked), strictIntervals = true, stale = false),
                 WaiverState.Revoked
    )

  test("active waivers are newest first, and revoked ones most recently revoked first"):
    val older       = waiver(1, granted = "2026-11-10T00:00:00Z")
    val newer       = waiver(2, granted = "2026-11-12T00:00:00Z")
    val revokedLong =
      waiver(3, granted = "2026-11-01T00:00:00Z", revoked = "2026-11-02T00:00:00Z".some)
    val revokedLate =
      waiver(4, granted = "2026-11-01T00:00:00Z", revoked = "2026-11-05T00:00:00Z".some)
    val s           =
      sections(List(older, revokedLong, newer, revokedLate),
               ongoing(older),
               strictIntervals = true,
               stale = false
      )
    assertEquals(
      s.active,
      List(newer -> WaiverState.NotApplying, older -> WaiverState.InEffect)
    )
    assertEquals(s.revoked, List(revokedLate, revokedLong))

  test("the counts leave out states with none"):
    val revoked = waiver(3, revoked = "2026-11-19T00:00:00Z".some)
    val s       = sections(List(Order, Interval, revoked),
                     ongoing(Order),
                     strictIntervals = true,
                     stale = false
    )
    assertEquals(s.countsText, "1 in effect · 1 not applying · 1 revoked")
    assertEquals(
      sections(List(Interval),
               ongoing(Interval),
               strictIntervals = false,
               stale = false
      ).countsText,
      "1 acknowledged"
    )

  test("an attribution gives the user, the time in UTC and the reason"):
    assertEquals(
      attributionText(attribution("2026-11-18T04:12:00Z", "Weather forced the reorder.".some)),
      "u-1a2b · 2026 Nov 18 04:12 UTC · “Weather forced the reorder.”"
    )
    assertEquals(
      attributionText(attribution("2026-11-12T22:40:00Z")),
      "u-1a2b · 2026 Nov 12 22:40 UTC · No reason given"
    )

  test("revoking an acknowledgement leaves the miss recorded"):
    assertEquals(
      revokeConsequence(Interval, strictIntervals = false),
      "The miss stays recorded. It doesn't block the group unless the interval is made strict."
    )
    assertEquals(
      revokeConsequence(Interval, strictIntervals = true),
      "If this violation is still present, the group will become unschedulable again."
    )
