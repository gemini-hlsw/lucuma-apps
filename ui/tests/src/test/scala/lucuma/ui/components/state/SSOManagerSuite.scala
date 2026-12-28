// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.components.state

import java.time.Duration
import java.time.Instant

class SSOManagerSuite extends munit.FunSuite:

  private val Now: Instant           = Instant.parse("2026-12-28T02:00:00Z")
  private val Anticipation: Duration = Duration.ofMinutes(5)

  test("a token is renewed the anticipation before it expires"):
    assertEquals(
      SSOManager.refreshInstant(Now, Now.plus(Duration.ofMinutes(10)), Anticipation),
      Now.plus(Duration.ofMinutes(5))
    )
    assertEquals(
      SSOManager.refreshInstant(Now, Now.plus(Duration.ofMinutes(60)), Anticipation),
      Now.plus(Duration.ofMinutes(55))
    )

  test("a token shorter than the anticipation is renewed at half of its life"):
    assertEquals(
      SSOManager.refreshInstant(Now, Now.plus(Duration.ofMinutes(2)), Anticipation),
      Now.plus(Duration.ofMinutes(1))
    )

  test("an expired token is renewed at once"):
    val expiration: Instant = Now.minus(Duration.ofMinutes(1))
    assert(!SSOManager.refreshInstant(Now, expiration, Anticipation).isAfter(Now))
