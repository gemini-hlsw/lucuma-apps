// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.components.state

import cats.syntax.all.*
import lucuma.core.model.GuestUser
import lucuma.core.model.User
import lucuma.refined.*
import lucuma.ui.components.state.SSOManager.RenewalStep
import lucuma.ui.sso.UserVault

import java.time.Duration
import java.time.Instant
import scala.concurrent.duration.*

class SSOManagerSuite extends munit.FunSuite:

  private val Now: Instant           = Instant.parse("2026-12-28T02:00:00Z")
  private val Anticipation: Duration = Duration.ofMinutes(5)

  private val Vault: UserVault =
    UserVault(GuestUser(User.Id.fromLong(1L).get),
              Now.plus(Duration.ofMinutes(10)),
              "token".refined
    )

  private val Failure: Either[Throwable, Option[UserVault]] =
    new RuntimeException("SSO cannot answer").asLeft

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

  test("a new token replaces the one in use"):
    assertEquals(
      SSOManager.renewalStep(Vault.some.asRight, Now, Now.plusSeconds(60)),
      RenewalStep.Renewed(Vault)
    )

  test("SSO refusing the session logs the user out, even if the token is still valid"):
    assertEquals(
      SSOManager.renewalStep(none.asRight, Now, Now.plusSeconds(60)),
      RenewalStep.Logout(SSOManager.SessionExpired)
    )

  test("a failure keeps a token that is still valid"):
    assertEquals(SSOManager.renewalStep(Failure, Now, Now.plusSeconds(1)), RenewalStep.Retry)

  test("a failure logs the user out once the token has expired"):
    assertEquals(
      SSOManager.renewalStep(Failure, Now, Now),
      RenewalStep.Logout(SSOManager.AuthenticationServerUnreachable)
    )
    assertEquals(
      SSOManager.renewalStep(Failure, Now, Now.minusSeconds(60)),
      RenewalStep.Logout(SSOManager.AuthenticationServerUnreachable)
    )

  test("a renewal attempt may take until the token expires"):
    assertEquals(SSOManager.renewalTimeout(Now, Now.plusSeconds(90), 3.seconds), 90.seconds)

  test("a renewal attempt for an expired token gets the minimum time"):
    assertEquals(SSOManager.renewalTimeout(Now, Now.plusSeconds(1), 3.seconds), 3.seconds)
    assertEquals(SSOManager.renewalTimeout(Now, Now.minusSeconds(600), 3.seconds), 3.seconds)
