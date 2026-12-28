// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.components.state

import cats.effect.Async
import cats.effect.Sync
import cats.syntax.all.*
import crystal.react.hooks.*
import eu.timepit.refined.types.string.NonEmptyString
import japgolly.scalajs.react.*
import japgolly.scalajs.react.util.DefaultEffects.Async as DefaultA
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.ui.reusability.given
import lucuma.ui.sso.SSOClient
import lucuma.ui.sso.UserVault
import org.typelevel.log4cats.Logger

import java.time.Duration
import java.time.Instant
import scala.concurrent.duration.*
import scala.util.Random

case class SSOManager(
  ssoClient:  SSOClient[DefaultA],
  expiration: Instant,
  setVault:   Option[UserVault] => DefaultA[Unit],
  setMessage: NonEmptyString => DefaultA[Unit]
)(using val F: Async[DefaultA], val logger: Logger[DefaultA])
    extends ReactFnProps(SSOManager.component)

object SSOManager:
  private type Props = SSOManager

  // We check the expiration periodically instead of using a timeout to the next expiration.
  // This ensures that we resync again if the computer goes to sleep.
  private val ExpirationCheckInterval: FiniteDuration = 1.second

  // Pause between renewal attempts while SSO cannot answer. Each attempt has its own retries.
  private val RenewalRetryInterval: FiniteDuration = 10.seconds

  // Added at random to the pause, so that the tabs of every user do not retry at the same time.
  private val RenewalRetryJitter: FiniteDuration = 10.seconds

  val SessionExpired: NonEmptyString = "Your session has expired".refined

  val AuthenticationServerUnreachable: NonEmptyString =
    "Your session has expired: could not reach the authentication server".refined

  /**
   * The instant to start renewing a token that expires at `expiration`: `anticipation` before it,
   * but never before half of the remaining life, so that a token shorter than `anticipation` is not
   * renewed in a loop.
   */
  def refreshInstant(now: Instant, expiration: Instant, anticipation: Duration): Instant =
    val halfLife: Instant    = now.plus(Duration.between(now, expiration).dividedBy(2))
    val anticipated: Instant = expiration.minus(anticipation)
    if anticipated.isBefore(halfLife) then halfLife else anticipated

  enum RenewalStep:
    case Renewed(vault: UserVault)
    case Logout(message: NonEmptyString)
    case Retry

  /**
   * What to do with the result of a renewal attempt that ended at `now`, for a token that expires
   * at `expiration`. SSO refusing the session logs the user out. While SSO cannot answer, the token
   * in use is still valid, so we keep it and retry until it expires.
   */
  def renewalStep(
    result:     Either[Throwable, Option[UserVault]],
    now:        Instant,
    expiration: Instant
  ): RenewalStep =
    result match
      case Right(Some(vault))                  => RenewalStep.Renewed(vault)
      case Right(None)                         => RenewalStep.Logout(SessionExpired)
      case Left(_) if now.isBefore(expiration) => RenewalStep.Retry
      case Left(_)                             => RenewalStep.Logout(AuthenticationServerUnreachable)

  /**
   * The time a renewal attempt may take, so that the user is logged out when the token expires and
   * not when the attempt gives up. `minimum` lets a token that expired while the computer slept be
   * renewed.
   */
  def renewalTimeout(now: Instant, expiration: Instant, minimum: FiniteDuration): FiniteDuration =
    Duration.between(now, expiration).toMillis.millis.max(minimum)

  private val component =
    ScalaFnComponent[Props]: props =>
      import props.given

      val now: DefaultA[Instant] = Sync[DefaultA].delay(Instant.now)

      val retryPause: DefaultA[FiniteDuration] =
        Sync[DefaultA]
          .delay(Random.nextLong(RenewalRetryJitter.toMillis))
          .map(jitter => RenewalRetryInterval + jitter.millis)

      // The message goes first: clearing the vault unmounts this component and cancels the effect.
      def logout(message: NonEmptyString): DefaultA[Unit] =
        props.setMessage(message) >> props.setVault(none)

      def renew(expiration: Instant): DefaultA[Unit] =
        for
          _      <- Logger[DefaultA].debug("Refreshing user token")
          start  <- now
          result <- Async[DefaultA]
                      .timeout(
                        props.ssoClient.whoami,
                        renewalTimeout(start, expiration, props.ssoClient.config.readTimeout)
                      )
                      .attempt
          end    <- now
          _      <- renewalStep(result, end, expiration) match
                      case RenewalStep.Renewed(vault)  =>
                        Logger[DefaultA].debug:
                          s"User token refreshed. New expiration: ${vault.expiration}."
                        >> props.setVault(vault.some)
                      case RenewalStep.Logout(message) =>
                        result.left.toOption.traverse_(
                          Logger[DefaultA].error(_)("Error refreshing user token")
                        ) >> logout(message)
                      case RenewalStep.Retry           =>
                        result.left.toOption.traverse_(
                          Logger[DefaultA].warn(_)("Error refreshing user token. Will retry.")
                        ) >> retryPause.flatMap(Async[DefaultA].sleep) >> renew(expiration)
        yield ()

      for _ <-
          useEffectStreamWithDeps(props.expiration): expiration =>
            fs2.Stream
              .eval(now)
              .flatMap: start =>
                val refreshAt: Instant =
                  refreshInstant(start, expiration, props.ssoClient.config.expirationAnticipation)

                fs2.Stream.eval:
                  Logger[DefaultA].debug(s"Next token refresh: $refreshAt")
                ++ fs2.Stream
                  .awakeDelay(ExpirationCheckInterval)
                  .evalMap(_ => now)
                  .takeThrough(_.isBefore(refreshAt)) // When the stream ends, refresh the token.
                  .void ++
                  fs2.Stream.eval(renew(expiration))
      yield EmptyVdom // This is a "phantom" component. Doesn't render anything.
