// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sso

import cats.Applicative
import cats.effect.*
import cats.effect.std.Random
import cats.implicits.*
import cats.retry.*
import eu.timepit.refined.*
import eu.timepit.refined.collection.NonEmpty
import io.circe.Decoder
import io.circe.parser.*
import lucuma.core.model.StandardRole
import lucuma.core.model.User
import lucuma.sso.client.codec.user.*
import lucuma.ui.utils.RetryHelpers.*
import org.http4s.*
import org.http4s.dom.FetchClientBuilder
import org.scalajs.dom.RequestCredentials
import org.scalajs.dom.window
import org.typelevel.log4cats.Logger

import java.time.Instant
import java.util as ju

case class JwtOrcidProfile(exp: Long, `lucuma-user`: User) derives Decoder

case class SSOClient[F[_]: {Async, Random, Logger}](config: SSOConfig):
  private val client = FetchClientBuilder[F]
    .withRequestTimeout(config.readTimeout)
    .withCredentials(RequestCredentials.include)
    .resource

  // Does a client side redirect to the sso site
  val redirectToLogin: F[Unit] =
    Sync[F].delay {
      val returnUrl = window.location
      window.location.href =
        (config.uri / "auth" / "v1" / "stage1").withQueryParam("state", returnUrl.toString).toString
    }

  val guest: F[UserVault] =
    retryingOnErrors {
      client.use(
        _.expect[String](Request[F](Method.POST, config.uri / "api" / "v1" / "auth-as-guest"))
          .map(body =>
            (for {
              k <- Either.catchNonFatal(
                     ju.Base64.getDecoder.decode(body.split('.')(1).replace("-", "+"))
                   )
              j  = new String(k)
              p <- parse(j)
              u <- p.as[JwtOrcidProfile]
              t <- refineV[NonEmpty](body)
            } yield UserVault(u.`lucuma-user`, Instant.ofEpochSecond(u.exp), t))
              .getOrElse(throw new RuntimeException("Error decoding the token"))
          )
      )
    }(retryPolicy[F], ResultHandler.retryOnAllErrors(log = logError[F]("Switching to guest")))

  // One request, with no retries.
  private val refreshToken: F[Option[UserVault]] =
    client
      .flatMap(_.run(Request[F](Method.POST, config.uri / "api" / "v1" / "refresh-token")))
      .use {
        case Status.Successful(r)                 =>
          r.attemptAs[String]
            .leftMap(_.message)
            .value
            .map(
              _.flatMap(body =>
                for {
                  k <- Either
                         .catchNonFatal(
                           ju.Base64.getDecoder.decode(body.split('.')(1).replace("-", "+"))
                         )
                         .leftMap(_.getMessage)
                  j  = new String(k)
                  p <- parse(j).leftMap(_.message)
                  u <- p.as[JwtOrcidProfile].leftMap(_.message)
                  t <- refineV[NonEmpty](body)
                } yield UserVault(u.`lucuma-user`, Instant.ofEpochSecond(u.exp), t)
              ).fold(msg => throw new RuntimeException(s"Error decoding the token: $msg"), _.some)
            )
        case r if SSOClient.isNoSession(r.status) =>
          Applicative[F].pure(none[UserVault])
        case r                                    =>
          Async[F].raiseError(SSOClient.UnexpectedStatus(r.status))
      }

  private def retrying[A](description: String)(action: F[A]): F[A] =
    retryingOnErrors(action)(
      retryPolicy[F],
      ResultHandler.retryOnSomeErrors(SSOClient.isWorthRetrying, log = logError[F](description))
    ).adaptError { case t =>
      new Exception("Error connecting to authentication server.", t)
    }

  val whoami: F[Option[UserVault]] =
    retrying("Calling whoami")(refreshToken)

  // A single retry loop around both requests: retrying `whoami` inside it would multiply the calls.
  def switchRole(roleId: StandardRole.Id): F[Option[UserVault]] =
    retrying("Switching role"):
      client
        .flatMap(
          _.run(
            Request(
              Method.POST,
              (config.uri / "auth" / "v1" / "set-role").withQueryParam("role", roleId.show)
            )
          )
        )
        .use_ *> refreshToken

  val logout: F[Unit] =
    retryingOnErrors {
      client.flatMap(_.run(Request(Method.POST, config.uri / "api" / "v1" / "logout"))).use_
    }(retryPolicy[F], ResultHandler.retryOnAllErrors(log = logError[F]("Calling logout")))

  val switchToORCID: F[Unit] =
    logout.attempt >> redirectToLogin

object SSOClient:
  /** A response of SSO that says nothing about the session. */
  case class UnexpectedStatus(status: Status)
      extends RuntimeException(s"Unexpected response status: $status")

  /**
   * Whether `status` means that there is no session. SSO answers 403. We take 401 as well, in case
   * something in front of SSO answers for it.
   */
  def isNoSession(status: Status): Boolean =
    status === Status.Forbidden || status === Status.Unauthorized

  /** Network failures and server errors can pass. Another status would be the same on a retry. */
  def isWorthRetrying(error: Throwable): Boolean =
    error match
      case UnexpectedStatus(status = status) => status.responseClass == Status.ServerError
      case _                                 => true
