// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.web.server.common

import cats.Endo
import cats.Functor
import org.http4s.HttpApp
import org.http4s.headers.`Strict-Transport-Security`
import org.http4s.server.middleware.HSTS

import scala.concurrent.duration.*

object Hsts:

  // Kept short while the header is new. Raise to one year once it has run in production.
  val MaxAge: FiniteDuration = 1.day

  val Header: `Strict-Transport-Security` =
    `Strict-Transport-Security`.unsafeFromDuration(MaxAge, includeSubDomains = true, preload = false)

  /**
   * Adds `Strict-Transport-Security` to every response when the server serves TLS. Plain HTTP is
   * redirected by the server on the insecure port. Apply to the final app, after `orNotFound`.
   */
  def apply[F[_]: Functor](tlsEnabled: Boolean): Endo[HttpApp[F]] =
    if tlsEnabled then HSTS(_, Header) else identity
