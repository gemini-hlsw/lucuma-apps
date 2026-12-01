// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.web.server.common

import cats.Endo
import cats.Functor
import lucuma.common.middleware.HstsMiddleware
import org.http4s.HttpApp
import org.http4s.server.middleware.HSTS

object Hsts:

  /**
   * Adds `Strict-Transport-Security` to every response when the server serves TLS. Plain HTTP is
   * redirected by the server on the insecure port. Apply to the final app, after `orNotFound`.
   */
  def apply[F[_]: Functor](tlsEnabled: Boolean): Endo[HttpApp[F]] =
    if tlsEnabled then HSTS(_, HstsMiddleware.Header) else identity
