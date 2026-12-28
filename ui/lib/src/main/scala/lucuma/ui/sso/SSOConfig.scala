// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sso

import cats.Eq
import cats.Show
import cats.derived.*
import io.circe.*
import org.http4s.Uri
import org.http4s.circe.*

import java.time.Duration
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.FiniteDuration

case class SSOConfig(
  uri:                           Uri,
  readTimeoutSeconds:            Long = 3,
  // Time before expiration to renew. It is also how long an SSO outage can last unnoticed.
  expirationAnticipationSeconds: Long = 300
) derives Eq,
      Show,
      Decoder:
  val readTimeout: FiniteDuration      = FiniteDuration(readTimeoutSeconds, TimeUnit.SECONDS)
  val expirationAnticipation: Duration = Duration.ofSeconds(expirationAnticipationSeconds)
