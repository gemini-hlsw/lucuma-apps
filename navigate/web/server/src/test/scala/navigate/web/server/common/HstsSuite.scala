// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.web.server.common

import cats.effect.IO
import cats.syntax.all.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.*

class HstsSuite extends CatsEffectSuite:

  private def hsts(tlsEnabled: Boolean): IO[Option[String]] =
    Hsts[IO](tlsEnabled)
      .apply(HttpRoutes.empty[IO].orNotFound)
      .run(Request[IO](uri = uri"/"))
      .map(_.headers.get(ci"Strict-Transport-Security").map(_.head.value))

  test("responses carry the header when TLS is enabled"):
    hsts(true).assertEquals("max-age=86400; includeSubDomains".some)

  test("responses do not carry the header without TLS"):
    hsts(false).assertEquals(none)
