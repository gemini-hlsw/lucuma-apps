// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sso

import org.http4s.Status

class SSOClientSuite extends munit.FunSuite:

  test("403 and 401 mean that there is no session"):
    assert(SSOClient.isNoSession(Status.Forbidden))
    assert(SSOClient.isNoSession(Status.Unauthorized))

  test("another status says nothing about the session"):
    List(
      Status.BadRequest,
      Status.NotFound,
      Status.TooManyRequests,
      Status.InternalServerError,
      Status.ServiceUnavailable
    ).foreach: status =>
      assert(!SSOClient.isNoSession(status), status)

  test("server errors and network failures are retried"):
    assert(SSOClient.isWorthRetrying(SSOClient.UnexpectedStatus(Status.InternalServerError)))
    assert(SSOClient.isWorthRetrying(SSOClient.UnexpectedStatus(Status.ServiceUnavailable)))
    assert(SSOClient.isWorthRetrying(new RuntimeException("Failed to fetch")))

  test("client errors are not retried"):
    assert(!SSOClient.isWorthRetrying(SSOClient.UnexpectedStatus(Status.BadRequest)))
    assert(!SSOClient.isWorthRetrying(SSOClient.UnexpectedStatus(Status.TooManyRequests)))
