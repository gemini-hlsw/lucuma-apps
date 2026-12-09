// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.model

import cats.effect.IO
import cats.effect.kernel.Async
import cats.syntax.all.*
import clue.websocket.CloseParams
import crystal.react.hooks.GivenContext
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Json
import japgolly.scalajs.react.React
import japgolly.scalajs.react.feature.Context
import lucuma.core.enums.ExecutionEnvironment
import lucuma.react.primereact.ToastRef
import lucuma.schemas.ObservationDB
import lucuma.ui.format.versionDateFormatter
import lucuma.ui.format.versionDateTimeFormatter
import lucuma.ui.otel.TracedWsClient
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.sso.SSOClient
import observe.ui.BuildInfo
import org.http4s.client.Client
import org.typelevel.log4cats.Logger
import org.typelevel.otel4s.trace.Tracer

import java.time.Instant

case class AppContext[F[_]](
  version:        NonEmptyString,
  ssoClient:      SSOClient[F],
  otelHttpClient: Client[F],
  router:         AppRouter,
  toastRef:       ToastRef
)(using
  val F:          Async[F],
  val logger:     Logger[F],
  val odbClient:  TracedWsClient[F, ObservationDB],
  val T:          Tracer[F]
):
  lazy val toastCtx: ToastCtx[F] = new ToastCtx[F](toastRef)

  private lazy val givens: AppContext.GivensF[F] = (F, logger, odbClient, T, toastCtx, router)

  def initODBClient(payload: F[Map[String, Json]]): F[Unit] =
    odbClient.connect(payload).void

  val closeODBClient: F[Unit] =
    odbClient.disconnect(CloseParams(code = 1000))

object AppContext extends GivenContext[AppContext[IO]]:
  val ctx: Context[AppContext[IO]] = React.createContext(null) // No default value

  type GivensF[F[_]] =
    (Async[F], Logger[F], TracedWsClient[F, ObservationDB], Tracer[F], ToastCtx[F], AppRouter)

  type Givens = GivensF[IO]

  def givens(c: AppContext[IO]): Givens = c.givens

  val gitHash = BuildInfo.gitHeadCommit

  def version(environment: ExecutionEnvironment): NonEmptyString = {
    val instant = Instant.ofEpochMilli(BuildInfo.buildDateTime)
    NonEmptyString.unsafeFrom(
      (environment match
        case ExecutionEnvironment.Development =>
          versionDateTimeFormatter.format(instant)
        case _                                =>
          versionDateFormatter.format(instant) +
            "-" + gitHash.map(_.take(7)).getOrElse("NONE")
      )
        + environment.suffix
          .map(suffix => s"-$suffix")
          .orEmpty
    )
  }
