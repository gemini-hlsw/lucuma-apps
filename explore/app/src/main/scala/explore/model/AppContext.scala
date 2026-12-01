// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.*
import cats.effect.*
import cats.effect.std.SecureRandom
import cats.effect.syntax.all.*
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import clue.PersistentClientStatus
import clue.js.*
import clue.websocket.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.cache.LoadProgress
import explore.cache.LoadProgressRef
import explore.events.*
import explore.model.Constants.HorizonsProxyMod
import explore.model.enums.AppTab
import explore.services.OdbAdaptedError
import explore.services.OdbApi
import explore.services.OdbApiImpl
import explore.utils
import fs2.concurrent.SignallingRef
import fs2.concurrent.Topic
import fs2.dom.BroadcastChannel
import japgolly.scalajs.react.*
import japgolly.scalajs.react.extra.router.SetRouteVia
import japgolly.scalajs.react.feature.Context
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.catalog.clients.SimbadClient
import lucuma.catalog.simbad.SEDDataLoader
import lucuma.core.enums.ExecutionEnvironment
import lucuma.core.geom.ShapeInterpreter
import lucuma.core.geom.jts.JtsShapeInterpreter
import lucuma.core.geom.wasm.WasmGeometry
import lucuma.core.model.Observation
import lucuma.core.model.Program
import lucuma.horizons.HorizonsClient
import lucuma.react.primereact.ToastRef
import lucuma.schemas.ObservationDB
import lucuma.ui.otel.OtelSdk
import lucuma.ui.otel.TracedWsClient
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.sso.SSOClient
import lucuma.ui.undo.UndoEffectRunner
import org.http4s.Uri
import org.http4s.Uri.Scheme
import org.http4s.client.Client
import org.http4s.dom.FetchClientBuilder
import org.http4s.implicits.*
import org.scalajs.dom
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider
import queries.schemas.SSO
import queries.schemas.UserPreferencesDB
import workers.WorkerClient

import scala.concurrent.duration.*

case class ProgramError(message: String, fatal: Boolean)

case class AppContext[F[_]](
  version:                NonEmptyString,
  clients:                GraphQLClients[F],
  workerClients:          WorkerClients[F],
  sso:                    SSOClient[F],
  tracing:                Option[TracingConfig],
  otelHttpClient:         Client[F],
  httpClient:             Client[F],
  pageUrl:                Option[(AppTab, Program.Id, Focused)] => String,
  setPageVia:             (Option[(AppTab, Program.Id, Focused)], SetRouteVia) => Callback,
  environment:            ExecutionEnvironment,
  odbRestURI:             Uri,
  broadcastChannel:       BroadcastChannel[F, ExploreEvent],
  toastRef:               ToastRef,
  resetProgramCacheTopic: Topic[F, Option[ProgramError]], // Error message (if any)
  odbReconnectionsTopic:  Topic[F, Unit],
  loadProgress:           LoadProgressRef[F],
  simbadClient:           SimbadClient[F],
  shapeInterpreter:       ShapeInterpreter,
  undoEffectRunner:       UndoEffectRunner[F]
)(using
  val F:                  Async[F],
  val logger:             Logger[F],
  val P:                  Parallel[F],
  val T:                  Tracer[F]
):
  def pushPage(location: Option[(AppTab, Program.Id, Focused)]): Callback =
    setPageVia(location, SetRouteVia.HistoryPush)

  def replacePage(location: Option[(AppTab, Program.Id, Focused)]): Callback =
    setPageVia(location, SetRouteVia.HistoryReplace)

  def routingLink(
    location: Option[(AppTab, Program.Id, Focused)],
    contents: VdomNode,
    via:      SetRouteVia = SetRouteVia.HistoryPush
  ): VdomNode =
    <.a(
      ^.href := pageUrl(location),
      ^.onClick ==> (e =>
        e.preventDefaultCB >> e.stopPropagationCB >>
          setPageVia(location, via)
      )
    )(contents)

  def obsIdRoutingLink(
    programId: Program.Id,
    obsId:     Observation.Id,
    contents:  Option[VdomNode] = None
  ): VdomNode =
    val finalContents: VdomNode = contents.getOrElse(obsId.show)
    routingLink((AppTab.Observations, programId, Focused.singleObs(obsId)).some, finalContents)

  def resetProgramCache(errorMsg: Option[String]): F[Unit] =
    resetProgramCacheTopic.publish1(errorMsg.map(ProgramError(_, false))).void

  // Emits once per reconnection, so subscribers can resync what clue's transparent
  // resubscription missed. Unbounded, so a subscriber busy resyncing misses none.
  val odbReconnections: fs2.Stream[F, Unit] =
    odbReconnectionsTopic.subscribeUnbounded

  def notifyFatalError(errorMsg: String): F[Unit] =
    resetProgramCacheTopic.publish1(
      ProgramError(errorMsg, true).some
    ) *> resetProgramCacheTopic.close.void

  given TracedWsClient[F, ObservationDB]        = clients.odb
  given WebSocketJsClient[F, UserPreferencesDB] = clients.preferencesDB
  given FetchJsClient[F, SSO]                   = clients.sso

  given itcWorker: WorkerClient[F, ItcMessage.Request]           = workerClients.itc
  given catalogWorker: WorkerClient[F, CatalogMessage.Request]   = workerClients.catalog
  given plotWorker: WorkerClient[F, PlotMessage.Request]         = workerClients.plot
  given horizonsWorker: WorkerClient[F, HorizonsMessage.Request] = workerClients.horizons

  given toastCtx: ToastCtx[F] = new ToastCtx(toastRef)

  given ShapeInterpreter = shapeInterpreter

  given odbApi: OdbApi[F] =
    OdbApiImpl[F](
      resetCache = errorMsg => resetProgramCache(errorMsg.some),
      notifyFatalError = errorMsg => notifyFatalError(errorMsg)
    )

  val horizonsClient = HorizonsClient(httpClient, modUri = HorizonsProxyMod)

object AppContext:
  private val UndoEffectTimeout: FiniteDuration = 10.seconds

  val ctx: Context[AppContext[IO]] = React.createContext("AppContext", null) // No default value

  def from[
    F[
      _
    ]: {Async, FetchJsBackend, WebSocketJsBackend, Parallel, Logger, LoggerFactory, SecureRandom,
      Tracer, TracerProvider, ContextManager}
  ](
    config:               AppConfig,
    reconnectionStrategy: ReconnectionStrategy,
    pageUrl:              Option[(AppTab, Program.Id, Focused)] => String,
    setPageVia:           (Option[(AppTab, Program.Id, Focused)], SetRouteVia) => Callback,
    workerClients:        WorkerClients[F],
    broadcastChannel:     BroadcastChannel[F, ExploreEvent]
  ): F[AppContext[F]] =
    for {
      clients                <-
        GraphQLClients
          .build[F](config.odbURI, config.preferencesDBURI, config.sso.uri, reconnectionStrategy)
      resetProgramCacheTopic <- Topic[F, Option[ProgramError]]
      odbReconnectionsTopic  <- Topic[F, Unit]
      // A dedicated puller: the status signal skips transitions nobody is pulling. The first
      // Connected is the current state, not a reconnection.
      _                      <- clients.odb.statusStream
                                  .filter(_ === PersistentClientStatus.Connected)
                                  .drop(1)
                                  .evalMap(_ => odbReconnectionsTopic.publish1(()).void)
                                  .compile
                                  .drain
                                  .start
                                  .void
      loadProgress           <- SignallingRef[F].of(Map.empty: LoadProgress)
      httpClient              = FetchClientBuilder[F]
                                  .withRequestTimeout(4.seconds)
                                  .withCache(dom.RequestCache.`no-store`)
                                  .create
      traceMiddleware        <- OtelSdk.traceMiddleware[F]
      otelHttpClient          = traceMiddleware(httpClient)
      sedMatcher             <- SEDDataLoader.loadMatcher[F](otelHttpClient, uri"")
      simbadClient            =
        SimbadClient.build(httpClient, sedMatcher, _.copy(scheme = Scheme.https.some))
      shapeInterpreter       <- Async[F]
                                  .fromFuture(Sync[F].delay(WasmGeometry.load.unsafeToFuture()))
                                  .attempt
                                  .flatMap(
                                    _.fold(
                                      e =>
                                        Logger[F]
                                          .warn(e)("wasm geometry kernel unavailable, using lucuma-jts")
                                          .as(JtsShapeInterpreter),
                                      si => Logger[F].info("Page geometry: lucuma-wasm kernel").as(si)
                                    )
                                  )
      // OdbApiHelper already logs the errors the ODB answers with.
      undoEffectRunner       <- UndoEffectRunner.serial[F](
                                  timeout = UndoEffectTimeout,
                                  isRejection = OdbAdaptedError.isServerRejection,
                                  onError = e =>
                                    Logger[F]
                                      .error(e)("Error in undoable remote call")
                                      .unlessA(OdbAdaptedError.isOdbResponse(e)),
                                  onTimeout = resetProgramCacheTopic
                                    .publish1(ProgramError("Timed out saving changes", false).some)
                                    .void
                                )
      version                 = utils.version(config.environment)
    } yield AppContext[F](
      version,
      clients,
      workerClients,
      SSOClient(config.sso),
      config.otelEndpoint,
      otelHttpClient,
      httpClient,
      pageUrl,
      setPageVia,
      config.environment,
      config.odbRestURI,
      broadcastChannel,
      null, // toastRef will be completed later in RootComponent
      resetProgramCacheTopic,
      odbReconnectionsTopic,
      loadProgress,
      simbadClient,
      shapeInterpreter,
      undoEffectRunner
    )

  given [F[_]]: Reusability[AppContext[F]] = Reusability.always
