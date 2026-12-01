// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore

import cats.effect.IO
import cats.effect.Resource
import cats.effect.Sync
import cats.effect.std.Dispatcher
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import clue.js.FetchJsBackend
import clue.js.WebSocketJsBackend
import clue.websocket.ReconnectionStrategy
import explore.components.ui.ExploreStyles
import explore.events.*
import explore.events.ItcMessage.given
import explore.model.AppConfig
import explore.model.AppContext
import explore.model.Focused
import explore.model.RootModel
import explore.model.RoutingInfo
import explore.model.WorkerClients
import explore.model.enums.AppTab
import fs2.dom.BroadcastChannel
import japgolly.scalajs.react.*
import japgolly.scalajs.react.extra.router.*
import log4cats.loglevel.LogLevelLogger
import lucuma.core.model.Program
import lucuma.react.primereact.Message
import lucuma.ui.otel.OtelSdk
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.sso.UserVault
import lucuma.ui.utils.showEnvironment
import org.scalajs.dom
import org.scalajs.dom.Element
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.console.ConsoleLoggerFactory
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*
import scala.scalajs.js

import js.annotation.*

@JSExportTopLevel("Explore", moduleID = "explore")
object ExploreMain {
  private val ServiceName: String = "explore"

  @JSExport
  def runIOApp(configJson: String): Unit =
    run(configJson).unsafeRunAndForget()

  def setupLogger[F[_]: Sync]: F[Logger[F]] = Sync[F].delay {
    LogLevelLogger.setLevel(LogLevelLogger.Level.INFO)
    LogLevelLogger.createForRoot[F].withModifiedString(utils.truncateLogMessage)
  }

  private def setupOtel(config: AppConfig)(using Logger[IO]): Resource[IO, OtelSdk.OtelResources] =
    OtelSdk.build(
      config.otelEndpoint.map(_.value),
      ServiceName,
      utils.version(config.environment).value,
      config.environment
    )

  def initialModel(vault: Option[UserVault]): RootModel =
    RootModel(vault = vault)

  def setupDOM[F[_]: Sync]: F[Element] = Sync[F].delay(
    Option(dom.document.getElementById("root")).getOrElse {
      val elem = dom.document.createElement("div")
      elem.id = "root"
      dom.document.body.appendChild(elem)
      elem
    }
  )

  def causeChain(t: Throwable): String =
    Iterator
      .iterate(t)(_.getCause)
      .takeWhile(_ != null)
      .map(_.getMessage)
      .mkString(" caused by: ")

  def crash[F[_]: Sync](msg: String): F[Unit] =
    setupDOM[F].map: element =>
      (ExploreStyles.CrashMessage |+| ExploreStyles.ErrorLabel).value
        .foreach(element.classList.add)
      element.innerHTML = msg
      // It is possible the crash is solved in a new version of explore.
      // Add a link to request a pwa refresh.
      // We could show this only on PWA but it's ok to show it on dev too.
      // No react at this stage, fallback to direct DOM manipulation.
      val reloadHint = dom.document.createElement("div")
      val link       = dom.document.createElement("a").asInstanceOf[dom.html.Anchor]
      link.href = "#"
      link.textContent = "reload"
      link.onclick = (e: dom.MouseEvent) =>
        e.preventDefault()
        // Ask the service worker to update via the broadcast channel
        // It would check if there are new versions and update if needed.
        val bc = new dom.BroadcastChannel("explore")
        bc.postMessage(ExploreEvent.PWAReload)
        bc.close()

      reloadHint.appendChild(dom.document.createElement("hr"))
      reloadHint.appendChild(dom.document.createTextNode(" Click "))
      reloadHint.appendChild(link)
      reloadHint.appendChild(dom.document.createTextNode(" to check for a new version."))
      element.appendChild(reloadHint): Unit

  def run(configJson: String): IO[Unit] = {

    val reconnectionStrategy: ReconnectionStrategy =
      (attempt, _) =>
        // Increase the delay to get exponential backoff with a minimum of 1s and a max of 1m
        // TODO If it's a Not authorized, do not backoff, retry on constant period.
        FiniteDuration(
          math.min(60.0, math.pow(2, attempt.toDouble - 1)).toLong,
          TimeUnit.SECONDS
        ).some

    def initializeItc(
      workerClients: WorkerClients[IO],
      toastCtx:      ToastCtx[IO]
    )(using Logger[IO]): IO[Unit] =
      workerClients.itc
        .requestSingle(ItcMessage.Initialize)
        .flatMap:
          case Some(Some(error)) =>
            toastCtx.showToast(error, Message.Severity.Error, true)
          case Some(None)        =>
            info"ITC client initialized"
          case None              =>
            warn"ITC initialization: no response from worker"
        .start
        .void

    def buildPage(
      dispatcher:    Dispatcher[IO],
      workerClients: WorkerClients[IO],
      bc:            BroadcastChannel[IO, ExploreEvent],
      configJson:    String
    )(using
      Logger[IO],
      LoggerFactory[IO],
      Tracer[IO],
      TracerProvider[IO],
      ContextManager[IO]
    ): IO[Unit] = {
      given FetchJsBackend[IO]     = FetchJsBackend[IO]()
      given WebSocketJsBackend[IO] = WebSocketJsBackend[IO](dispatcher)

      val (router, routerCtl) =
        RouterWithProps.componentAndCtl(BaseUrl.fromWindowOrigin, Routing.config)

      def pageUrl(location: Option[(AppTab, Program.Id, Focused)]): String =
        routerCtl.urlFor(RoutingInfo.getPage(location)).value

      def setPageVia(
        location: Option[(AppTab, Program.Id, Focused)],
        via:      SetRouteVia
      ) =
        routerCtl.set(RoutingInfo.getPage(location), via)

      for {
        host                 <- IO(dom.window.location.host)
        appConfig            <- IO.fromEither(AppConfig.parseConf(host, configJson))
        _                    <- info"Git Commit: [${utils.gitHash.getOrElse("NONE")}]"
        _                    <- info"Config: ${appConfig.show}"
        ctx                  <- AppContext.from[IO](
                                  appConfig,
                                  reconnectionStrategy,
                                  pageUrl,
                                  setPageVia,
                                  workerClients,
                                  bc
                                )
        _                    <- initializeItc(workerClients, ctx.toastCtx)
        r                    <- (ctx.sso.whoami, setupDOM[IO], showEnvironment[IO](appConfig.environment)).parTupled
        (vault, container, _) = r
      } yield ReactDOMClient
        .createRoot(container)
        .render:
          RootComponent(ctx, router, initialModel(vault))

    }.void
      .handleErrorWith: t =>
        t.printStackTrace()
        Logger[IO].error(t)("Error initializing") >>
          crash[IO](s"There was an error initializing Explore:<br/>${causeChain(t)}")

    (for {
      dispatcher              <- Dispatcher.parallel[IO]
      given Logger[IO]        <- Resource.eval(setupLogger[IO])
      given LoggerFactory[IO]  =
        ConsoleLoggerFactory.create[IO].withModifiedString(utils.truncateLogMessage)
      host                    <- Resource.eval(IO(dom.window.location.host))
      appConfig               <- Resource.eval(IO.fromEither(AppConfig.parseConf(host, configJson)))
      otel                    <- setupOtel(appConfig)
      given Tracer[IO]         = otel.tracer
      given TracerProvider[IO] = otel.tracerProvider
      given ContextManager[IO] = otel.contextManager
      workerClients           <- WorkerClients.build[IO](dispatcher)
      bc                      <- BroadcastChannel[IO, ExploreEvent]("explore")
      _                       <- Resource.eval(buildPage(dispatcher, workerClients, bc, configJson))
    } yield ()).useForever
      .handleErrorWith: t =>
        t.printStackTrace()
        crash[IO](s"There was an error initializing Explore:<br/>${causeChain(t)}")
  }

}
