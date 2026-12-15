// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.web.server.http4s

import cats.Endo
import cats.data.Kleisli
import cats.data.OptionT
import cats.effect.*
import cats.effect.std.Dispatcher
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import fs2.compression.Compression
import fs2.concurrent.Topic
import fs2.io.file.Files
import fs2.io.net.Network
import fs2.io.net.tls.TLSContext
import fs2.io.net.tls.TLSParameters
import lucuma.common.middleware.HstsMiddleware
import lucuma.common.middleware.TracingMiddleware
import lucuma.core.model.User
import lucuma.otel.HttpInstrumentation
import lucuma.otel.OtelServices
import lucuma.otel.OtelServices.given
import lucuma.sso.client.SsoClient
import lucuma.sso.client.SsoJwtReader
import lucuma.sso.client.util.JwtDecoder
import observe.model.ClientId
import observe.model.config.*
import observe.model.events.*
import observe.server.CaServiceInit
import observe.server.ObserveEngine
import observe.server.Services
import observe.server.tcs.GuideConfigDb
import observe.web.server.OcsBuildInfo
import observe.web.server.config.*
import observe.web.server.logging.SubscriptionAppender
import observe.web.server.otel.ObserveOtel
import observe.web.server.otel.SpanEventLogger
import org.http4s.HttpApp
import org.http4s.HttpRoutes
import org.http4s.Request
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.Router
import org.http4s.server.SSLKeyStoreSupport.StoreInfo
import org.http4s.server.Server
import org.http4s.server.middleware.HSTS
import org.http4s.server.middleware.Logger as Http4sLogger
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.syntax.*
import org.typelevel.otel4s.context.ContextManager
import org.typelevel.otel4s.metrics.MeterProvider
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.TracerProvider
import pureconfig.*

import java.io.FileInputStream
import java.nio.file.Files as JavaFiles
import java.nio.file.Path
import java.security.KeyStore
import java.security.Security
import javax.net.ssl.KeyManagerFactory
import javax.net.ssl.SSLContext
import javax.net.ssl.TrustManagerFactory
import scala.concurrent.duration.*

object WebServerLauncher extends IOApp with LogInitialization {
  val ServiceName: String = "observe-server"

  // Try to load configs for deployment and staging and fall back to the common one in the class path
  private def config[F[_]: {Sync, Logger}](base: Path): F[ConfigObjectSource] =
    for
      confDir           = base.resolve("conf")
      localDir          = confDir.resolve("local")
      subsystemsConf    = SubsystemControlModesFile.path(base)
      deprecatedConf    = localDir.resolve("systems.conf")
      subsystemsPresent = JavaFiles.exists(subsystemsConf)
      deprecatedPresent = JavaFiles.exists(deprecatedConf)
      _                <- warn"systems.conf is deprecated, rename it to subsystems.conf: $deprecatedConf"
                            .whenA(!subsystemsPresent && deprecatedPresent)
      _                <- warn"$deprecatedConf is ignored because $subsystemsConf exists; delete it"
                            .whenA(subsystemsPresent && deprecatedPresent)
      overridesConf     =
        if !subsystemsPresent && deprecatedPresent then deprecatedConf
        else subsystemsConf
      secretsConf       = localDir.resolve("secrets.conf")
      site              = sys.env.get("SITE").getOrElse(sys.error("SITE environment variable not set"))
      siteConf          = confDir.resolve(site).resolve("site.conf")
      _                <- info"Loading configuration:"
      _                <- info" - $overridesConf (present: ${JavaFiles.exists(overridesConf)}), with fallback:"
      _                <- info" - $secretsConf (present: ${JavaFiles.exists(secretsConf)}), with fallback:"
      _                <- info" - $siteConf (present: ${JavaFiles.exists(siteConf)}), with fallback:"
      _                <- info" - <resources>/base.conf"
      source            = ConfigSource
                            .file(overridesConf)
                            .optional
                            .withFallback:
                              ConfigSource
                                .file(secretsConf)
                                .optional
                                .withFallback:
                                  ConfigSource
                                    .file(siteConf)
                                    .optional
                                    .withFallback(ConfigSource.resources("base.conf"))
      migrated         <- migrateDeprecatedKeys(source)
    yield migrated

  // Accept the deprecated observe-engine.system-control key, with a warning
  private def migrateDeprecatedKeys[F[_]: {Sync, Logger}](
    source: ConfigObjectSource
  ): F[ConfigObjectSource] =
    Sync[F]
      .delay(source.config())
      .flatMap:
        case Right(c) if hasDeprecatedSystemControl(c) =>
          warn"$DeprecatedSystemControlKey is deprecated, rename it to $SubsystemControlModesKey"
            .as(ConfigSource.fromConfig(migrateSystemControl(c)))
        case _                                         => source.pure[F]

  private def makeContext[F[_]: Sync](tls: TLSConfig): F[SSLContext] = Sync[F].delay {
    val ksStream   = new FileInputStream(tls.keyStore.toFile.getAbsolutePath)
    val ks         = KeyStore.getInstance("JKS")
    ks.load(ksStream, tls.keyStorePwd.toCharArray)
    ksStream.close()
    val trustStore = StoreInfo(tls.keyStore.toFile.getAbsolutePath, tls.keyStorePwd)

    val tmf = {
      val ksStream = new FileInputStream(trustStore.path)

      val ks = KeyStore.getInstance("JKS")
      ks.load(ksStream, tls.keyStorePwd.toCharArray)
      ksStream.close()

      val tmf = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)

      tmf.init(ks)
      tmf.getTrustManagers
    }

    val kmf = KeyManagerFactory.getInstance(
      Option(Security.getProperty("ssl.KeyManagerFactory.algorithm"))
        .getOrElse(KeyManagerFactory.getDefaultAlgorithm)
    )

    kmf.init(ks, tls.certPwd.toCharArray)

    val context = SSLContext.getInstance("TLS")
    context.init(kmf.getKeyManagers, tmf, null)
    context
  }

  private def tlsContext[F[_]: {Sync, Network}](tls: TLSConfig): F[Option[TLSContext[F]]] =
    (for {
      ssl <- OptionT.liftF(makeContext[F](tls))
    } yield Network[F].tlsContext.fromSSLContext(ssl)).value

  // We need to manually update the configuration of the logging subsystem
  // to support capturing log messages and forwarding them to connected clients.
  private def logToClients[F[_]: Sync](
    out:        Topic[F, (Option[ClientId], ClientEvent)],
    dispatcher: Dispatcher[F]
  ): F[Unit] =
    Sync[F].delay:
      import ch.qos.logback.classic.AsyncAppender
      import ch.qos.logback.classic.Logger as LogbackLogger
      import ch.qos.logback.classic.LoggerContext
      import org.slf4j.LoggerFactory

      val asyncAppender = new AsyncAppender
      val appender      = new SubscriptionAppender[F](out)(using dispatcher)

      Option(LoggerFactory.getILoggerFactory)
        .collect:
          case lc: LoggerContext => lc
        .foreach: ctx =>
          asyncAppender.setContext(ctx)
          appender.setContext(ctx)
          asyncAppender.addAppender(appender)

      Option(LoggerFactory.getLogger("observe"))
        .collect:
          case l: LogbackLogger => l
        .foreach: l =>
          l.addAppender(asyncAppender)
          asyncAppender.start()
          appender.start()

  private def jwtReader[F[_]: Concurrent](sso: LucumaSSOConfiguration): SsoJwtReader[F] =
    SsoJwtReader(JwtDecoder.withPublicKey(sso.publicKey))

  private def ssoClient[F[_]: {Async, Logger}](
    httpClient: Client[F],
    sso:        LucumaSSOConfiguration
  ): Resource[F, SsoClient[F, User]] =
    Resource.eval(
      SsoClient
        .initial(
          serviceJwt = sso.serviceToken,
          ssoRoot = sso.ssoUrl,
          jwtReader = jwtReader[F](sso),
          httpClient = httpClient
        )
        .map(_.map(_.user))
    )

  /** Resource that yields the running web server */
  private def webServer[
    F[
      _
    ]: {Async, Tracer, TracerProvider, MeterProvider, ContextManager, Logger, Files, Network,
      Compression}
  ](
    conf:                       ObserveConfiguration,
    clientsDb:                  ClientsSetDb[F],
    ssoClient:                  SsoClient[F, User],
    oe:                         ObserveEngine[F],
    savedSubsystemControlModes: Ref[F, SubsystemControlModes],
    subsystemsFile:             Path,
    baseDir:                    Path,
    shutdown:                   F[Unit]
  ): Resource[F, Server] = {

    val commandRoutes: ObserveCommandRoutes[F] = ObserveCommandRoutes(ssoClient, oe)

    val hsts: Endo[HttpApp[F]] =
      if conf.webServer.tls.isDefined then HSTS(_, HstsMiddleware.Header) else identity

    val staticRoutes: HttpRoutes[F] = StaticRoutes[F](baseDir).service

    def router(
      wsb:                          WebSocketBuilder2[F],
      events:                       Topic[F, (Option[ClientId], ClientEvent)]
    ): HttpRoutes[F] =
      Router[F](
        "/"                       -> staticRoutes,
        "/api/observe/guide"      -> GuideConfigDbRoutes(oe.services.guideDb).service,
        "/api/observe"            -> commandRoutes.service,
        "/api/observe/ping"       -> PingRoutes(ssoClient).service,
        "/api/observe/subsystems" -> SubsystemControlModesRoutes(
          ssoClient,
          oe,
          conf.site,
          savedSubsystemControlModes,
          subsystemsFile,
          events,
          shutdown
        ).service,
        "/api/observe/events"     -> ObserveEventRoutes(
          conf.site,
          conf.environment,
          conf.observeEngine.odbWs,
          conf.lucumaSSO.ssoUrl,
          conf.exploreBaseUrl,
          clientsDb,
          oe,
          events,
          wsb,
          conf.observeEngine.subsystemControlModes,
          savedSubsystemControlModes,
          conf.otel.effectiveClientEndpoint
        ).service
      )

    def tracePathIds(routes: HttpRoutes[F]): HttpRoutes[F] =
      Kleisli: (req: Request[F]) =>
        val attributes =
          ObserveCommandRoutes.pathAttributes(req.uri.path.segments.map(_.decoded()).toList)
        OptionT
          .liftF(Tracer[F].currentSpanOrNoop.flatMap(_.addAttributes(attributes*)))
          .whenA(attributes.nonEmpty) *> routes(req)

    def instrumentation: Resource[F, Endo[HttpApp[F]]] =
      Resource.eval:
        HttpInstrumentation.server[F](
          routeClassifier = commandRoutes.routeClassifier,
          recordHeaders = true
        )

    def builder(
      events:     Topic[F, (Option[ClientId], ClientEvent)],
      instrument: Endo[HttpApp[F]]
    ): EmberServerBuilder[F] =
      EmberServerBuilder
        .default[F]
        .withHost(conf.webServer.host)
        .withPort(conf.webServer.port)
        .withHttpWebSocketApp: wsb =>
          instrument:
            hsts:
              TracingMiddleware
                .traceUser(ssoClient):
                  tracePathIds:
                    Http4sLogger
                      .httpRoutes(logHeaders = false, logBody = false)(router(wsb, events))
                .orNotFound
        // Ember waits for open connections before shutting down (30s by default), and the client
        // websockets hold it for the whole wait. Clients reconnect on their own.
        .withShutdownTimeout(2.seconds)

    def builderWithTLS(
      events:     Topic[F, (Option[ClientId], ClientEvent)],
      instrument: Endo[HttpApp[F]]
    ): Resource[F, Server] =
      Resource
        .eval(
          conf.webServer.tls
            .traverse(tlsContext)
            .map(_.flatten)
            .map:
              _.fold(builder(events, instrument))(
                builder(events, instrument).withTLS(_, TLSParameters.Default)
              )
            .map(_.build)
        )
        .flatten

    for {
      instrument <- instrumentation
      wst        <- Resource.eval(Topic[F, (Option[ClientId], ClientEvent)])
      dispatcher <- Dispatcher.parallel[F]
      _          <- Resource.eval(logToClients(wst, dispatcher))
      _          <- oe.clientEventStream
                      .evalMap: targetedClientEvent =>
                        wst.publish1(targetedClientEvent.clientId, targetedClientEvent.event)
                      .compile
                      .drain
                      .background
      server     <- builderWithTLS(wst, instrument)
    } yield server

  }

  private def redirectWebServer[F[_]: {Logger, Async, Network, Compression}](
    conf:    WebServerConfiguration,
    guideDb: GuideConfigDb[F]
  ): Resource[F, Server] = {
    val router = Router[F](
      "/api/observe/guide" -> GuideConfigDbRoutes(guideDb).service,
      "/"                  -> new RedirectToHttpsRoutes[F](443, conf.externalBaseUrl).service
    )

    EmberServerBuilder
      .default[F]
      .withHost(conf.host)
      .withPort(conf.insecurePort)
      .withHttpApp:
        Http4sLogger
          .httpRoutes(logHeaders = false, logBody = false)(router)
          .orNotFound
      .withShutdownTimeout(2.seconds)
      .build
  }

  private def tracingBackend(conf: OtelConfiguration): String =
    (conf.endpoint, conf.key) match
      case (Some(endpoint), Some(_)) => s"OpenTelemetry (OTLP) endpoint=$endpoint"
      case _                         => "No-op (silent)"

  private def printBanner[F[_]: Logger](conf: ObserveConfiguration): F[Unit] = {
    val runtime    = Runtime.getRuntime
    val memorySize = java.lang.management.ManagementFactory
      .getOperatingSystemMXBean()
      .asInstanceOf[com.sun.management.OperatingSystemMXBean]
      .getTotalMemorySize()
    val banner     = """
   ____  __
  / __ \/ /_  ________  ______   _____
 / / / / __ \/ ___/ _ \/ ___/ | / / _ \
/ /_/ / /_/ (__  )  __/ /   | |/ /  __/
\____/_.___/____/\___/_/    |___/\___/

"""
    val msg        =
      s"""
      | Start web server for site ${conf.site} on ${conf.environment} environment, version ${OcsBuildInfo.version}
      | Connected to odb by HTTP at ${conf.observeEngine.odbHttp} and by WS at ${conf.observeEngine.odbWs}
      | Navigate at ${conf.observeEngine.navigateHttp} (TCS control: ${conf.observeEngine.subsystemControlModes.tcs})
      |
      | cores              : ${runtime.availableProcessors()}
      | current JVM memory : ${runtime.totalMemory() / 1024 / 1024} MB
      | maximum JVM memory : ${runtime.maxMemory() / 1024 / 1024} MB
      | total RAM          : ${memorySize / 1024 / 1024} MB
      | java version       : ${System.getProperty("java.version")}
      | Tracing            : ${tracingBackend(conf.otel)}
      |
      | Go to https://${conf.webServer.host}:${conf.webServer.port}
      |"""
    Logger[F].info(banner + msg)
  }

  // We build a client with the default retry policy, which will retry GET requests as
  // well as non-GET requests that contain the `Idempotency-Key` header (which we set in `OdbProxy`).
  private def mkClient[F[_]: {Async, Network, Logger, Tracer}](
    timeout: FiniteDuration
  ): Resource[F, Client[F]] =
    EmberClientBuilder
      .default[F]
      .withTimeout(timeout)
      .withLogger(SpanEventLogger(Logger[F]))
      .build

  private def engineIO(
    conf:       ObserveConfiguration,
    httpClient: Client[IO]
  )(using Logger[IO], OtelServices[IO]): Resource[IO, ObserveEngine[IO]] =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    for {
      client <- Resource.eval(HttpInstrumentation.client[IO].map(_(httpClient)))
      caS    <- Resource.eval(CaServiceInit.caInit[IO](conf.observeEngine))
      sys    <- Services.build(conf.site,
                               client,
                               conf.observeEngine,
                               conf.lucumaSSO,
                               caS,
                               conf.webServer.externalBaseUrl
                )
      seqE   <-
        Resource.eval(ObserveEngine.build(conf.site, sys, conf.observeEngine, conf.environment))
    } yield seqE

  private def publishStats[F[_]: Temporal](cs: ClientsSetDb[F]): Stream[F, Unit] =
    Stream.fixedRate[F](10.minute).flatMap(_ => Stream.eval(cs.report))

  /** Reads the configuration and launches the observe engine and web server */
  /** Exit code used when the server stops on a user's restart request, to tell it from a crash. */
  val RestartExitCode: ExitCode = ExitCode(3)

  def observe: IO[ExitCode] = {

    val observe: Resource[IO, IO[Unit]] =
      for // Initialize log before the engine is setup
        given Logger[IO]       <- Resource.eval(setupLogger[IO])
        base                   <- Resource.eval(baseDir[IO])
        conf                   <- Resource.eval(config[IO](base).flatMap(loadConfiguration[IO]))
        given OtelServices[IO] <- ObserveOtel.resource[IO](
                                    ServiceName,
                                    OcsBuildInfo.version,
                                    conf.site,
                                    conf.environment,
                                    conf.otel
                                  )
        _                      <- Resource.eval(printBanner(conf))
        cli                    <- mkClient[IO](conf.observeEngine.dhsTimeout)
        cs                     <- Resource.eval:
                                    Ref.of[IO, ClientsSetDb.ClientsSet](Map.empty).map(ClientsSetDb.apply[IO](_))
        _                      <- Resource.eval(publishStats(cs).compile.drain.start)
        engine                 <- engineIO(conf, cli)
        _                      <- redirectWebServer(conf.webServer, engine.services.guideDb)
        sso                    <- ssoClient(cli, conf.lucumaSSO)
        subsystemsFile          = SubsystemControlModesFile.path(base)
        saved                  <- Resource.eval:
                                    Ref.of[IO, SubsystemControlModes](conf.observeEngine.subsystemControlModes)
        restartSignal          <- Resource.eval(Deferred[IO, Unit])
        _                      <-
          webServer(
            conf,
            cs,
            sso,
            engine,
            saved,
            subsystemsFile,
            base,
            restartSignal.complete(()).void
          )
      yield restartSignal.get *> Logger[IO].info("Restarting on user request")

    // Completing the signal releases every resource and the process exits so that the container's
    // restart policy starts it again. The exit code must be non-zero: on ExitCode.Success IOApp
    // returns from main without calling System.exit, and the non-daemon threads of the EPICS
    // libraries keep the JVM alive.
    observe.use(identity).as(RestartExitCode)
  }

  /** Reads the configuration and launches the observe */
  override def run(args: List[String]): IO[ExitCode] =
    observe.guaranteeCase:
      case Outcome.Errored(e) => IO.println(s"Observe exited with error $e")
      case _                  => IO.unit

}
