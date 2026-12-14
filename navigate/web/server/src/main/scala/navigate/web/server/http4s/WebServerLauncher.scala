// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.web.server.http4s

import cats.Endo
import cats.Parallel
import cats.effect.*
import cats.effect.std.Dispatcher
import cats.effect.syntax.all.*
import cats.syntax.all.*
import clue.http4s.Http4sHttpBackend
import fs2.Stream
import fs2.compression.Compression
import fs2.io.file.Files
import fs2.io.net.Network
import fs2.io.net.tls.TLSContext
import grackle.http4s.Authenticator
import grackle.http4s.GraphQLRoutes
import grackle.http4s.RoutesConfig
import lucuma.common.middleware.HstsMiddleware
import lucuma.common.middleware.PlaygroundRedirect
import navigate.model.config.*
import navigate.server.CaServiceInit
import navigate.server.NavigateEngine
import navigate.server.NavigateFailure
import navigate.server.Services
import navigate.web.server.OcsBuildInfo
import navigate.web.server.common.LogInitialization
import navigate.web.server.common.RedirectToHttpsRoutes
import navigate.web.server.common.StaticRoutes
import navigate.web.server.common.baseDir
import navigate.web.server.config.*
import org.http4s.HttpApp
import org.http4s.HttpRoutes
import org.http4s.Response
import org.http4s.Uri
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.Router
import org.http4s.server.Server
import org.http4s.server.middleware.HSTS
import org.http4s.server.middleware.Logger as Http4sLogger
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.metrics.Meter.Implicits.noop
import org.typelevel.otel4s.trace.Tracer
import org.typelevel.otel4s.trace.Tracer.Implicits.noop
import pureconfig.ConfigObjectSource
import pureconfig.ConfigSource

import java.nio.file.Files as JavaFiles
import java.util.Locale
import scala.concurrent.duration.*

object WebServerLauncher extends IOApp with LogInitialization {
  private val ProxyRoute: Uri.Path = Uri.Path.empty / "db"

  private given Logger[IO] = Slf4jLogger.getLoggerFromName[IO]("navigate")

  // Try to load configs for deployment and staging and fall back to the common one in the class path
  private def config[F[_]: {Sync, Logger}]: F[ConfigObjectSource] =
    for
      confDir          <- baseDir[F].map(_.resolve("conf"))
      localDir          = confDir.resolve("local")
      subsystemsConf    = localDir.resolve("subsystems.conf")
      deprecatedConf    = localDir.resolve("systems.conf")
      subsystemsPresent = JavaFiles.exists(subsystemsConf)
      deprecatedPresent = JavaFiles.exists(deprecatedConf)
      _                <- Logger[F]
                            .warn(s"systems.conf is deprecated, rename it to subsystems.conf: $deprecatedConf")
                            .whenA(!subsystemsPresent && deprecatedPresent)
      overridesConf     =
        if !subsystemsPresent && deprecatedPresent then deprecatedConf
        else subsystemsConf
      secretsConf       = localDir.resolve("secrets.conf")
      site              = sys.env.get("SITE").getOrElse("develop")
      siteConf          = confDir.resolve(site).resolve("site.conf")
      _                <- Logger[F].info("Loading configuration:")
      _                <- Logger[F].info:
                            s" - $overridesConf (present: ${JavaFiles.exists(overridesConf)}), with fallback:"
      _                <- Logger[F].info:
                            s" - $secretsConf (present: ${JavaFiles.exists(secretsConf)}), with fallback:"
      _                <- Logger[F].info:
                            s" - $siteConf (present: ${JavaFiles.exists(siteConf)}), with fallback:"
      _                <- Logger[F].info(s" - <resources>/base.conf")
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

  // Accept the deprecated navigate-engine.system-control key, with a warning
  private def migrateDeprecatedKeys[F[_]: {Sync, Logger}](
    source: ConfigObjectSource
  ): F[ConfigObjectSource] =
    Sync[F]
      .delay(source.config())
      .flatMap:
        case Right(c) if hasDeprecatedSystemControl(c) =>
          Logger[F]
            .warn(
              s"$DeprecatedSystemControlKey is deprecated, rename it to $SubsystemControlModesKey"
            )
            .as(ConfigSource.fromConfig(migrateSystemControl(c)))
        case _                                         => source.pure[F]

  def makeContext[F[_]: Network](tls: TLSConfig): F[TLSContext[F]] =
    Network[F].tlsContext.fromKeyStoreFile(
      tls.keyStore,
      tls.keyStorePwd.toCharArray(),
      tls.certPwd.toCharArray()
    )

  /** Resource that yields the running web server */
  def webServer[F[_]: {Async, Files, Logger, Compression, Network}](
    conf:   NavigateConfiguration,
    topics: TopicManager[F],
    se:     NavigateEngine[F]
  ): Resource[F, Server] = {
    val ssl: F[Option[TLSContext[F]]] = conf.webServer.tls.traverse(makeContext[F])
    val routesConfig                  = RoutesConfig(graphQLPath = "graphql", wsPath = "ws".some)
    // The GraphQL routes log every subscription message at debug level. They get their own
    // logger so its level can be set in the logback configuration.
    val routesLogger: Logger[F]       =
      Slf4jLogger.getLoggerFromName[F]("navigate.web.server.http4s.GraphQlRoutes")

    val hsts: Endo[HttpApp[F]] =
      if conf.webServer.tls.isDefined then HSTS(_, HstsMiddleware.Header) else identity

    def router(
      wsBuilder:                     WebSocketBuilder2[F],
      proxyService:                  HttpRoutes[F],
      graphQLRoutes:                 GraphQLRoutes[F]
    ) = Router[F](
      "/"                 -> new StaticRoutes().service,
      "/navigate"         -> (new GraphQlRoutes(graphQLRoutes).service(wsBuilder) <+>
        PlaygroundRedirect(routesConfig)),
      ProxyRoute.toString -> proxyService
    )

    def loggedRoutes(
      wsBuilder:     WebSocketBuilder2[F],
      proxyService:  HttpRoutes[F],
      graphQLRoutes: GraphQLRoutes[F]
    ) =
      Http4sLogger.httpRoutes(logHeaders = false, logBody = false)(
        router(wsBuilder, proxyService, graphQLRoutes)
      )

    def builder(proxyService: HttpRoutes[F], graphQLRoutes: GraphQLRoutes[F]) =
      EmberServerBuilder
        .default[F]
        .withHost(conf.webServer.host)
        .withPort(conf.webServer.port)
        .withHttpWebSocketApp: wsb =>
          hsts:
            loggedRoutes(wsb, proxyService, graphQLRoutes).orNotFound

    for
      proxyService  <- ProxyBuilder.buildService[F](conf.webServer.proxyBaseUri, ProxyRoute)
      mapping       <- NavigateMappings[F](conf, se, topics).toResource
      graphQLRoutes <- GraphQLRoutes[F](mapping, Authenticator.open, routesConfig)(using
                         summon[Async[F]],
                         routesLogger,
                         summon[Tracer[F]],
                         summon[Meter[F]]
                       ).toResource
      build          = builder(proxyService, graphQLRoutes)
      server        <- ssl.toResource.flatMap(_.fold(build)(build.withTLS(_)).build)
    yield server
  }

  def redirectWebServer[F[_]: {Async, Network}](
    conf: WebServerConfiguration
  ): Resource[F, Server] = {
    val router = Router[F](
      "/" -> new RedirectToHttpsRoutes[F](443, conf.externalBaseUrl).service
    )

    EmberServerBuilder
      .default[F]
      .withHost(conf.host)
      .withPort(conf.insecurePort)
      .withHttpApp(router.orNotFound)
      .build
  }

  def printBanner[F[_]: Logger](conf: NavigateConfiguration): F[Unit] = {
    val banner = """
    _   __            _             __
   / | / /___ __   __(_)___ _____ _/ /____
  /  |/ / __ `/ | / / / __ `/ __ `/ __/ _ \
 / /|  / /_/ /| |/ / / /_/ / /_/ / /_/  __/
/_/ |_/\__,_/ |___/_/\__, /\__,_/\__/\___/
                    /____/

"""
    val msg    =
      s"""Start navigate server
        |  Site        : ${conf.site}
        |  Mode        : ${conf.mode} mode
        |  Version     : ${OcsBuildInfo.version}
        |  Web server  : ${conf.webServer.host}:${conf.webServer.port}
        |  External URL: ${conf.webServer.externalBaseUrl}
        |  ODB         : ${conf.navigateEngine.odb}
       """.stripMargin
    Logger[F].info(banner + msg)
  }

  // Logger of error of last resort.
  def logError[F[_]: Logger]: PartialFunction[Throwable, F[Unit]] = {
    case e: NavigateFailure =>
      Logger[F].error(e)(s"Navigate global error handler ${NavigateFailure.explain(e)}")
    case e: Exception       => Logger[F].error(e)("Navigate global error handler")
  }

  /** Reads the configuration and launches the navigate engine and web server */
  def navigate[I]: IO[ExitCode] = {

    // Override the default client config
    def client(timeout: Duration): Resource[IO, Client[IO]] =
      // Insecure as we call observe with self signed certificates
      TLSContext.Builder.forAsync[IO].insecureResource.flatMap { tls =>
        EmberClientBuilder
          .default[IO]
          .withTLSContext(tls)
          .withTimeout(timeout)
          .build
      }

    def engineIO(
      conf:       NavigateConfiguration,
      httpClient: Client[IO]
    ): Resource[IO, NavigateEngine[IO]] =
      for {
        backend <- Resource.pure(Http4sHttpBackend(httpClient))
        dspt    <- Dispatcher.sequential[IO]
        cas     <- CaServiceInit.caInit[IO](conf.navigateEngine)
        sys     <-
          Services
            .build[IO](conf.site, httpClient, conf, cas)(using
              Async[IO],
              Logger[IO],
              backend,
              dspt,
              Parallel[IO]
            )
        seqE    <- Resource.eval[IO, NavigateEngine[IO]](
                     NavigateEngine.build[IO](conf.site, sys, conf.navigateEngine)
                   )
      } yield seqE

    def publishStats[F[_]: Temporal](cs: ClientsSetDb[F]): Stream[F, Unit] =
      Stream.fixedRate[F](10.minute).flatMap(_ => Stream.eval(cs.report))

    val HttpClientTimeout: Duration = 40.seconds

    val navigate: Resource[IO, ExitCode] =
      for {
        _      <- Resource.eval(IO.delay(Locale.setDefault(Locale.ENGLISH)))
        _      <- Resource.eval(configLog[IO]) // Initialize log before the engine is setup
        conf   <- Resource.eval(config[IO].flatMap(loadConfiguration[IO]))
        _      <- Resource.eval(printBanner(conf))
        dsp    <- Dispatcher.sequential[IO]
        cli    <- client(HttpClientTimeout)
        topics <- TopicManager.create[IO](dsp)
        cs     <- Resource.eval(ClientsSetDb.create[IO])
        _      <- Resource.eval(publishStats(cs).compile.drain.start)
        engine <- engineIO(conf, cli)
        _      <- webServer[IO](conf, topics, engine)
        f      <- topics.startAll(engine)
        _      <- Resource.eval(f.join)        // We need to join to catch uncaught errors
      } yield ExitCode.Success

    navigate.use(_ => IO.never)

  }

  /** Reads the configuration and launches Navigate */
  override def run(args: List[String]): IO[ExitCode] =
    navigate.guaranteeCase { oc =>
      if (oc.isSuccess) IO.unit
      else IO(Console.println(s"Exit code $oc")) // scalastyle:off console.io
    }

}
