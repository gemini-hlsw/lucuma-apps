// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import cats.Monad
import cats.effect.Async
import cats.effect.IO
import cats.effect.Resource
import cats.effect.Temporal
import cats.effect.kernel.Ref
import cats.effect.std.SecureRandom
import cats.effect.std.UUIDGen
import cats.syntax.all.*
import clue.FetchClient
import clue.http4s.Http4sHttpBackend
import clue.http4s.Http4sHttpClient
import clue.http4s.Http4sWebSocketBackend
import clue.http4s.Http4sWebSocketClient
import clue.http4s.given
import clue.otel4s.Otel4sMiddleware
import clue.websocket.ReconnectionStrategy
import edu.gemini.epics.acm.CaService
import fs2.io.net.tls.TLSContext
import giapi.client.ghost.GhostClient
import giapi.client.igrins2.Igrins2Client
import giapi.client.scorpio.ScorpioClient
import io.circe.syntax.*
import lucuma.core.enums.Site
import lucuma.schemas.NavigateDB
import lucuma.schemas.ObservationDB
import mouse.boolean.*
import observe.model.CurrentConditions
import observe.model.SubsystemOverrides
import observe.model.config.*
import observe.model.enums.SubsystemControlMode
import observe.model.odb.ObsRecordedIds
import observe.server.altair.*
import observe.server.flamingos2.*
import observe.server.gcal.*
import observe.server.gems.*
import observe.server.ghost.*
import observe.server.gmos.*
import observe.server.gmos.GmosController.GmosSite
import observe.server.gnirs.*
import observe.server.gsaoi.*
import observe.server.gws.*
import observe.server.igrins2.Igrins2Controller
import observe.server.igrins2.Igrins2ControllerDisabled
import observe.server.igrins2.Igrins2ControllerSim
import observe.server.keywords.*
import observe.server.odb.DummyOdbCommands
import observe.server.odb.DummyOdbProxy
import observe.server.odb.OdbCommands
import observe.server.odb.OdbCommandsImpl
import observe.server.odb.OdbEventSender
import observe.server.odb.OdbProxy
import observe.server.odb.StepSpans
import observe.server.scorpio.ScorpioController
import observe.server.scorpio.ScorpioControllerDisabled
import observe.server.scorpio.ScorpioControllerSim
import observe.server.tcs.*
import org.http4s.AuthScheme
import org.http4s.Credentials
import org.http4s.Headers
import org.http4s.client.Client
import org.http4s.client.middleware.Retry
import org.http4s.client.middleware.RetryPolicy
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.Authorization
import org.http4s.jdkhttpclient.JdkWSClient
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.otel4s.trace.Tracer

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.DurationInt
import scala.concurrent.duration.FiniteDuration

case class Services[F[_]] private[server] (
  odb:                 OdbProxy[F],
  dhs:                 DhsClientProvider[F],
  tcsSouth:            TcsSouthController[F],
  tcsNorth:            TcsNorthController[F],
  gcal:                GcalController[F],
  flamingos2:          Flamingos2Controller[F],
  gmosSouth:           GmosSouthController[F],
  gmosNorth:           GmosNorthController[F],
  ghost:               GhostController[F],
  igrins2:             Igrins2Controller[F],
  scorpio:             ScorpioController[F],
  gnirs:               GnirsController[F],
  guideDb:             GuideConfigDb[F],
  tcsKeywordReader:    TcsKeywordsReader[F],
  conditionSetReader:  CurrentConditions => ConditionSetReader[F],
  gcalKeywordReader:   GcalKeywordReader[F],
  gmosKeywordReader:   GmosKeywordReader[F],
  gnirsKeywordReader:  GnirsKeywordReader[F],
  altairKeywordReader: AltairKeywordReader[F],
  gemsKeywordsReader:  GemsKeywordReader[F],
  gwsKeywordReader:    GwsKeywordReader[F]
)

object Services {

  // Navigate's configureStep only returns once the telescope has settled.
  private val NavigateTimeout: FiniteDuration     = 3.minutes
  // Navigate sends nothing until configureStep completes, so the socket idle timeout (60s by
  // default) must be longer than the request timeout, or it would end the request first.
  private val NavigateIdleTimeout: FiniteDuration = NavigateTimeout + 10.seconds

  case class Builder(
    settings:     ObserveEngineConfiguration,
    sso:          LucumaSSOConfiguration,
    service:      CaService,
    tops:         Map[String, String],
    instanceName: String
  )(using Logger[IO], LoggerFactory[IO], Temporal[IO], Tracer[IO]) {
    val reconnectionStrategy: ReconnectionStrategy =
      (attempt, reason) =>
        // Web Socket close codes: https://developer.mozilla.org/en-US/docs/Web/API/CloseEvent
        if (reason.toOption.flatMap(_.toOption.flatMap(_.code)).exists(_ === 1000))
          none
        else // Increase the delay to get exponential backoff with a minimum of 1s and a max of 1m
          FiniteDuration(
            math.min(60.0, math.pow(2, attempt.toDouble - 1)).toLong,
            TimeUnit.SECONDS
          ).some

    private val WsReconnectStrategy: ReconnectionStrategy =
      (attempt, _) =>
        // Increase the delay to get exponential backoff with a minimum of 1s and a max of 30s
        // TODO If it's a Not authorized, do not backoff, retry on constant period.
        FiniteDuration(
          math.min(30.0, math.pow(2, attempt.toDouble - 1)).toLong,
          TimeUnit.SECONDS
        ).some

    private val authHeader = Authorization(Credentials.Token(AuthScheme.Bearer, sso.serviceToken))

    /**
     * Retries the event mutations when the ODB fails them with a 5xx or a timeout. Ember's own
     * policy only covers dead pooled connections, and the ODB does return a 500 under write
     * contention. `defaultRetriable` only retries requests carrying an `Idempotency-Key`, which is
     * exactly the set of calls that are safe to repeat.
     */
    private def retryingOdbEvents[F[_]: Temporal](base: Client[F]): Client[F] =
      Retry[F](RetryPolicy[F](RetryPolicy.exponentialBackoff(maxWait = 5.seconds, maxRetry = 20)))(
        base
      )

    def odbProxy[F[_]: {Async, Logger, SecureRandom, Tracer}](
      httpClient: Client[F]
    ): Resource[F, OdbProxy[F]] =
      for
        // Http client used ONLY for recording events, hence the retries.
        given Http4sHttpBackend[F]      = Http4sHttpBackend(retryingOdbEvents(httpClient))
        fetchClient                    <- Resource.eval:
                                            Http4sHttpClient
                                              .of[F, ObservationDB](settings.odbHttp, "ODB", Headers(authHeader))
        tracingFetch                    = Otel4sMiddleware(fetchClient)
        wsClient                       <- JdkWSClient.simple[F]
        given Http4sWebSocketBackend[F] = Http4sWebSocketBackend[F](wsClient)
        innerClient                    <- Resource.eval:
                                            Http4sWebSocketClient.of[F, ObservationDB](
                                              settings.odbWs,
                                              "ODB-WS",
                                              WsReconnectStrategy
                                            )
        tracingWS                       = Otel4sMiddleware(innerClient)
        _                              <- Resource.make(
                                            tracingWS.connect:
                                              Map(
                                                Authorization.name.toString -> authHeader.credentials.renderString.asJson
                                              ).pure[F]
                                          )(_ => tracingWS.disconnect())
        idTracker                      <- Resource.eval(Ref.of[F, ObsRecordedIds](ObsRecordedIds.Empty))
        eventSender                    <- OdbEventSender[F]
        stepSpans                      <- Resource.eval(StepSpans[F])
        odbCommands: OdbCommands[F]     =
          if (settings.odbNotifications)
            OdbCommandsImpl[F](idTracker, eventSender, stepSpans)(using tracingFetch)
          else
            DummyOdbCommands[F]
      yield OdbProxy[F](odbCommands, stepSpans)(using tracingWS)

    /**
     * Client for Navigate, only built when Observe commands the TCS. It has its own http client
     * because `configureStep` only returns once the telescope has settled. Navigate's certificate
     * is not verified, as it is self signed and both systems run in the same closed network.
     * Navigate does the same when calling Observe.
     */
    def navigateClient: Resource[IO, Option[FetchClient[IO, NavigateDB]]] =
      if (settings.subsystemControlModes.tcs.command)
        for {
          tls                        <- TLSContext.Builder.forAsync[IO].insecureResource
          httpClient                 <- EmberClientBuilder
                                          .default[IO]
                                          .withTLSContext(tls)
                                          .withTimeout(NavigateTimeout)
                                          .withIdleConnectionTime(NavigateIdleTimeout)
                                          .build
          given Http4sHttpBackend[IO] = Http4sHttpBackend(httpClient)
          client                     <- Resource.eval:
                                          Http4sHttpClient.of[IO, NavigateDB](settings.navigateHttp, "Navigate")
        } yield Otel4sMiddleware(client).some
      else Resource.pure(none)

    def dhs[F[_]: {Async, Logger}](site: Site, httpClient: Client[F]): F[DhsClientProvider[F]] =
      if (settings.subsystemControlModes.dhs.command)
        new DhsClientProvider[F] {
          override def dhsClient(instrumentName: String): DhsClient[F] = new DhsClientHttp[F](
            httpClient,
            settings.dhsServer,
            settings.dhsMaxSize,
            instrumentName
          )
        }.pure[F]
      else
        DhsClientSim
          .apply[F](site)
          .map(client =>
            new DhsClientProvider[F] {
              override def dhsClient(instrumentName: String): DhsClient[F] =
                client
            }
          )

    // TODO make instruments controllers generalized on F
    def gcal: IO[(GcalController[IO], GcalKeywordReader[IO])] =
      if (settings.subsystemControlModes.gcal.realKeywords)
        GcalEpics
          .instance[IO](service, tops)
          .map(epicsSys =>
            (
              if (settings.subsystemControlModes.gcal.command) GcalControllerEpics(epicsSys)
              else GcalControllerSim[IO],
              GcalKeywordsReaderEpics(epicsSys)
            )
          )
      else (GcalControllerSim[IO], DummyGcalKeywordsReader[IO]).pure[IO]

    // The step configuration goes to Navigate only when the TCS is fully controlled. The client is
    // only built in that case, otherwise the TCS configuration is simulated.
    def tcsSouth(
      tcsEpicsO: => Option[TcsEpics[IO]],
      navigateO: Option[FetchClient[IO, NavigateDB]],
      site:      Site
    ): TcsSouthController[IO] =
      (tcsEpicsO, navigateO)
        .mapN { (tcsEpics, navigate) =>
          given FetchClient[IO, NavigateDB] = navigate
          if (site === Site.GS) TcsSouthControllerNavigate(tcsEpics)
          else TcsSouthControllerSim[IO]
        }
        .getOrElse(TcsSouthControllerSim[IO])

    def tcsNorth(
      tcsEpicsO: => Option[TcsEpics[IO]],
      navigateO: Option[FetchClient[IO, NavigateDB]],
      site:      Site
    ): TcsNorthController[IO] =
      (tcsEpicsO, navigateO)
        .mapN { (tcsEpics, navigate) =>
          given FetchClient[IO, NavigateDB] = navigate
          if (site === Site.GN) TcsNorthControllerNavigate(tcsEpics)
          else TcsNorthControllerSim[IO]
        }
        .getOrElse(TcsNorthControllerSim[IO])

    // Altair is not configured by Observe, but its status is read for the FITS keywords
    def altairKeywordReader: IO[AltairKeywordReader[IO]] =
      if (settings.subsystemControlModes.altair.realKeywords)
        AltairEpics.instance[IO](service, tops).map(AltairKeywordReaderEpics(_))
      else
        AltairKeywordReaderDummy[IO].pure[IO]

    def tcsObjects(navigateO: Option[FetchClient[IO, NavigateDB]], site: Site): IO[
      (
        TcsNorthController[IO],
        TcsSouthController[IO],
        TcsKeywordsReader[IO],
        AltairKeywordReader[IO],
        CurrentConditions => ConditionSetReader[IO]
      )
    ] =
      for {
        tcsEpicsO <- settings.subsystemControlModes.tcs.realKeywords
                       .option(TcsEpics.instance[IO](service, tops))
                       .sequence
        altairKR  <- altairKeywordReader
        tcsNCtr    = tcsNorth(tcsEpicsO, navigateO, site)
        tcsSCtr    = tcsSouth(tcsEpicsO, navigateO, site)
        tcsKR      = tcsEpicsO.map(TcsKeywordsReaderEpics[IO]).getOrElse(DummyTcsKeywordsReader[IO])
        condsR     = tcsEpicsO
                       .map(ConditionSetReaderEpics.apply(site, _))
                       .getOrElse(DummyConditionSetReader(site))
      } yield (
        tcsNCtr,
        tcsSCtr,
        tcsKR,
        altairKR,
        condsR
      )

    // GeMS is not configured by Observe, but its status is read for the FITS keywords
    def gemsKeywordReader(gsaoiEpicsO: => Option[GsaoiEpics[IO]]): IO[GemsKeywordReader[IO]] =
      if (settings.subsystemControlModes.gems.realKeywords)
        GemsEpics.instance[IO](service, tops).map { gemsEpics =>
          gsaoiEpicsO
            .map(GemsKeywordReaderEpics[IO](gemsEpics, _))
            .getOrElse(GemsKeywordReaderDummy[IO])
        }
      else GemsKeywordReaderDummy[IO].pure[IO]

    def gsaoi(
      gsaoiEpicsO: => Option[GsaoiEpics[IO]]
    ): IO[(GsaoiFullHandler[IO], GsaoiKeywordReader[IO])] =
      gsaoiEpicsO
        .map { gsaoiEpics =>
          /*if (settings.subsystemControlModes.gsaoi.command) GsaoiControllerEpics(gsaoiEpics).pure[IO]
            else*/
          GsaoiControllerSim[IO]
            .map((_, GsaoiKeywordReaderEpics(gsaoiEpics)))
        }
        .getOrElse(GsaoiControllerSim[IO].map((_, GsaoiKeywordReaderDummy[IO])))

    def gemsObjects: IO[
      (GemsKeywordReader[IO], GsaoiController[IO], GsaoiKeywordReader[IO])
    ] =
      for {
        gsaoiEpicsO        <- settings.subsystemControlModes.gsaoi.realKeywords
                                .option(GsaoiEpics.instance[IO](service, tops))
                                .sequence
        a                  <- gsaoi(gsaoiEpicsO)
        (gsaoiCtr, gsaoiKR) = a
        gemsKR             <- gemsKeywordReader(gsaoiEpicsO)
      } yield (gemsKR, gsaoiCtr, gsaoiKR)

    /*
     * Type parameters are
     * E: Instrument EPICS class
     * C: Instrument controller class
     * K: Instrument keyword reader class
     */
    def instObjects[F[_]: Monad, E, C, K](
      ctrl:                 SubsystemControlMode,
      epicsBuilder:         (CaService, Map[String, String]) => F[E],
      realCtrlBuilder:      (=> E) => C,
      simCtrlBuilder:       => F[C],
      realKeyReaderBuilder: E => K,
      simKeyReaderBuilder:  => K
    ): F[(C, K)] =
      if (ctrl.realKeywords)
        epicsBuilder(service, tops).flatMap(epicsSys =>
          (
            if (ctrl.command) realCtrlBuilder(epicsSys).pure[F]
            else simCtrlBuilder
          ).map((_, realKeyReaderBuilder(epicsSys)))
        )
      else
        simCtrlBuilder.map((_, simKeyReaderBuilder))

    def gnirs: IO[(GnirsController[IO], GnirsKeywordReader[IO])] =
      instObjects(
        settings.subsystemControlModes.gnirs,
        GnirsEpics.instance[IO],
        GnirsControllerEpics.apply[IO],
        GnirsControllerSim.apply[IO],
        GnirsKeywordReaderEpics[IO],
        GnirsKeywordReaderDummy[IO]
      )
    //
    //    def niri: IO[(NiriController[IO], NiriKeywordReader[IO])] =
    //      instObjects(
    //        settings.subsystemControlModes.niri,
    //        NiriEpics.instance[IO],
    //        NiriControllerEpics.apply[IO],
    //        NiriControllerSim.apply[IO],
    //        NiriKeywordReaderEpics[IO],
    //        NiriKeywordReaderDummy[IO]
    //      )
    //
    //    def nifs: IO[(NifsController[IO], NifsKeywordReader[IO])] =
    //      instObjects(
    //        settings.subsystemControlModes.nifs,
    //        NifsEpics.instance[IO],
    //        NifsControllerEpics.apply[IO],
    //        NifsControllerSim.apply[IO],
    //        NifsKeywordReaderEpics[IO],
    //        NifsKeywordReaderDummy[IO]
    //      )

    def gmosSouth(gmosEpicsO: Option[GmosEpics[IO]], site: Site): IO[GmosSouthController[IO]] =
      gmosEpicsO
        .filter(_ => settings.subsystemControlModes.gmos.command && site === Site.GS)
        .map(GmosSouthControllerEpics.apply[IO](_).pure[IO])
        .getOrElse(GmosControllerSim.south[IO])

    def gmosNorth(gmosEpicsO: Option[GmosEpics[IO]], site: Site): IO[GmosNorthController[IO]] =
      gmosEpicsO
        .filter(_ => settings.subsystemControlModes.gmos.command && site === Site.GN)
        .map(GmosNorthControllerEpics.apply[IO](_).pure[IO])
        .getOrElse(GmosControllerSim.north[IO])

    def gmosObjects(
      site: Site
    ): IO[(GmosSouthController[IO], GmosNorthController[IO], GmosKeywordReader[IO])] =
      for {
        gmosEpicsO   <- settings.subsystemControlModes.gmos.realKeywords
                          .option(GmosEpics.instance[IO](service, tops))
                          .sequence
        gmosSouthCtr <- gmosSouth(gmosEpicsO, site)
        gmosNorthCtr <- gmosNorth(gmosEpicsO, site)
        gmosKR        = gmosEpicsO.map(GmosKeywordReaderEpics[IO]).getOrElse(GmosKeywordReaderDummy[IO])
      } yield (gmosSouthCtr, gmosNorthCtr, gmosKR)

    def flamingos2: IO[Flamingos2Controller[IO]] =
      if (settings.subsystemControlModes.flamingos2.command)
        Flamingos2Epics.instance[IO](service, tops).map(Flamingos2ControllerEpics(_))
      else if (settings.instForceError) Flamingos2ControllerSimBad[IO](settings.failAt)
      else Flamingos2ControllerSim[IO]

    def ghost[F[_]: {Async, Logger, UUIDGen}](
      httpClient:   Client[F],
      instanceName: String
    ): Resource[F, GhostController[F]] =
      if (settings.subsystemControlModes.ghost.command) {
        def ghostClient: Resource[F, GhostClient[F]] =
          GhostClient
            .ghostClient[F](s"ghost-observe-$instanceName", settings.ghostUrl.value.renderString)

        def ghostGDS: Resource[F, GdsClient[F]] =
          Resource.pure[F, GdsClient[F]](
            GdsClient.xmlrpc(if (settings.subsystemControlModes.ghost.command) httpClient
                             else GdsClient.xmlrpc.alwaysOkClient[F],
                             settings.ghostGds.value
            )
          )

        (ghostClient, ghostGDS).mapN(GhostController(_, _))
      } else
        Resource.eval(GhostControllerSim[F])

    def igrins2[F[_]: {Async, Logger, UUIDGen}](
      httpClient:   Client[F],
      instanceName: String
    ): Resource[F, Igrins2Controller[F]] =
      if (settings.subsystemControlModes.igrins2.command) {
        def igrins2Client: Resource[F, Igrins2Client[F]] =
          Igrins2Client.igrins2Client[F](s"igrins2-observe-$instanceName",
                                         settings.igrins2Url.value.renderString
          )

        def igrins2GDS: Resource[F, GdsClient[F]] =
          Resource.pure[F, GdsClient[F]](
            GdsClient.json(if (settings.subsystemControlModes.igrins2.command) httpClient
                           else GdsClient.json.alwaysOkClient[F],
                           settings.igrins2Gds.value
            )
          )

        (igrins2Client, igrins2GDS).mapN(Igrins2Controller(_, _))
      } else
        Resource.eval(Igrins2ControllerSim[F])

    def scorpio[F[_]: {Async, Logger, LoggerFactory, UUIDGen}](
      httpClient:   Client[F],
      instanceName: String
    ): Resource[F, ScorpioController[F]] =
      if (settings.subsystemControlModes.scorpio.command)
        ScorpioClient
          .scorpioClient[F](s"scorpio-observe-$instanceName",
                            settings.scorpioUrl.value.renderString
          )
          .map(ScorpioController(_, GdsClient.json(httpClient, settings.scorpioGds.value)))
      else
        Resource.eval(ScorpioControllerSim[F])

    def gws: IO[GwsKeywordReader[IO]] =
      if (settings.subsystemControlModes.gws.realKeywords)
        GwsEpics.instance[IO](service, tops).map(GwsKeywordsReaderEpics[IO])
      else GwsKeywordsReaderDummy[IO].pure[IO]

    /** Logs which subsystem failed to start, and in which control mode. */
    private def startup[A](subsystem: String, mode: Option[SubsystemControlMode])(
      r: Resource[IO, A]
    ): Resource[IO, A] =
      r.onError: e =>
        Resource.eval:
          Logger[IO].error(e):
            mode.fold(s"Could not start $subsystem"): m =>
              s"Could not start $subsystem in ${m.tag} mode. Check its settings, or set it to " +
                "simulated in subsystems.conf"

    def build(site: Site, httpClient: Client[IO]): Resource[IO, Services[IO]] =
      val modes: SubsystemControlModes = settings.subsystemControlModes
      for {
        odbProxy                               <- startup("ODB", none)(odbProxy[IO](httpClient))
        dhsClient                              <-
          startup("DHS", modes.dhs.some)(Resource.eval(dhs[IO](site, httpClient)))
        gcdb                                   <- Resource.eval(GuideConfigDb.newDb[IO])
        gcals                                  <- startup("GCAL", modes.gcal.some)(Resource.eval(gcal))
        (gcalCtr, gcalKR)                       = gcals
        navigateO                              <- startup("Navigate", modes.tcs.some)(navigateClient)
        v                                      <-
          startup("TCS", modes.tcs.some)(Resource.eval(tcsObjects(navigateO, site)))
        (tcsGN, tcsGS, tcsKR, altairKR, condsR) = v
        w                                      <- startup("GeMS", modes.gems.some)(Resource.eval(gemsObjects))
        (gemsKR, gsaoiCtr, gsaoiKR)             = w
        gnirsObjs                              <- startup("GNIRS", modes.gnirs.some)(Resource.eval(gnirs))
        (gnirsCtr, gnirsKR)                     = gnirsObjs
        f2Controller                           <-
          startup("Flamingos-2", modes.flamingos2.some)(Resource.eval(flamingos2))
        igrins2Ctr                             <-
          startup("IGRINS-2", modes.igrins2.some)(igrins2(httpClient, instanceName))
        //        (niriCtr, niriKR)                          <- Resource.eval(niri)
        //        (nifsCtr, nifsKR)                          <- Resource.eval(nifs)
        gms                                    <-
          startup("GMOS", modes.gmos.some)(Resource.eval(gmosObjects(site)))
        (gmosSouthCtr, gmosNorthCtr, gmosKR)    = gms
        //        gpiController                              <- gpi[IO](httpClient, instanceName)
        ghostController                        <-
          startup("GHOST", modes.ghost.some)(ghost[IO](httpClient, instanceName))
        scorpioCtr                             <-
          startup("Scorpio", modes.scorpio.some)(scorpio[IO](httpClient, instanceName))
        gwsKR                                  <- startup("GWS", modes.gws.some)(Resource.eval(gws))
      } yield Services[IO](
        odbProxy,
        dhsClient,
        tcsGS,
        tcsGN,
        gcalCtr,
        f2Controller,
        gmosSouthCtr,
        gmosNorthCtr,
        //        gsaoiCtr,
        //        gpiController,
        ghostController,
        //        niriCtr,
        //        nifsCtr,
        igrins2Ctr,
        scorpioCtr,
        gnirsCtr,
        gcdb,
        tcsKR,
        condsR,
        gcalKR,
        gmosKR,
        gnirsKR,
        //        niriKR,
        //        nifsKR,
        //        gsaoiKR,
        altairKR,
        gemsKR,
        gwsKR
      )
  }

  private def decodeTops(s: String): Map[String, String] =
    s.split("[=,]")
      .grouped(2)
      .collect { case Array(k, v) =>
        k.trim -> v.trim
      }
      .toMap

  def build(
    site:         Site,
    httpClient:   Client[IO],
    settings:     ObserveEngineConfiguration,
    sso:          LucumaSSOConfiguration,
    service:      CaService,
    instanceName: String
  )(using Temporal[IO], Logger[IO], LoggerFactory[IO], Tracer[IO]): Resource[IO, Services[IO]] =
    Builder(settings, sso, service, decodeTops(settings.tops), instanceName).build(site, httpClient)

  def dummy[F[_]: {Async, Logger}]: F[Services[F]] =
    GuideConfigDb
      .newDb[F]
      .map(guideDb =>
        new Services(
          new DummyOdbProxy[F],
          DhsClientProvider.dummy[F],
          TcsSouthControllerSim[F],
          TcsNorthControllerSim[F],
          GcalControllerSim[F],
          Flamingos2ControllerDisabled[F],
          GmosControllerDisabled[F, GmosController.GmosSite.South.type]("south"),
          GmosControllerDisabled[F, GmosController.GmosSite.North.type]("north"),
          GhostControllerDisabled[F],
          Igrins2ControllerDisabled[F],
          ScorpioControllerDisabled[F],
          GnirsControllerDisabled[F],
          guideDb,
          DummyTcsKeywordsReader[F],
          DummyConditionSetReader.apply[F](Site.GN),
          DummyGcalKeywordsReader[F],
          GmosKeywordReaderDummy[F],
          GnirsKeywordReaderDummy[F],
          AltairKeywordReaderDummy[F],
          GemsKeywordReaderDummy[F],
          GwsKeywordsReaderDummy[F]
        )
      )

  class OverriddenSubsystems[F[_]: {Async, Logger}](val services: Services[F]) {

    private val tcsSouthDisabled: TcsSouthController[F]     = new TcsSouthControllerDisabled[F]
    private val tcsNorthDisabled: TcsNorthController[F]     = new TcsNorthControllerDisabled[F]
    private val dhsDisabled: DhsClientProvider[F]           = (_: String) => new DhsClientDisabled[F]
    private val gcalDisabled: GcalController[F]             = new GcalControllerDisabled[F]
    private val flamingos2Disabled: Flamingos2Controller[F] = new Flamingos2ControllerDisabled[F]
    private val igrins2Disabled: Igrins2Controller[F]       = new Igrins2ControllerDisabled[F]
    private val scorpioDisabled: ScorpioController[F]       = new ScorpioControllerDisabled[F]
    private val gmosSouthDisabled: GmosSouthController[F]   =
      new GmosControllerDisabled[F, GmosSite.South.type]("GMOS-S")
    private val gmosNorthDisabled: GmosNorthController[F]   =
      new GmosControllerDisabled[F, GmosSite.North.type]("GMOS-N")
    private val ghostDisabled: GhostController[F]           = new GhostControllerDisabled[F]
    private val gnirsDisabled: GnirsController[F]           = new GnirsControllerDisabled[F]

    def tcsSouth(overrides: SubsystemOverrides): TcsSouthController[F] =
      if (overrides.isTcsEnabled.value) services.tcsSouth
      else tcsSouthDisabled

    def tcsNorth(overrides: SubsystemOverrides): TcsNorthController[F] =
      if (overrides.isTcsEnabled.value) services.tcsNorth
      else tcsNorthDisabled

    def dhs(overrides: SubsystemOverrides): DhsClientProvider[F] =
      if (overrides.isDhsEnabled.value) services.dhs
      else dhsDisabled

    def gcal(overrides: SubsystemOverrides): GcalController[F] =
      if (overrides.isGcalEnabled.value) services.gcal
      else gcalDisabled

    def flamingos2(overrides: SubsystemOverrides): Flamingos2Controller[F] =
      if (overrides.isInstrumentEnabled) services.flamingos2
      else flamingos2Disabled

    def gmosNorth(overrides: SubsystemOverrides): GmosNorthController[F] =
      if (overrides.isInstrumentEnabled.value) services.gmosNorth
      else gmosNorthDisabled

    def gmosSouth(overrides: SubsystemOverrides): GmosSouthController[F] =
      if (overrides.isInstrumentEnabled.value) services.gmosSouth
      else gmosSouthDisabled

    def igrins2(overrides: SubsystemOverrides): Igrins2Controller[F] =
      if (overrides.isInstrumentEnabled.value) services.igrins2
      else igrins2Disabled

    def scorpio(overrides: SubsystemOverrides): ScorpioController[F] =
      if (overrides.isInstrumentEnabled.value) services.scorpio
      else scorpioDisabled

    def ghost(overrides: SubsystemOverrides): GhostController[F] =
      if (overrides.isInstrumentEnabled) services.ghost
      else ghostDisabled

    def gnirs(overrides: SubsystemOverrides): GnirsController[F] =
      if (overrides.isInstrumentEnabled.value) services.gnirs
      else gnirsDisabled

  }
}
