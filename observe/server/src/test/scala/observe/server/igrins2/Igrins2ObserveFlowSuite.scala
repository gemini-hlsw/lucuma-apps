// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.igrins2

import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.Ref
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.SignallingRef
import io.circe.Json
import lucuma.core.enums.Breakpoint
import lucuma.core.enums.ExecutionEnvironment
import lucuma.core.enums.Igrins2SlitOffsetPreset
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.Site
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2SVCImages
import lucuma.core.model.sequence.igrins2.Igrins2StaticConfig
import lucuma.core.refined.auto.*
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import observe.model.ClientId
import observe.model.CurrentConditions
import observe.model.Observer
import observe.model.SequenceStatus
import observe.model.dhs.ImageFileId
import observe.model.enums.RunOverride
import observe.server.EngineState
import observe.server.ODBSequencesLoader
import observe.server.ObserveEngine
import observe.server.ObserveEngineImpl
import observe.server.TestCommon
import observe.server.engine.Engine
import observe.server.engine.user
import observe.server.keywords.GdsClient
import observe.server.odb.TestOdbProxy
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.syntax.all.*

import java.util.UUID

/**
 * Runs one IGRINS-2 step in the simulator and records what GDS and the ODB receive. IGRINS-2 uses
 * the default observe flow, as GHOST does, so this guards the flow of the instruments that write
 * one file for each observe command.
 */
class Igrins2ObserveFlowSuite extends TestCommon:
  import TestCommon.*

  private val clientId: ClientId = ClientId(UUID.randomUUID())
  private val observer: Observer = Observer("Joe".refined)

  private val staticCfg: Igrins2StaticConfig =
    Igrins2StaticConfig(Igrins2SVCImages.DontSave, Enumerated[Igrins2SlitOffsetPreset].all.head)

  private val science: Atom[Igrins2DynamicConfig] =
    Atom(
      Atom.Id.fromUuid(UUID.randomUUID()),
      none,
      NonEmptyList.one(
        Step(
          stepId1,
          Igrins2DynamicConfig(TimeSpan.unsafeFromMicroseconds(30_000_000L)),
          StepConfig.Science,
          telescopeCfg1,
          StepEstimate.Zero,
          ObserveClass.Science,
          Breakpoint.Disabled
        )
      )
    )

  // One GDS request, or the observe command
  private case class Call(
    name:     String,
    label:    Option[String],
    fileName: Option[String],
    keywords: List[String]
  )

  private def recordingGds(calls: Ref[IO, Vector[Call]]): GdsClient[IO] =
    val app = HttpRoutes.of[IO]: req =>
      req
        .as[Json]
        .flatMap: body =>
          val c    = body.hcursor
          val keys = c
            .downField("keywords")
            .values
            .toList
            .flatten
            .flatMap(_.hcursor.get[String]("keyword").toOption)
          calls
            .update:
              _ :+ Call(
                req.uri.path.segments.last.encoded,
                c.get[String]("data_label").toOption,
                c.get[String]("file_name").toOption,
                keys
              )
            .as(Response[IO](Status.Ok).withEntity("Success"))
    GdsClient.json(Client.fromHttpApp(app.orNotFound), uri"http://localhost:8008/gds-seqexec")

  // The simulated controller, with the recording GDS and the observe command in the same log
  private def recordingController(
    sim:   Igrins2Controller[IO],
    calls: Ref[IO, Vector[Call]]
  ): Igrins2Controller[IO] =
    new Igrins2Controller[IO]:
      override val gdsClient: GdsClient[IO]                                         = recordingGds(calls)
      override def applyConfig(config: Igrins2Config): IO[Unit]                     = sim.applyConfig(config)
      override def observe(fileId: ImageFileId, expTime: TimeSpan): IO[ImageFileId] =
        calls.update(_ :+ Call("observe", fileId.value.some, none, Nil)) *>
          sim.observe(fileId, expTime)
      override def endObserve: IO[Unit]                                             = sim.endObserve
      override def exposureProgress: IO[Stream[IO, Int]]                            = sim.exposureProgress
      override def sequenceComplete: IO[Unit]                                       = sim.sequenceComplete
      override def requestedTime: IO[Option[BigDecimal]]                            = sim.requestedTime
      override def currentStatus: IO[Igrins2ControllerState]                        = sim.currentStatus
      override def dcIsPreparing: IO[Boolean]                                       = sim.dcIsPreparing
      override def dcIsAcquiring: IO[Boolean]                                       = sim.dcIsAcquiring
      override def dcIsReadingOut: IO[Boolean]                                      = sim.dcIsReadingOut
      override def dcIsWritingMEF: IO[Boolean]                                      = sim.dcIsWritingMEF
      override def abort: IO[Unit]                                                  = sim.abort

  private val run: IO[(Option[SequenceStatus], List[Call], List[TestOdbProxy.OdbEvent])] =
    TestControl.executeEmbed:
      for
        calls    <- Ref.of[IO, Vector[Call]](Vector.empty)
        odb      <- TestOdbProxy.build[IO](
                      Map(
                        Instrument.Igrins2 -> TestOdbProxy.InstrumentState(
                          seqObsId1,
                          staticCfg,
                          TestOdbProxy.SequenceState(none, List(science))
                        )
                      )
                    )
        sim      <- Igrins2ControllerSim[IO]
        services <- defaultServices.map:
                      _.copy(odb = odb, igrins2 = recordingController(sim, calls))
        oseq     <- odb.read(seqObsId1)
        s0        = ODBSequencesLoader
                      .loadSequenceMod[IO](
                        None,
                        oseq,
                        EngineState.instrumentLoaded(Instrument.Igrins2)
                      )
                      .apply(EngineState.default[IO])
        rc       <- Ref.of[IO, CurrentConditions](CurrentConditions.Default)
        tr       <-
          ObserveEngine.createTranslator(Site.GN, services, rc, ExecutionEnvironment.Development)
        eng      <- Engine.build[IO](ObserveEngine.onStepComplete[IO](services.odb, tr))
        oe        = new ObserveEngineImpl[IO](eng, services, defaultSettings, tr, rc)
        states   <- SignallingRef.of[IO, Option[EngineState[IO]]](none)
        _        <- oe
                      .eventResultStream(s0)
                      .evalTap(oe.notifyODB(_).void)
                      .evalMap((_, s) => states.set(s.some))
                      .compile
                      .drain
                      .background
                      .use: _ =>
                        oe.startSequence(seqObsId1, user, observer, clientId, RunOverride.Override) *>
                          states.discrete.unNone
                            .filter(_.sequences.get(seqObsId1).exists(s => isFinished(s.seq.status)))
                            .head
                            .compile
                            .drain
        last     <- states.get
        made     <- calls.get
        events   <- odb.outCapture
      yield (last.flatMap(_.sequences.get(seqObsId1)).map(_.seq.status), made.toList, events)

  test("a step sends keywords before and after the observe, then closes the label, with no open"):
    run.map: (status, calls, _) =>
      assertEquals(status, SequenceStatus.Completed.some)
      val names: List[String] =
        calls
          .map(_.name)
          .foldRight(List.empty[String])((n, acc) =>
            if acc.headOption.contains(n) then acc else n :: acc
          )
      assertEquals(
        names,
        List("keywords", "observe", "keywords", "close-observation")
      )

  test("every request names the same label and no file"):
    run.map: (_, calls, _) =>
      assertEquals(calls.map(_.label).distinct.length, 1)
      assert(calls.forall(_.label.exists(_.nonEmpty)))
      assertEquals(calls.flatMap(_.fileName), Nil)

  test("the end keywords are sent after the observe command"):
    run.map: (_, calls, _) =>
      val after: List[String]  =
        calls.dropWhile(_.name =!= "observe").flatMap(_.keywords)
      val before: List[String] =
        calls.takeWhile(_.name =!= "observe").flatMap(_.keywords)
      List("AIRMASS", "AMSTART", "AMEND", "PROP_MD", "RELEASE").foreach: k =>
        assert(after.contains(k), s"$k not sent after the observe: $after")
        assert(!before.contains(k), s"$k sent before the observe")
      assert(before.contains("DATALAB"), before)

  test("the ODB gets one dataset for the label, from start of exposure to end of write"):
    run.map: (_, calls, events) =>
      val label: ImageFileId = ImageFileId(calls.flatMap(_.label).head)
      val datasets           = events.collect:
        case e: TestOdbProxy.DatasetStartExposure => e
        case e: TestOdbProxy.DatasetEndWrite      => e
      assertEquals(
        datasets,
        List(
          TestOdbProxy.DatasetStartExposure(seqObsId1, label),
          TestOdbProxy.DatasetEndWrite(seqObsId1, label)
        )
      )
