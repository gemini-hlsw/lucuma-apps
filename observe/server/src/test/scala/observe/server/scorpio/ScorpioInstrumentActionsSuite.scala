// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all.*
import edu.gemini.aspen.giapi.data.ObservationEvent
import giapi.client.ObsEvent
import io.circe.Json
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Step
import munit.CatsEffectSuite
import observe.model.dhs.ImageFileId
import observe.model.enums.KeywordName
import observe.server.keywords.DoubleKeyword
import observe.server.keywords.GdsClient
import observe.server.keywords.KeywordBag
import observe.server.odb.DummyOdbCommands
import observe.server.odb.OdbCommands
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.syntax.all.*
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

import java.util.UUID

class ScorpioInstrumentActionsSuite extends CatsEffectSuite:
  given Logger[IO] = NoOpLogger.impl[IO]

  private val label  = ImageFileId("S20261214S0001")
  private val obsId  = Observation.Id.fromLong(1L).get
  private val stepId = Step.Id.fromUuid(UUID.fromString("00000000-0000-0000-0000-000000000001"))

  private def event(e: ObservationEvent, file: String): ObsEvent = ObsEvent(e, file, label.value)

  // Each request as: path, file_name, keyword names
  private type Sent = (String, Option[String], List[String])

  private def recordingGds(sent: Ref[IO, Vector[Sent]], failOn: Set[String]): GdsClient[IO] =
    val app = HttpRoutes.of[IO]: req =>
      req
        .as[Json]
        .flatMap: body =>
          val c    = body.hcursor
          val file = c.get[String]("file_name").toOption
          val keys = c
            .downField("keywords")
            .values
            .toList
            .flatten
            .flatMap(_.hcursor.get[String]("keyword").toOption)
          sent.update(_ :+ ((req.uri.path.segments.last.encoded, file, keys))) *>
            (if file.exists(failOn) then Response[IO](Status.InternalServerError)
             else Response[IO](Status.Ok).withEntity("Success")).pure[IO]
    GdsClient.json(Client.fromHttpApp(app.orNotFound), uri"http://localhost:8088/gds-seqexec")

  private def recordingOdb(calls: Ref[IO, Vector[String]]): OdbCommands[IO] =
    new DummyOdbCommands[IO]:
      private def log(stage: String, id: ImageFileId): IO[Boolean] =
        calls.update(_ :+ s"$stage ${id.value}").as(true)

      override def datasetStartExposure(obsId: Observation.Id, stepId: Step.Id, id: ImageFileId) =
        log("record", id) *> super.datasetStartExposure(obsId, stepId, id)
      override def datasetEndExposure(obsId: Observation.Id, id: ImageFileId)                    =
        log("endExposure", id)
      override def datasetStartWrite(obsId: Observation.Id, id: ImageFileId)                     =
        log("startWrite", id)
      override def datasetEndWrite(obsId: Observation.Id, id: ImageFileId)                       =
        log("endWrite", id)

  private def run(events: List[ObsEvent], failOn: Set[String] = Set.empty) =
    for
      sent  <- Ref.of[IO, Vector[Sent]](Vector.empty)
      calls <- Ref.of[IO, Vector[String]](Vector.empty)
      files <- Ref.of[IO, ScorpioFiles](ScorpioFiles.Empty)
      gds    = recordingGds(sent, failOn)
      _     <- events.traverse_(
                 ScorpioInstrumentActions.onEvent[IO](
                   obsId,
                   stepId,
                   label,
                   recordingOdb(calls),
                   gds,
                   files,
                   _.setKeywords(label, KeywordBag(DoubleKeyword(KeywordName.AMEND, 1.2)), false)
                 )
               )
      s     <- sent.get
      f     <- files.get
      c     <- calls.get
    yield (s.toList, f, c.toList)

  test("each file gets its name on its first event, and its end keywords and close at OBS_END_ACQ"):
    run(
      List(
        event(ObservationEvent.OBS_PREP, "f1"),
        event(ObservationEvent.OBS_START_ACQ, "f1"),
        event(ObservationEvent.OBS_PREP, "f2"),
        event(ObservationEvent.OBS_END_ACQ, "f1"),
        event(ObservationEvent.OBS_END_DSET_WRITE, "f1"),
        event(ObservationEvent.OBS_END_ACQ, "f2")
      )
    ).map: (sent, files, _) =>
      assertEquals(
        sent,
        List(
          ("keywords", "f1".some, List("ORIGNAME")),
          ("keywords", "f2".some, List("ORIGNAME")),
          ("keywords", "f1".some, List("AMEND")),
          ("close-observation", "f1".some, Nil),
          ("keywords", "f2".some, List("AMEND")),
          ("close-observation", "f2".some, Nil)
        )
      )
      assertEquals(files.ended, Set("f1", "f2"))
      assertEquals(files.pending, Set("f2"))

  test("each file is one dataset in the ODB, with the stages its events report"):
    run(
      List(
        event(ObservationEvent.OBS_PREP, "f1"),
        event(ObservationEvent.OBS_PREP, "f2"),
        event(ObservationEvent.OBS_END_ACQ, "f1"),
        event(ObservationEvent.OBS_START_DSET_WRITE, "f1"),
        event(ObservationEvent.OBS_END_DSET_WRITE, "f1"),
        event(ObservationEvent.OBS_END_DSET_WRITE, "f1")
      )
    ).map: (_, files, calls) =>
      assertEquals(
        calls,
        List("record f1", "record f2", "endExposure f1", "startWrite f1", "endWrite f1")
      )
      assertEquals(files.pending, Set("f2"))

  test("a GDS failure for one file is not raised and the file still ends"):
    run(
      List(event(ObservationEvent.OBS_END_ACQ, "f1"), event(ObservationEvent.OBS_END_ACQ, "f2")),
      failOn = Set("f1")
    ).map: (sent, files, _) =>
      assertEquals(files.ended, Set("f1", "f2"))
      assert(sent.contains(("close-observation", "f2".some, Nil)))
