// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.effect.IO
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import edu.gemini.aspen.giapi.data.ObservationEvent
import fs2.Stream
import giapi.client.ObsEvent
import io.circe.Json
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Dataset.Filename
import lucuma.core.model.sequence.Step
import munit.CatsEffectSuite
import observe.model.dhs.ImageFileId
import observe.model.enums.KeywordName
import observe.model.enums.ObserveCommandResult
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
import scala.concurrent.duration.*

class ScorpioInstrumentActionsSuite extends CatsEffectSuite:
  given Logger[IO] = NoOpLogger.impl[IO]

  private val label = ImageFileId("S20261214S0001")
  private val f1    = "S20261214S0001_001"
  private val f2    = "S20261214S0001_002"

  private def names(files: Set[Filename]): Set[String] = files.map(GdsClient.json.gdsFileName)
  private val obsId                                    = Observation.Id.fromLong(1L).get
  private val stepId                                   = Step.Id.fromUuid(UUID.fromString("00000000-0000-0000-0000-000000000001"))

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
        event(ObservationEvent.OBS_PREP, f1),
        event(ObservationEvent.OBS_START_ACQ, f1),
        event(ObservationEvent.OBS_PREP, f2),
        event(ObservationEvent.OBS_END_ACQ, f1),
        event(ObservationEvent.OBS_END_DSET_WRITE, f1),
        event(ObservationEvent.OBS_END_ACQ, f2)
      )
    ).map: (sent, files, _) =>
      assertEquals(
        sent,
        List(
          ("keywords", f1.some, List("ORIGNAME")),
          ("keywords", f2.some, List("ORIGNAME")),
          ("keywords", f1.some, List("AMEND")),
          ("close-observation", f1.some, Nil),
          ("keywords", f2.some, List("AMEND")),
          ("close-observation", f2.some, Nil)
        )
      )
      assertEquals(names(files.ended), Set(f1, f2))
      assertEquals(names(files.pending), Set(f2))

  test("each file is one dataset in the ODB, with the stages its events report"):
    run(
      List(
        event(ObservationEvent.OBS_PREP, f1),
        event(ObservationEvent.OBS_PREP, f2),
        event(ObservationEvent.OBS_END_ACQ, f1),
        event(ObservationEvent.OBS_START_DSET_WRITE, f1),
        event(ObservationEvent.OBS_END_DSET_WRITE, f1),
        event(ObservationEvent.OBS_END_DSET_WRITE, f1)
      )
    ).map: (_, files, calls) =>
      assertEquals(
        calls,
        List(s"record $f1.fits",
             s"record $f2.fits",
             s"endExposure $f1.fits",
             s"startWrite $f1.fits",
             s"endWrite $f1.fits"
        )
      )
      assertEquals(names(files.pending), Set(f2))

  test("an event with a name that is not a dataset file name is ignored"):
    run(
      List("f1", "S20261214S0001_1", s"$f1.fits", "S20261214S1_001")
        .map(event(ObservationEvent.OBS_PREP, _))
    ).map: (sent, files, calls) =>
      assertEquals(sent, Nil)
      assertEquals(calls, Nil)
      assertEquals(files, ScorpioFiles.Empty)

  test("a file that reports the end of its write with no end of exposure is still closed"):
    run(
      List(event(ObservationEvent.OBS_PREP, f1), event(ObservationEvent.OBS_END_DSET_WRITE, f1))
    ).map: (sent, files, _) =>
      assert(sent.contains(("close-observation", f1.some, Nil)))
      assertEquals(names(files.ended), Set(f1))

  test("a GDS failure for one file is not raised and the file still ends"):
    run(
      List(event(ObservationEvent.OBS_END_ACQ, f1), event(ObservationEvent.OBS_END_ACQ, f2)),
      failOn = Set(f1)
    ).map: (sent, files, _) =>
      assertEquals(names(files.ended), Set(f1, f2))
      assert(sent.contains(("close-observation", f2.some, Nil)))

  // Runs the whole flow: the events arrive every 100 ms and the observe command ends at 150 ms
  private def collect(
    events:   List[ObsEvent],
    result:   ObserveCommandResult,
    expected: Int
  ): IO[(ObserveCommandResult, List[Sent], List[String], List[String])] =
    collectWith(events, IO.pure(result), expected).map((r, s, c, f) => (r.toOption.get, s, c, f))

  private def collectWith(
    events:   List[ObsEvent],
    result:   IO[ObserveCommandResult],
    expected: Int,
    tailTime: FiniteDuration = Duration.Zero
  ) =
    // Simulated time, the order of the events and the command must not depend on the machine
    TestControl.executeEmbed:
      for
        sent      <- Ref.of[IO, Vector[Sent]](Vector.empty)
        calls     <- Ref.of[IO, Vector[String]](Vector.empty)
        forgotten <- Ref.of[IO, Vector[String]](Vector.empty)
        odb        = recordingOdb(calls)
        gds        = recordingGds(sent, Set.empty)
        r         <- ScorpioInstrumentActions
                       .collect[IO](
                         Resource.pure(Stream.emits(events).metered(100.millis) ++ Stream.never[IO]),
                         label,
                         expected,
                         files =>
                           ScorpioInstrumentActions
                             .onEvent[IO](obsId, stepId, label, odb, gds, files, _ => IO.unit),
                         f => forgotten.update(_ :+ GdsClient.json.gdsFileName(f))
                       )(IO.sleep(150.millis) *> result)
                       .evalTap(_ => IO.sleep(tailTime))
                       .compile
                       .lastOrError
                       .timeout(5.seconds)
                       .attempt
        s         <- sent.get
        c         <- calls.get
        f         <- forgotten.get
      yield (r, s.toList, c.toList, f.toList)

  private val twoFiles: List[ObsEvent] =
    List(
      event(ObservationEvent.OBS_PREP, f1),
      event(ObservationEvent.OBS_END_ACQ, f1),
      event(ObservationEvent.OBS_END_DSET_WRITE, f1),
      event(ObservationEvent.OBS_END_ACQ, f2),
      event(ObservationEvent.OBS_END_DSET_WRITE, f2)
    )

  // A stopped observe command writes fewer files than planned, and waits only for those seen
  List(
    (ObserveCommandResult.Success, twoFiles, 2),
    (ObserveCommandResult.Stopped, event(ObservationEvent.OBS_PREP, f2) :: twoFiles, 5)
  ).foreach: (result, events, expected) =>
    test(s"files that end after a $result observe command still get their close and end of write"):
      collect(events, result, expected).map: (r, sent, calls, forgotten) =>
        assertEquals(r, result)
        assert(sent.contains(("close-observation", f1.some, Nil)))
        assert(sent.contains(("close-observation", f2.some, Nil)))
        assert(calls.contains(s"endWrite $f1.fits"))
        assert(calls.contains(s"endWrite $f2.fits"))
        assertEquals(forgotten, Nil)

  test("a late event of a forgotten file is skipped"):
    collectWith(twoFiles, IO.pure(ObserveCommandResult.Aborted), 2, tailTime = 300.millis)
      .map: (r, sent, calls, forgotten) =>
        assert(r.isRight)
        assertEquals(forgotten, List(f1))
        assert(!calls.contains(s"endExposure $f1.fits"))
        assert(!sent.contains(("close-observation", f1.some, Nil)))

  test("an aborted observe command does not wait, and forgets the files that were not written"):
    collect(twoFiles, ObserveCommandResult.Aborted, expected = 2).map: (_, _, calls, forgotten) =>
      assert(!calls.contains(s"endWrite $f1.fits"))
      assertEquals(forgotten, List(f1))

  test("an event of another label is ignored, and no file seen does not wait"):
    collect(List(ObsEvent(ObservationEvent.OBS_PREP, "x1", "other")),
            ObserveCommandResult.Success,
            2
    )
      .map: (r, _, calls, _) =>
        assertEquals(r, ObserveCommandResult.Success)
        assertEquals(calls, Nil)

  test("a failed observe command forgets the files that were not written"):
    collectWith(twoFiles, IO.raiseError(new RuntimeException("observe failed")), expected = 2)
      .map: (r, _, _, forgotten) =>
        assert(r.isLeft)
        assertEquals(forgotten, List(f1))
