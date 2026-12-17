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
import fs2.concurrent.SignallingRef
import giapi.client.ObsEvent
import io.circe.Json
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Dataset.Filename
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import munit.CatsEffectSuite
import observe.model.FileStage
import observe.model.ObserveStage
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
    collectWith(events, IO.pure(result), expected).map((r, s, c, f, _) => (r.toOption.get, s, c, f))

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
        files     <- SignallingRef[IO].of(ScorpioFiles.Empty)
        r         <- ScorpioInstrumentActions
                       .collect[IO](
                         Resource.pure(Stream.emits(events).metered(100.millis) ++ Stream.never[IO]),
                         label,
                         expected,
                         files,
                         Stream.empty,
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
        st        <- files.get
      yield (r, s.toList, c.toList, f.toList, st)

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
      .map: (r, sent, calls, forgotten, _) =>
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
      .map: (r, _, _, forgotten, _) =>
        assert(r.isLeft)
        assertEquals(forgotten, List(f1))

  private def stages(files: ScorpioFiles): Map[String, FileStage] =
    files.files.map((n, f) => GdsClient.json.gdsFileName(n) -> f.stage)

  test("each file follows its stage from its events"):
    run(
      List(
        event(ObservationEvent.OBS_PREP, f1),
        event(ObservationEvent.OBS_PREP, f2),
        event(ObservationEvent.OBS_END_ACQ, f1),
        event(ObservationEvent.OBS_START_READOUT, f2),
        event(ObservationEvent.OBS_END_DSET_WRITE, f1)
      )
    ).map: (_, files, _) =>
      assertEquals(stages(files), Map(f1 -> FileStage.Done, f2 -> FileStage.ReadingOut))

  test("a file that was not written when the observe command ends is failed"):
    collectWith(twoFiles, IO.pure(ObserveCommandResult.Aborted), expected = 2)
      .map: (_, _, _, _, files) =>
        assertEquals(stages(files), Map(f1 -> FileStage.Failed))

  private def secs(n: Long): TimeSpan = TimeSpan.unsafeFromMicroseconds(n * 1_000_000L)

  test("the progress counts down the step, and each file with a channel"):
    val file  = Filename.parse(s"$f1.fits").get
    val other = Filename.parse(s"$f2.fits").get
    val st    = ScorpioFiles(
      Map(
        file  -> ScorpioFile(2.seconds, FileStage.Exposure),
        other -> ScorpioFile(1.second, FileStage.Writing)
      ),
      Set.empty,
      Set.empty,
      channels = Map(file -> (ScorpioFilter.G, 1))
    )
    val p     = ScorpioInstrumentActions.progress(
      st,
      now = 7.seconds,
      start = 0.seconds.some,
      total = secs(30),
      expected = 4,
      planned = c => Option.when(c === ScorpioFilter.G)(secs(20))
    )
    assertEquals(p.remaining.value, secs(23))
    assertEquals(p.stage, ObserveStage.Exposure)
    assertEquals(p.expected, 4)
    assertEquals(p.files.map(_.file.value), List(f1, f2))
    assertEquals(p.files.map(_.remaining), List(secs(15).some, none))
    assertEquals(p.files.map(_.overdue), List(false, false))

  test("a file is overdue past its planned time by the larger of 10 seconds and 20 percent"):
    assert(!ScorpioInstrumentActions.isOverdue(secs(20), secs(30)))
    assert(ScorpioInstrumentActions.isOverdue(secs(20), secs(31)))
    assert(!ScorpioInstrumentActions.isOverdue(secs(100), secs(120)))
    assert(ScorpioInstrumentActions.isOverdue(secs(100), secs(121)))

  private def fileName(c: ScorpioFilter, f: String): ChannelStatus = ChannelStatus.FileName(c, f)

  private def withEvents(st: ScorpioFiles, files: String*): ScorpioFiles =
    st.copy(files =
      st.files ++ files.map(f =>
        Filename.parse(s"$f.fits").get -> ScorpioFile(0.seconds, FileStage.Exposure)
      )
    )

  private def channelsOf(st: ScorpioFiles): List[(String, Option[ScorpioFilter], Option[Int])] =
    ScorpioInstrumentActions
      .progress(st, 1.second, 0.seconds.some, secs(10), 3, _ => secs(10).some)
      .files
      .map(f => (f.file.value, f.channel, f.exposure))

  test(
    "a file gets its channel and exposure number whether its name comes before or after its event"
  ):
    val before = withEvents(
      ScorpioFiles.Empty.withStatus(label, fileName(ScorpioFilter.G, f1)),
      f1
    )
    val after  = withEvents(ScorpioFiles.Empty, f1, f2)
      .withStatus(label, fileName(ScorpioFilter.G, f1))
      .withStatus(label, fileName(ScorpioFilter.Z, f2))
    assertEquals(channelsOf(before), List((f1, ScorpioFilter.G.some, 1.some)))
    assertEquals(
      channelsOf(after),
      List((f1, ScorpioFilter.G.some, 1.some), (f2, ScorpioFilter.Z.some, 1.some))
    )

  test("a file with no name has no channel, and a repeated or earlier name is not an exposure"):
    val st = withEvents(ScorpioFiles.Empty, f1, f2)
      .withStatus(label, fileName(ScorpioFilter.G, "S20261213S0009_004"))
      .withStatus(label, fileName(ScorpioFilter.G, f1))
      .withStatus(label, fileName(ScorpioFilter.G, f1))
    assertEquals(
      channelsOf(st),
      List((f1, ScorpioFilter.G.some, 1.some), (f2, none, none))
    )

  test("a file shows the measured time left of its channel, and not that of the file before"):
    val st = withEvents(ScorpioFiles.Empty, f1, f2)
      .withStatus(label, fileName(ScorpioFilter.G, f1))
      .withStatus(label, ChannelStatus.TimeRemaining(ScorpioFilter.G, secs(1)))
      .withStatus(label, ChannelStatus.TimeRemaining(ScorpioFilter.G, secs(0)))
      .withStatus(label, fileName(ScorpioFilter.G, f2))
      .withStatus(label, ChannelStatus.TimeRemaining(ScorpioFilter.G, secs(0)))
    val p  =
      ScorpioInstrumentActions.progress(st,
                                        3.seconds,
                                        0.seconds.some,
                                        secs(10),
                                        2,
                                        _ => secs(10).some
      )
    assertEquals(p.files.map(_.remaining), List(secs(0).some, secs(7).some))
    val q  = ScorpioInstrumentActions.progress(
      st.withStatus(label, ChannelStatus.TimeRemaining(ScorpioFilter.G, secs(9))),
      3.seconds,
      0.seconds.some,
      secs(10),
      2,
      _ => secs(10).some
    )
    assertEquals(q.files.map(_.remaining), List(secs(0).some, secs(9).some))
    assertEquals(q.files.map(_.exposure), List(1.some, 2.some))

  test("the step is preparing, with all its time left, until the observe command is sent"):
    val p =
      ScorpioInstrumentActions.progress(ScorpioFiles.Empty, 5.seconds, none, secs(10), 2, _ => none)
    assertEquals(p.remaining.value, secs(10))
    assertEquals(p.stage, ObserveStage.Preparing)
