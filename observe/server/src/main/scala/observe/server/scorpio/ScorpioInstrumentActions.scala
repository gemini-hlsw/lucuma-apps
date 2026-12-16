// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.Monad
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.Temporal
import cats.effect.syntax.all.*
import cats.syntax.all.*
import edu.gemini.aspen.giapi.data.ObservationEvent
import fs2.Stream
import fs2.concurrent.SignallingRef
import giapi.client.ObsEvent
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.sequence.Dataset.Filename
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import observe.common.EventsGQL.RecordDatasetMutation.Data.RecordDataset.Dataset
import observe.model.FileProgress
import observe.model.FileStage
import observe.model.Observation
import observe.model.ObserveStage
import observe.model.dhs.ImageFileId
import observe.model.enums.KeywordName
import observe.model.enums.ObserveCommandResult
import observe.server.*
import observe.server.engine.ParallelActions
import observe.server.engine.Response
import observe.server.engine.Result
import observe.server.keywords.GdsClient
import observe.server.keywords.GdsInstrument
import observe.server.keywords.KeywordBag
import observe.server.keywords.KeywordsBundler
import observe.server.keywords.KeywordsClient
import observe.server.keywords.StringKeyword
import observe.server.odb.OdbCommands
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.syntax.*

import scala.concurrent.duration.*

/** A file that reported an event. */
final case class ScorpioFile(started: FiniteDuration, stage: FileStage)

/**
 * The files of one dataset label: those that reported an event, those closed in GDS and those the
 * instrument finished writing.
 *
 * The status items of the channels give the channel of a file and its exposure number within the
 * channel, and the measured time left in the exposure. The name of a file and its events may arrive
 * in any order: both are kept by file name.
 */
final case class ScorpioFiles(
  files:    Map[Filename, ScorpioFile],
  ended:    Set[Filename],
  written:  Set[Filename],
  channels: Map[Filename, (ScorpioFilter, Int)] = Map.empty,
  current:  Map[ScorpioFilter, Filename] = Map.empty,
  measured: Map[Filename, TimeSpan] = Map.empty
):
  def seen: Set[Filename] = files.keySet

  def pending: Set[Filename] = seen -- written

  def withStage(file: Filename, stage: FileStage): ScorpioFiles =
    copy(files = files.updatedWith(file)(_.map(_.copy(stage = stage))))

  // The file name item keeps the last file, which may belong to an earlier label
  def withStatus(label: ImageFileId, s: ChannelStatus): ScorpioFiles =
    s match
      case ChannelStatus.FileName(c, name)      =>
        ScorpioInstrumentActions
          .parseFile(name)
          .filter(_ => name.startsWith(s"${label.value}_"))
          .filterNot(channels.contains)
          .fold(this): f =>
            val n = channels.values.count(_._1 === c) + 1
            copy(channels = channels + (f -> (c, n)), current = current + (c -> f))
      // A 0 before any other value is the end of the file before, arriving after the new name
      case ChannelStatus.TimeRemaining(c, left) =>
        current
          .get(c)
          .filterNot(f => left === TimeSpan.Zero && !measured.contains(f))
          .fold(this)(f => copy(measured = measured + (f -> left)))

object ScorpioFiles:
  val Empty: ScorpioFiles = ScorpioFiles(Map.empty, Set.empty, Set.empty)

/**
 * Scorpio writes several files for one observe command and reports each one with observation
 * events. Each file is a dataset in the ODB, with its own keywords and its own close in GDS. The
 * dataset label only groups the files: it gets the keywords they share and no dataset.
 */
object ScorpioInstrumentActions:
  // Time allowed after the observe command for the last files to report the end of their exposure
  val DrainTimeout: FiniteDuration = 10.seconds

  // The ODB commands know the dataset of a file by this id
  def datasetKey(file: Filename): ImageFileId = ImageFileId(file.format)

  private def fileClient[F[_]: Monad as F](gds: GdsClient[F], file: Filename): KeywordsClient[F] =
    new KeywordsClient[F]:
      def setKeywords(id: ImageFileId, keywords: KeywordBag, finalFlag: Boolean): F[Unit] =
        gds.setKeywords(id, keywords, file.some)

      def openImage(obsId: Observation.Id, id: ImageFileId): F[Unit] = F.unit

      def closeImage(id: ImageFileId): F[Unit] = gds.closeImage(id, file.some)

      def keywordsBundler: KeywordsBundler[F] = GdsInstrument.kb[F]

  private def fileKeywords(file: Filename, dataset: Option[Dataset.Reference]): KeywordBag =
    KeywordBag(StringKeyword(KeywordName.ORIGNAME, file.format)) |+|
      dataset.foldMap: d =>
        KeywordBag(
          StringKeyword(KeywordName.GEMPRGID, d.observation.label.programReference.label),
          StringKeyword(KeywordName.OBSID, d.observation.label.label),
          StringKeyword(KeywordName.DATALAB, d.label.label)
        )

  /**
   * The file an event names. The name must be a dataset file name written exactly as the ODB
   * formats it, because GDS knows the file by the text of the event.
   */
  def fileOf(e: ObsEvent): Option[Filename] = parseFile(e.fileName)

  def parseFile(name: String): Option[Filename] =
    Filename.parse(s"$name.fits").filter(GdsClient.json.gdsFileName(_) === name)

  private val closes: Set[ObservationEvent] =
    Set(ObservationEvent.OBS_END_ACQ, ObservationEvent.OBS_END_DSET_WRITE)

  /**
   * Handles one observation event of the label. The instrument sends these events through GMP.
   *
   * The first event of a file records its dataset and sends its name and reference.
   *
   * Later events record the stages of the dataset. The end of the exposure also sends the end
   * keywords and closes the file in GDS. So does the end of the write, if the file is still open.
   *
   * A GDS failure is logged and does not stop the observation: GDS then writes the file with the
   * keywords of the label. An ODB failure is raised. An event with a name that is not a dataset
   * file name is logged and ignored.
   */
  def onEvent[F[_]: {Temporal as F, Logger as L}](
    obsId:     Observation.Id,
    stepId:    Step.Id,
    label:     ImageFileId,
    odb:       OdbCommands[F],
    gds:       GdsClient[F],
    files:     Ref[F, ScorpioFiles],
    sendAfter: KeywordsClient[F] => F[Unit]
  )(e: ObsEvent): F[Unit] =
    fileOf(e).fold(
      warn"Ignoring ${e.event} of $label, not a dataset file name: ${e.fileName}"
    ): file =>
      val fileId: ImageFileId       = datasetKey(file)
      val client: KeywordsClient[F] = fileClient(gds, file)

      def logged(fa: F[Unit]): F[Unit] =
        fa.handleErrorWith: t =>
          L.error(t)(s"Could not send the keywords of file ${file.format}")

      // shortcut: the exposure start is the first event of the file, split it if OBS_PREP comes early
      val before: F[Unit] =
        F.monotonic.flatMap: now =>
          files.update: f =>
            f.copy(files = f.files + (file -> ScorpioFile(now, FileStage.Exposure)))
        *>
          odb
            .datasetStartExposure(obsId, stepId, fileId)
            .flatMap: d =>
              logged(client.setKeywords(label, fileKeywords(file, d.reference), finalFlag = false))

      val after: F[Unit] =
        logged(sendAfter(client) *> client.closeImage(label))
          .guarantee(files.update(f => f.copy(ended = f.ended + file)))

      def show(stage: FileStage): F[Unit] = files.update(_.withStage(file, stage))

      val stage: F[Unit] = e.event match
        case ObservationEvent.OBS_END_ACQ          =>
          show(FileStage.Writing) *> odb.datasetEndExposure(obsId, fileId).void
        case ObservationEvent.OBS_START_READOUT    =>
          show(FileStage.ReadingOut) *> odb.datasetStartReadout(obsId, fileId).void
        case ObservationEvent.OBS_END_READOUT      =>
          show(FileStage.Writing) *> odb.datasetEndReadout(obsId, fileId).void
        case ObservationEvent.OBS_START_DSET_WRITE => odb.datasetStartWrite(obsId, fileId).void
        case ObservationEvent.OBS_END_DSET_WRITE   =>
          odb
            .datasetEndWrite(obsId, fileId)
            .void
            .guarantee:
              files.update(f => f.withStage(file, FileStage.Done).copy(written = f.written + file))
        case _                                     => F.unit

      files.get.flatMap: st =>
        (before.unlessA(st.seen(file)) *>
          stage *>
          after.whenA(closes(e.event) && !st.ended(file)))
          .unlessA(st.written(file))

  // With no file seen the events are not arriving, and waiting does not help.
  // A stopped observation writes fewer files than planned, so it only waits for the files seen.
  private def drain[F[_]: {Temporal, Logger}](
    files:    SignallingRef[F, ScorpioFiles],
    expected: Int,
    stopped:  Boolean
  ): F[Unit] =
    def short(f: ScorpioFiles): Boolean =
      f.pending.nonEmpty || (!stopped && f.written.size < expected)

    files.discrete
      .dropWhile(f => f.seen.nonEmpty && short(f))
      .head
      .compile
      .drain
      .timeoutTo(DrainTimeout, ().pure[F]) *>
      files.get.flatMap: f =>
        warn"Scorpio reported ${f.written.size} of $expected files as written. Not written: ${f.pending.toList.map(_.format).sorted.mkString(", ")}"
          .whenA(short(f))

  /**
   * Runs the observe command while it handles the events of the label. The subscription is live
   * before the command is sent, so no event of a file is lost. After the command it waits for the
   * expected files to be written, unless the observation was aborted. The files that were not
   * written are passed to forget, and their later events are skipped.
   */
  def collect[F[_]: {Temporal, Logger}](
    events:   Resource[F, Stream[F, ObsEvent]],
    label:    ImageFileId,
    expected: Int,
    files:    SignallingRef[F, ScorpioFiles],
    status:   Stream[F, ChannelStatus],
    handle:   Ref[F, ScorpioFiles] => ObsEvent => F[Unit],
    forget:   Filename => F[Unit]
  )(observe: F[ObserveCommandResult]): Stream[F, ObserveCommandResult] =
    for
      es     <- Stream.resource(events)
      result <- Stream
                  .eval:
                    observe
                      .flatTap: r =>
                        drain(files, expected, r === ObserveCommandResult.Stopped)
                          .whenA(r =!= ObserveCommandResult.Aborted)
                      .guarantee:
                        // Marked as written so that the handler skips their late events
                        files
                          .modify: f =>
                            val failed = f.pending.foldLeft(f)(_.withStage(_, FileStage.Failed))
                            (failed.copy(written = f.seen), f.pending.toList)
                          .flatMap(_.traverse_(forget))
                  .concurrently:
                    es.filter(_.dataLabel === label.value)
                      .evalMap(handle(files))
                      // shortcut: the status items bind as the command starts, a name missed leaves its file with no channel; make channelStatus a Resource if that happens
                      .merge(
                        status
                          .evalMap(s => files.update(_.withStatus(label, s)))
                          .handleErrorWith(t =>
                            Stream.exec(Logger[F].warn(t)("Scorpio channel status stopped"))
                          )
                      )
    yield result

  private val OverdueMargin: TimeSpan = TimeSpan.unsafeFromMicroseconds(10_000_000L)

  // A file is late past its planned time by the larger of 10 seconds and 20 percent
  def isOverdue(planned: TimeSpan, elapsed: TimeSpan): Boolean =
    val margin = TimeSpan.unsafeFromMicroseconds(planned.toMicroseconds / 5)
    elapsed > planned +| (if margin > OverdueMargin then margin else OverdueMargin)

  private def span(d: FiniteDuration): TimeSpan =
    TimeSpan.unsafeFromMicroseconds(d.toMicros.max(0L))

  /**
   * The progress of a step at the monotonic time now. The step counts down the longest channel from
   * start. A file with a known channel shows the time left the instrument measured, or else counts
   * down the planned time of its channel.
   */
  def progress(
    st:       ScorpioFiles,
    now:      FiniteDuration,
    start:    Option[FiniteDuration],
    total:    TimeSpan,
    expected: Int,
    planned:  ScorpioFilter => Option[TimeSpan]
  ): FilesProgress =
    val remaining = start.fold(total)(s => total -| span(now - s))
    val files     = st.files.toList
      .sortBy(_._1.format)
      .map: (name, f) =>
        val channel  = st.channels.get(name)
        val plan     = channel.flatMap((c, _) => planned(c))
        val elapsed  = span(now - f.started)
        val exposing = f.stage === FileStage.Exposure
        FileProgress(
          ImageFileId(GdsClient.json.gdsFileName(name)),
          channel.map(_._1),
          channel.map(_._2),
          plan,
          plan.map: p =>
            if exposing then st.measured.get(name).getOrElse(p -| elapsed) else TimeSpan.Zero,
          f.stage,
          exposing && plan.exists(isOverdue(_, elapsed))
        )
    FilesProgress(
      total,
      RemainingTime(remaining),
      if start.isEmpty then ObserveStage.Preparing
      else if remaining > TimeSpan.Zero then ObserveStage.Exposure
      else ObserveStage.ReadingOut,
      expected,
      files
    )

  def apply[F[_]: {Temporal as F, Logger}](
    controller: ScorpioController[F],
    config:     ScorpioConfig
  ): InstrumentActions[F] =
    new InstrumentActions[F]:
      override def observationProgressStream(env: ObserveEnvironment[F]): Stream[F, Result] =
        ObserveActions.observationProgressStream(env)

      // GDS drops the label and its open files, the one open is then not left behind
      private def abortLabel(fileId: ImageFileId): F[Unit] =
        controller.gdsClient
          .abortImage(fileId)
          .handleErrorWith(t => Logger[F].error(t)(s"Could not abort label $fileId in GDS"))

      private def preamble(
        start:  Ref[F, Option[FiniteDuration]],
        fileId: ImageFileId,
        env:    ObserveEnvironment[F]
      ): F[ObserveCommandResult] =
        (ObserveActions.notifyObserveStart(env) *>
          env.inst.keywordsClient.openImage(env.obsId, fileId) *>
          env.headers(env.ctx).traverse_(_.sendBefore(env.obsId, fileId, none, env.environment)) *>
          info"Start Scorpio observation ${env.obsId} with label $fileId" *>
          F.monotonic.flatMap(t => start.set(t.some)) *>
          env.inst.observe(fileId) <*
          info"Completed Scorpio observation ${env.obsId} with label $fileId")
          .onError { case _ => abortLabel(fileId) }

      private def tail(
        fileId: ImageFileId,
        stepId: Step.Id,
        env:    ObserveEnvironment[F]
      ): ObserveCommandResult => F[Result] =
        case ObserveCommandResult.Aborted =>
          abortLabel(fileId) *> ObserveActions.abortTail(env.odb, env.obsId, stepId, fileId)
        case ObserveCommandResult.Paused  =>
          abortLabel(fileId) *>
            ObserveFailure.Unexpected("Scorpio cannot pause an observation").raiseError
        case r                            =>
          ObserveActions.notifyObserveEnd(env) *>
            env.headers(env.ctx).reverseIterator.toList.traverse_(_.sendAfter(fileId)) *>
            ObserveActions
              .closeImage(fileId, env)
              .as:
                if r === ObserveCommandResult.Stopped then
                  Result.OKStopped(Response.Observed(fileId))
                else Result.OK(Response.Observed(fileId))

      private def snapshot(
        files: Ref[F, ScorpioFiles],
        start: Ref[F, Option[FiniteDuration]]
      ): F[Result] =
        (files.get, start.get, F.monotonic).mapN: (st, start, now) =>
          Result.Partial(
            progress(st, now, start, config.exposureTime, config.fileCount, config.channelTime)
          )

      private def ticks(
        files: Ref[F, ScorpioFiles],
        start: Ref[F, Option[FiniteDuration]]
      ): Stream[F, Result] =
        Stream.fixedRateStartImmediately[F](1.second).evalMap(_ => snapshot(files, start))

      // The last progress, sent after the files not written are marked failed, stays on the step.
      // Datasets of files that were not written are forgotten, as for an aborted exposure.
      private def observe(
        files:  SignallingRef[F, ScorpioFiles],
        start:  Ref[F, Option[FiniteDuration]]
      )(
        fileId: ImageFileId,
        stepId: Step.Id,
        env:    ObserveEnvironment[F]
      ): Stream[F, Result] =
        collect(
          controller.obsEvents,
          fileId,
          config.fileCount,
          files,
          controller.channelStatus,
          files =>
            onEvent(
              env.obsId,
              stepId,
              fileId,
              env.odb,
              controller.gdsClient,
              files,
              client =>
                env
                  .headersFor(client)(env.ctx)
                  .reverseIterator
                  .toList
                  .traverse_(_.sendAfter(fileId))
            ),
          f => env.odb.datasetAbort(env.obsId, datasetKey(f))
        )(preamble(start, fileId, env))
          .flatMap: r =>
            Stream.eval(snapshot(files, start)) ++ Stream.eval(tail(fileId, stepId, env)(r))

      override def observeActions(
        stepId: Step.Id,
        env:    ObserveEnvironment[F]
      ): List[ParallelActions[F]] =
        InstrumentActions.defaultObserveActions(
          Stream
            .eval((SignallingRef[F].of(ScorpioFiles.Empty), F.ref(none[FiniteDuration])).tupled)
            .flatMap: (files, start) =>
              ticks(files, start)
                .mergeHaltR(InstrumentActions.launchObserve(stepId, env, observe(files, start)))
            .handleErrorWith(catchObsErrors[F])
        )

      override def runInitialAction(stepType: StepKind): Boolean = true
