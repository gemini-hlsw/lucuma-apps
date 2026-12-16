// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.Monad
import cats.effect.MonadCancelThrow
import cats.effect.Ref
import cats.effect.Resource
import cats.effect.Temporal
import cats.effect.syntax.all.*
import cats.syntax.all.*
import edu.gemini.aspen.giapi.data.ObservationEvent
import fs2.Stream
import fs2.concurrent.SignallingRef
import giapi.client.ObsEvent
import lucuma.core.model.sequence.Dataset.Filename
import lucuma.core.model.sequence.Step
import observe.common.EventsGQL.RecordDatasetMutation.Data.RecordDataset.Dataset
import observe.model.Observation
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

/**
 * The files of one dataset label: those that reported an event, those closed in GDS and those the
 * instrument finished writing.
 */
final case class ScorpioFiles(
  seen:    Set[Filename],
  ended:   Set[Filename],
  written: Set[Filename]
):
  def pending: Set[Filename] = seen -- written

object ScorpioFiles:
  val Empty: ScorpioFiles = ScorpioFiles(Set.empty, Set.empty, Set.empty)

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
  def fileOf(e: ObsEvent): Option[Filename] =
    Filename.parse(s"${e.fileName}.fits").filter(GdsClient.json.gdsFileName(_) === e.fileName)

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
  def onEvent[F[_]: {MonadCancelThrow as F, Logger as L}](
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
        files.update(f => f.copy(seen = f.seen + file)) *>
          odb
            .datasetStartExposure(obsId, stepId, fileId)
            .flatMap: d =>
              logged(client.setKeywords(label, fileKeywords(file, d.reference), finalFlag = false))

      val after: F[Unit] =
        logged(sendAfter(client) *> client.closeImage(label))
          .guarantee(files.update(f => f.copy(ended = f.ended + file)))

      val stage: F[Unit] = e.event match
        case ObservationEvent.OBS_END_ACQ          => odb.datasetEndExposure(obsId, fileId).void
        case ObservationEvent.OBS_START_READOUT    => odb.datasetStartReadout(obsId, fileId).void
        case ObservationEvent.OBS_END_READOUT      => odb.datasetEndReadout(obsId, fileId).void
        case ObservationEvent.OBS_START_DSET_WRITE => odb.datasetStartWrite(obsId, fileId).void
        case ObservationEvent.OBS_END_DSET_WRITE   =>
          odb
            .datasetEndWrite(obsId, fileId)
            .void
            .guarantee(files.update(f => f.copy(written = f.written + file)))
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
    handle:   Ref[F, ScorpioFiles] => ObsEvent => F[Unit],
    forget:   Filename => F[Unit]
  )(observe: F[ObserveCommandResult]): Stream[F, ObserveCommandResult] =
    for
      es     <- Stream.resource(events)
      files  <- Stream.eval(SignallingRef[F].of(ScorpioFiles.Empty))
      result <- Stream
                  .eval:
                    observe
                      .flatTap: r =>
                        drain(files, expected, r === ObserveCommandResult.Stopped)
                          .whenA(r =!= ObserveCommandResult.Aborted)
                      .guarantee:
                        // Marked as written so that the handler skips their late events
                        files
                          .modify(f => (f.copy(written = f.seen), f.pending.toList))
                          .flatMap(_.traverse_(forget))
                  .concurrently(es.filter(_.dataLabel === label.value).evalMap(handle(files)))
    yield result

  def apply[F[_]: {Temporal, Logger}](
    controller: ScorpioController[F],
    fileCount:  Int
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
        fileId: ImageFileId,
        env:    ObserveEnvironment[F]
      ): F[ObserveCommandResult] =
        (ObserveActions.notifyObserveStart(env) *>
          env.inst.keywordsClient.openImage(env.obsId, fileId) *>
          env.headers(env.ctx).traverse_(_.sendBefore(env.obsId, fileId, none, env.environment)) *>
          info"Start Scorpio observation ${env.obsId} with label $fileId" *>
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

      // Datasets of files that were not written are forgotten, as for an aborted exposure
      private def observe(
        fileId: ImageFileId,
        stepId: Step.Id,
        env:    ObserveEnvironment[F]
      ): Stream[F, Result] =
        collect(
          controller.obsEvents,
          fileId,
          fileCount,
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
        )(preamble(fileId, env)).evalMap(tail(fileId, stepId, env))

      override def observeActions(
        stepId: Step.Id,
        env:    ObserveEnvironment[F]
      ): List[ParallelActions[F]] =
        InstrumentActions.defaultObserveActions(
          observationProgressStream(env)
            .mergeHaltR(InstrumentActions.launchObserve(stepId, env, observe))
            .handleErrorWith(catchObsErrors[F])
        )

      override def runInitialAction(stepType: StepKind): Boolean = true
