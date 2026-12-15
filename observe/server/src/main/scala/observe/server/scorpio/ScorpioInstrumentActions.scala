// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import cats.Monad
import cats.effect.MonadCancelThrow
import cats.effect.Ref
import cats.effect.Temporal
import cats.effect.syntax.all.*
import cats.syntax.all.*
import edu.gemini.aspen.giapi.data.ObservationEvent
import fs2.Stream
import fs2.concurrent.SignallingRef
import giapi.client.ObsEvent
import lucuma.core.model.sequence.Step
import observe.model.Observation
import observe.model.dhs.ImageFileId
import observe.model.enums.KeywordName
import observe.server.*
import observe.server.engine.ParallelActions
import observe.server.engine.Result
import observe.server.keywords.GdsClient
import observe.server.keywords.GdsInstrument
import observe.server.keywords.KeywordBag
import observe.server.keywords.KeywordsBundler
import observe.server.keywords.KeywordsClient
import observe.server.keywords.StringKeyword
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

/** The files of one dataset label: those that reported an event and those already closed. */
final case class ScorpioFiles(seen: Set[String], ended: Set[String]):
  def pending: Set[String] = seen -- ended

object ScorpioFiles:
  val Empty: ScorpioFiles = ScorpioFiles(Set.empty, Set.empty)

/**
 * Scorpio writes several files for one observe command and reports each one with observation
 * events. The keywords of the dataset label go out as for any instrument. On top of that each file
 * gets its own keywords and its own close while the observe command runs.
 */
object ScorpioInstrumentActions:
  // Time allowed after the observe command for the last files to report the end of their exposure
  val DrainTimeout: FiniteDuration = 10.seconds

  private def fileClient[F[_]: Monad as F](gds: GdsClient[F], file: String): KeywordsClient[F] =
    new KeywordsClient[F]:
      def setKeywords(id: ImageFileId, keywords: KeywordBag, finalFlag: Boolean): F[Unit] =
        gds.setKeywords(id, keywords, file.some)

      def openImage(obsId: Observation.Id, id: ImageFileId): F[Unit] = F.unit

      def closeImage(id: ImageFileId): F[Unit] = gds.closeImage(id, file.some)

      def keywordsBundler: KeywordsBundler[F] = GdsInstrument.kb[F]

  /**
   * Handles one observation event of the label. The first event of a file sends its name. The end
   * of its exposure sends the end keywords and closes the file. A failure is logged and does not
   * stop the observation: GDS then writes the file with the keywords of the label.
   */
  def onEvent[F[_]: {MonadCancelThrow, Logger}](
    label:     ImageFileId,
    gds:       GdsClient[F],
    files:     Ref[F, ScorpioFiles],
    sendAfter: KeywordsClient[F] => F[Unit]
  )(e: ObsEvent): F[Unit] =
    val file: String               = e.fileName
    val client: KeywordsClient[F]  = fileClient(gds, file)
    def logged(fa: F[Unit]): F[Unit] =
      fa.handleErrorWith(t => Logger[F].error(t)(s"Could not send the keywords of file $file"))

    val before: F[Unit] =
      files.update(f => f.copy(seen = f.seen + file)) *>
        logged:
          client.setKeywords(
            label,
            KeywordBag(StringKeyword(KeywordName.ORIGNAME, s"$file.fits")),
            finalFlag = false
          )

    val after: F[Unit] =
      logged(sendAfter(client) *> client.closeImage(label))
        .guarantee(files.update(f => f.copy(ended = f.ended + file)))

    files.get.flatMap: st =>
      before.unlessA(st.seen(file)) *>
        after.whenA(e.event == ObservationEvent.OBS_END_ACQ && !st.ended(file))

  def apply[F[_]: {Temporal, Logger}](controller: ScorpioController[F]): InstrumentActions[F] =
    new InstrumentActions[F]:
      override def observationProgressStream(env: ObserveEnvironment[F]): Stream[F, Result] =
        ObserveActions.observationProgressStream(env)

      private def drain(files: SignallingRef[F, ScorpioFiles]): F[Unit] =
        files.discrete
          .dropWhile(_.pending.nonEmpty)
          .head
          .compile
          .drain
          .timeoutTo(
            DrainTimeout,
            files.get.flatMap: f =>
              Logger[F].warn(
                s"Scorpio files not closed one by one: ${f.pending.toList.sorted.mkString(", ")}"
              )
          )

      // The subscription is live before the observe command is sent, no event of a file is lost
      private def observe(
        fileId: ImageFileId,
        stepId: Step.Id,
        env:    ObserveEnvironment[F]
      ): Stream[F, Result] =
        for
          events <- Stream.resource(controller.obsEvents)
          files  <- Stream.eval(SignallingRef[F].of(ScorpioFiles.Empty))
          perFile = events
                      .filter(_.dataLabel === fileId.value)
                      .evalMap(
                        onEvent(
                          fileId,
                          controller.gdsClient,
                          files,
                          client =>
                            env
                              .headersFor(client)(env.ctx)
                              .reverseIterator
                              .toList
                              .traverse_(_.sendAfter(fileId))
                        )
                      )
          result <- Stream
                      .eval(ObserveActions.observePreamble(fileId, stepId, env) <* drain(files))
                      .concurrently(perFile)
          ret    <- ObserveActions.observeTail(fileId, stepId, env)(result)
        yield ret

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
