// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.syntax.all.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.sequence.Step
import lucuma.react.common.*
import lucuma.ui.components.SegmentedProgressBar
import lucuma.ui.sequence.SequenceRow
import observe.model.FileProgress
import observe.model.FileStage
import observe.model.ScorpioChannel
import observe.model.StepProgress
import observe.ui.ObserveStyles

/**
 * The files of a step that writes several, with the done count, as "5 of 7 files". Failed files are
 * not done.
 */
def filesCount(progress: StepProgress.Files): String =
  s"${progress.files.count(_.stage === FileStage.Done)} of ${progress.expected} files"

/**
 * One bar for each planned channel, with a section for each of its exposures. Hidden while no file
 * has a channel.
 *
 * @param planned
 *   the exposure count of each planned channel
 */
case class ScorpioChannelBars(
  progress: StepProgress.Files,
  planned:  List[(ScorpioChannel, Int)]
) extends ReactFnProps(ScorpioChannelBars)

object ScorpioChannelBars
    extends ReactFnComponent[ScorpioChannelBars](props =>
      def label(f: FileProgress): String =
        f.stage match
          case FileStage.Exposure   => f.remaining.foldMap(r => s"${r.toMicroseconds / 1_000_000}s")
          case FileStage.ReadingOut => "reading out"
          case FileStage.Writing    => "writing"
          case FileStage.Done       => "done"
          case FileStage.Failed     => "failed"

      // Each channel writes its files one after the other
      def bar(channel: ScorpioChannel, count: Int): VdomNode =
        val files   = props.progress.files.filter(_.channel.contains_(channel))
        val byIndex = files.flatMap(f => f.exposure.map(_ -> f)).toMap
        val ended   = files.takeWhile(f => f.stage === FileStage.Done || f.stage === FileStage.Failed)
        val current = byIndex.get(ended.length + 1)
        val ongoing = current.foldMap: f =>
          (f.total, f.remaining)
            .mapN((t, r) => 1.0 - r.toMicroseconds.toDouble / t.toMicroseconds.max(1L).toDouble)
            .getOrElse(1.0)
        val state   =
          if files.exists(_.stage === FileStage.Failed) then ObserveStyles.ScorpioChannelFailed
          else if current.exists(_.overdue) then ObserveStyles.ScorpioChannelOverdue
          else Css.Empty

        <.div(ObserveStyles.ScorpioChannel |+| state, ^.key := channel.tag)(
          <.span(ObserveStyles.ScorpioChannelName)(channel.tag),
          SegmentedProgressBar(
            (1 to count.max(files.length)).toList.map(n => byIndex.get(n).foldMap(label)),
            completed = ended.length,
            ongoing = ongoing
          )
        )

      if !ScorpioChannelBars.isShown(props.progress) then EmptyVdom
      else
        <.div(ObserveStyles.ScorpioChannels)(
          props.planned.sortBy(_._1.ordinal).map(bar).toTagMod
        )
    ):

  def isShown(progress: StepProgress.Files): Boolean = progress.files.exists(_.channel.isDefined)

  def planned(row: SequenceRow[?]): List[(ScorpioChannel, Int)] =
    List(
      ScorpioChannel.G -> row.scorpioG,
      ScorpioChannel.R -> row.scorpioR,
      ScorpioChannel.I -> row.scorpioI,
      ScorpioChannel.Z -> row.scorpioZ
    ).collect { case (c, Some(v)) => c -> v.exposureCount.value }

  // The step row grows by one line for each channel bar, see observe-scorpio-channel in the styles
  def rowHeight(row: SequenceRow[?], stepId: Step.Id, progress: Option[StepProgress]): TagMod =
    progress
      .collect { case f: StepProgress.Files if f.stepId === stepId && isShown(f) => f }
      .map(_ => ^.height := s"calc(60px + ${planned(row).length * 1.25}rem)")
      .whenDefined
