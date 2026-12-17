// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.syntax.all.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import lucuma.react.common.*
import lucuma.ui.components.SegmentedProgressBar
import lucuma.ui.sequence.SequenceRow
import observe.model.FileProgress
import observe.model.FileStage
import observe.model.ObserveStage
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.ui.ObserveStyles

/**
 * The files of a step that writes several, with the done count, as "5 of 7 files". Failed files are
 * not done.
 */
def filesCount(progress: StepProgress.Regular): String =
  s"${progress.files.count(_.stage === FileStage.Done)} of ${progress.expected} files"

/**
 * One bar for each planned channel, with a section for each of its exposures. Hidden while no file
 * has a channel.
 *
 * @param planned
 *   the exposure count of each planned channel
 */
case class ScorpioChannelBars(
  progress:       StepProgress.Regular,
  planned:        List[(ScorpioFilter, Int)],
  sequenceStatus: SequenceStatus,
  isPausedInStep: Boolean
) extends ReactFnProps(ScorpioChannelBars)

object ScorpioChannelBars
    extends ReactFnComponent[ScorpioChannelBars](props =>
      if !ScorpioChannelBars.isShown(props.progress) then EmptyVdom
      else
        <.div(ObserveStyles.ScorpioChannels)(
          props.planned
            .sortBy(_._1.ordinal)
            .map: (channel, count) =>
              val files   = props.progress.files.filter(_.channel.contains_(channel))
              val ended   =
                files.takeWhile(f => f.stage === FileStage.Done || f.stage === FileStage.Failed)
              val current = files.find(_.exposure.contains_(ended.length + 1))
              // Each file counts down on its own: the bar restarts once the file starts, as a nod does
              React.Fragment.withKey(s"${channel.shortName}-${current.foldMap(_.file.value)}")(
                ChannelBar(
                  channel,
                  count.max(files.length),
                  files,
                  ended.length,
                  props.sequenceStatus,
                  props.isPausedInStep
                )
              )
            .toTagMod
        )
    ):

  def isShown(progress: StepProgress.Regular): Boolean = progress.files.exists(_.channel.isDefined)

  // Each detector pair runs with one channel's settings, as the server sends them
  def planned(row: SequenceRow[?]): List[(ScorpioFilter, Int)] =
    val gr = row.scorpioG.orElse(row.scorpioR)
    val zi = row.scorpioZ.orElse(row.scorpioI)
    List(
      ScorpioFilter.G -> (row.scorpioG *> gr),
      ScorpioFilter.R -> (row.scorpioR *> gr),
      ScorpioFilter.I -> (row.scorpioI *> zi),
      ScorpioFilter.Z -> (row.scorpioZ *> zi)
    ).collect { case (c, Some(v)) => c -> v.exposureCount.value }

  // The step row grows by one line for each channel bar, see observe-scorpio-channel in the styles
  def rowHeight(row: SequenceRow[?], stepId: Step.Id, progress: Option[StepProgress]): TagMod =
    progress
      .collect { case f: StepProgress.Regular if f.stepId === stepId && isShown(f) => f }
      .map(_ => ^.height := s"calc(60px + ${planned(row).length * 1.25}rem)")
      .whenDefined

/**
 * The bar of one channel. Its files end one after the other: the ended ones fill their sections,
 * and the current one counts down smoothly, as the bar of a step does.
 */
private case class ChannelBar(
  channel:        ScorpioFilter,
  count:          Int,
  files:          List[FileProgress],
  ended:          Int,
  sequenceStatus: SequenceStatus,
  isPausedInStep: Boolean
) extends ReactFnProps(ChannelBar):
  val current: Option[FileProgress] = files.find(_.exposure.contains_(ended + 1))

  // Without a planned time the file has no countdown, only its stage
  val isCounting: Boolean =
    current.exists(f => f.stage === FileStage.Exposure && f.total.isDefined)

  val stage: Option[ObserveStage] = current
    .map(_.stage)
    .collect:
      case FileStage.Exposure   => ObserveStage.Exposure
      case FileStage.ReadingOut => ObserveStage.ReadingOut
      case FileStage.Writing    => ObserveStage.WritingMEF

private object ChannelBar
    extends ReactFnComponent[ChannelBar](props =>
      val interrupted: Boolean = props.sequenceStatus.isStepInterruptRequested
      for smooth <- SmoothRemaining.useSmoothRemaining(
                      props.current.flatMap(_.total).getOrElse(TimeSpan.Zero),
                      props.current.flatMap(_.remaining),
                      interrupted || !props.sequenceStatus.isRunning || props.isPausedInStep ||
                        !props.isCounting,
                      interrupted
                    )
      yield
        val currentLabel: String =
          renderProgressLabel(
            none,
            Option.when(props.isCounting)(smooth.remaining),
            interrupted,
            props.sequenceStatus.isSequenceHoldRequested,
            props.isPausedInStep,
            props.stage
          ).text

        def label(f: FileProgress): String =
          f.stage match
            case FileStage.Done   => "Done"
            case FileStage.Failed => "Failed"
            case _                => currentLabel

        val ongoing: Double =
          props.current.foldMap: f =>
            if f.stage =!= FileStage.Exposure then 1.0
            else if props.isCounting then smooth.fraction
            else 0.0

        val state: Css =
          if props.files.exists(_.stage === FileStage.Failed) then
            ObserveStyles.ScorpioChannelFailed
          else if props.current.exists(_.overdue) then ObserveStyles.ScorpioChannelOverdue
          else Css.Empty

        val byIndex: Map[Int, FileProgress] = props.files.flatMap(f => f.exposure.map(_ -> f)).toMap

        <.div(
          ObserveStyles.ScorpioChannel |+| Css(
            s"observe-scorpio-channel-${props.channel.shortName}"
          ) |+| state
        )(
          <.span(ObserveStyles.ScorpioChannelName)(props.channel.shortName),
          SegmentedProgressBar(
            (1 to props.count).toList.map(n => byIndex.get(n).foldMap(label)),
            completed = props.ended,
            ongoing = ongoing
          )
        )
    )
