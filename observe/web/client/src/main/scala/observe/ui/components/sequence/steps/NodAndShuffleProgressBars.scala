// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.data.NonEmptyChain
import cats.syntax.all.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.util.TimeSpan
import lucuma.react.common.*
import lucuma.ui.components.SegmentedProgressBar
import observe.model.NsRunningState
import observe.model.ObserveStage
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.model.dhs.ImageFileId
import observe.model.enums.NodAndShuffleStage
import observe.model.enums.NsAction
import observe.ui.ObserveStyles

/**
 * The progress of a step that nods and shuffles: a bar of the whole step, with a section for each
 * cycle, then a bar of the nods of the current cycle and the controls that act at the end of the
 * cycle.
 *
 * Which nod is under way comes from the step as Observe runs it. The instrument's progress reports
 * give only the time left: the nod they name can lag behind, and the simulator reports the first
 * nod as a plain exposure.
 *
 * @param cycles
 *   the cycles of the step
 * @param nodExposure
 *   the exposure time of one nod
 * @param running
 *   where the step is, once it starts nodding
 * @param progress
 *   the last progress report of the instrument
 * @param endOfCycleControls
 *   the buttons that pause or stop the step at the end of the cycle
 */
case class NodAndShuffleProgressBars(
  cycles:              Int,
  nodExposure:         TimeSpan,
  running:             Option[NsRunningState],
  progress:            Option[StepProgress],
  sequenceStatus:      SequenceStatus,
  fileIds:             Option[NonEmptyChain[ImageFileId]],
  isPausedInStep:      Boolean,
  isEndOfCyclePending: Boolean,
  endOfCycleControls:  VdomNode
) extends ReactFnProps(NodAndShuffleProgressBars):
  // A pause or stop that waits for the end of the cycle lets the exposure go on until then.
  val isStepInterruptRequested: Boolean =
    sequenceStatus.isStepInterruptRequested && !isEndOfCyclePending

object NodAndShuffleProgressBars
    extends ReactFnComponent[NodAndShuffleProgressBars](props =>
      import NodAndShuffleProgress.*

      // The step stops reporting where it is while paused, so the last place known is kept for then.
      for lastRunning <- useRef(props.running)
      yield
        val running: Option[NsRunningState] =
          props.running.orElse(lastRunning.value.filter(_ => props.isPausedInStep))
        lastRunning.value = running

        val position: Option[Position] =
          running.map(r => Position(props.cycles, r.sub.cycle.value, r.sub.stageIndex.value))

        def label(remaining: Option[TimeSpan], stage: Option[ObserveStage]): ProgressLabel =
          renderProgressLabel(
            props.fileIds,
            remaining,
            props.isStepInterruptRequested,
            props.sequenceStatus.isSequenceHoldRequested,
            props.isPausedInStep,
            stage
          ).copy(detail = position.map(at => s"Cycle ${at.cycle + 1}"))

        def bars(at: Position, nodFraction: Double, label: ProgressLabel): VdomNode =
          render(at, nodFraction, label, props.endOfCycleControls)

        def still(at: Position, nodFraction: Double, stage: Option[ObserveStage]): VdomNode =
          bars(
            at,
            nodFraction,
            label(
              (props.nodExposure *| BigDecimal(1 - nodFraction) +| at.after(
                props.nodExposure
              )).some,
              stage
            )
          )

        (running.map(_.action), position) match
          case (Some(NsAction.StageObserveStart), Some(at))    =>
            // Each nod counts down on its own, so the bars restart with it instead of running back.
            React.Fragment.withKey(s"${at.cycle}-${at.nod}")(
              NodProgress(
                at,
                props.nodExposure,
                props.progress,
                props.sequenceStatus.isRunning,
                props.isStepInterruptRequested,
                props.isPausedInStep,
                label,
                bars
              )
            )
          case (Some(NsAction.StageObserveComplete), Some(at)) =>
            still(at, 1.0, props.progress.map(_.stage))
          case (Some(NsAction.Done), Some(at))                 =>
            still(at.copy(nod = Nods.length - 1), 1.0, ObserveStage.ReadingOut.some)
          case (_, Some(at))                                   =>
            // Between nods, while the telescope moves, the time left is shown, as in Seqexec.
            still(at, 0.0, none)
          case (_, None)                                       =>
            bars(
              Position(props.cycles, 0, 0),
              0.0,
              label(none, props.progress.map(_.stage))
            )
    )

/** The pieces of the nod and shuffle progress. */
private object NodAndShuffleProgress:
  val Nods: List[NodAndShuffleStage] = NodAndShuffleStage.NsSequence.toList

  /** A nod of the step: its cycle and its place in the cycle. */
  case class Position(cycles: Int, cycle: Int, nod: Int):
    /** The time left after this nod: the cycle's other nods and the other cycles. */
    def after(nodExposure: TimeSpan): TimeSpan =
      val pendingNods: Long = (Nods.length - 1 - nod) + Nods.length.toLong * (cycles - 1 - cycle)
      TimeSpan.unsafeFromMicroseconds(nodExposure.toMicroseconds * pendingNods.max(0L))

  def render(
    at:                 Position,
    nodFraction:        Double,
    label:              ProgressLabel,
    endOfCycleControls: VdomNode
  ): VdomNode =
    <.div(ObserveStyles.NodAndShuffleProgress)(
      SegmentedProgressBar(
        List.fill(at.cycles)(""),
        at.cycle,
        (at.nod + nodFraction) / Nods.length,
        ObserveStyles.ObservationStepProgressBar,
        label.text.some
      ),
      <.div(ObserveStyles.NodAndShuffleNodBar, ^.title := "Nods of the current cycle")(
        SegmentedProgressBar(Nods.map(_.symbol.name), at.nod, nodFraction)
      ),
      endOfCycleControls
    )

  case class NodProgress(
    at:                       Position,
    nodExposure:              TimeSpan,
    progress:                 Option[StepProgress],
    isRunning:                Boolean,
    isStepInterruptRequested: Boolean,
    isPausedInStep:           Boolean,
    label:                    (Option[TimeSpan], Option[ObserveStage]) => ProgressLabel,
    bars:                     (Position, Double, ProgressLabel) => VdomNode
  ) extends ReactFnProps(NodProgress)

  object NodProgress
      extends ReactFnComponent[NodProgress](props =>
        for
          // The last report of the previous nod may still be the latest one when this nod starts.
          previous <- useRef(props.progress)
          report    = props.progress.filterNot(p => previous.value.contains_(p))
          smooth   <- SmoothRemaining.useSmoothRemaining(
                        report.fold(props.nodExposure)(_.total),
                        report.map(_.remaining),
                        props.isStepInterruptRequested || !props.isRunning || props.isPausedInStep ||
                          !report.exists(_.stage === ObserveStage.Exposure),
                        props.isStepInterruptRequested
                      )
        yield props.bars(
          props.at,
          report.foldMap(_ => smooth.fraction),
          props.label(
            (smooth.remaining +| props.at.after(props.nodExposure)).some,
            report.map(_.stage)
          )
        )
      )
