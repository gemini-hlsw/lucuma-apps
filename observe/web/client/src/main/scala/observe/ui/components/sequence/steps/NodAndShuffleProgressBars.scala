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
import observe.model.ObserveStage
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.model.dhs.ImageFileId
import observe.model.enums.NodAndShuffleStage
import observe.ui.ObserveStyles

/**
 * The progress of a step that nods and shuffles: one bar with a section for each cycle over another
 * with a section for each nod of the current cycle.
 *
 * @param cycles
 *   the cycles of the step
 * @param progress
 *   the progress of the current nod, once the step reports it
 */
case class NodAndShuffleProgressBars(
  cycles:         Int,
  progress:       Option[StepProgress.NodAndShuffle],
  sequenceStatus: SequenceStatus,
  fileIds:        Option[NonEmptyChain[ImageFileId]],
  isPausedInStep: Boolean
) extends ReactFnProps(NodAndShuffleProgressBars)

object NodAndShuffleProgressBars
    extends ReactFnComponent[NodAndShuffleProgressBars](props =>
      props.progress.fold[VdomNode](
        NodAndShuffleProgressBars.render(
          props.cycles,
          cycle = 0,
          nod = 0,
          nodFraction = 0.0,
          renderProgressLabel(
            props.fileIds,
            none,
            props.sequenceStatus.isStepInterruptRequested,
            props.isPausedInStep,
            ObserveStage.Preparing
          )
        )
      ): progress =>
        // Each nod counts down on its own, so the bars restart with it instead of running back.
        React.Fragment.withKey(s"${progress.sub.cycle.value}-${progress.sub.stageIndex.value}")(
          NodAndShuffleProgressBars
            .NodProgress(progress, props.sequenceStatus, props.fileIds, props.isPausedInStep)
        )
    ):
  private val Nods: List[NodAndShuffleStage] = NodAndShuffleStage.NsSequence.toList

  private def render(
    cycles:      Int,
    cycle:       Int,
    nod:         Int,
    nodFraction: Double,
    label:       String
  ): VdomNode =
    <.div(ObserveStyles.NodAndShuffleProgress)(
      <.div(ObserveStyles.NodAndShuffleProgressLabel)(label),
      <.div(ObserveStyles.NodAndShuffleProgressBars)(
        <.span("Cycle"),
        SegmentedProgressBar(
          List.tabulate(cycles)(index => (index + 1).toString),
          cycle,
          (nod + nodFraction) / Nods.length
        ),
        <.span("Nod"),
        SegmentedProgressBar(Nods.map(_.symbol.name), nod, nodFraction)
      )
    )

  private case class NodProgress(
    progress:       StepProgress.NodAndShuffle,
    sequenceStatus: SequenceStatus,
    fileIds:        Option[NonEmptyChain[ImageFileId]],
    isPausedInStep: Boolean
  ) extends ReactFnProps(NodProgress):
    val cycles: Int = progress.sub.totalCycles.value
    val cycle: Int  = progress.sub.cycle.value
    val nod: Int    = progress.sub.stageIndex.value

    val isStepInterruptRequested: Boolean = sequenceStatus.isStepInterruptRequested

    val isStatic: Boolean =
      isStepInterruptRequested || !sequenceStatus.isRunning ||
        progress.stage =!= ObserveStage.Exposure || isPausedInStep

    /** What is left of the step after this nod: the cycle's other nods and the other cycles. */
    val afterNod: TimeSpan =
      val pendingNods: Long = (Nods.length - 1 - nod) + Nods.length.toLong * (cycles - 1 - cycle)
      TimeSpan.unsafeFromMicroseconds(progress.total.toMicroseconds * pendingNods.max(0L))

  private object NodProgress
      extends ReactFnComponent[NodProgress](props =>
        for smooth <- SmoothRemaining.useSmoothRemaining(
                        props.progress.total,
                        props.progress.remaining.some,
                        props.isStatic,
                        props.isStepInterruptRequested
                      )
        yield render(
          props.cycles,
          props.cycle,
          props.nod,
          smooth.fraction,
          renderProgressLabel(
            props.fileIds,
            (smooth.remaining +| props.afterNod).some,
            props.isStepInterruptRequested,
            props.isPausedInStep,
            props.progress.stage
          )
        )
      )
