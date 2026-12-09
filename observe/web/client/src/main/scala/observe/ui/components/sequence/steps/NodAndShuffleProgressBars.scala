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
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.model.dhs.ImageFileId
import observe.model.enums.NodAndShuffleStage
import observe.ui.ObserveStyles

/**
 * The progress of a step that nods and shuffles: one bar with a section for each cycle over
 * another with a section for each nod of the current cycle.
 */
case class NodAndShuffleProgressBars(
  progress:       StepProgress.NodAndShuffle,
  sequenceStatus: SequenceStatus,
  fileIds:        Option[NonEmptyChain[ImageFileId]],
  isPausedInStep: Boolean
) extends ReactFnProps(NodAndShuffleProgressBars):
  private val nods: List[NodAndShuffleStage] = NodAndShuffleStage.NsSequence.toList

  val nodLabels: List[String] = nods.map(_.symbol.name)

  val cycles: Int = progress.sub.totalCycles.value

  val cycleLabels: List[String] = List.tabulate(cycles)(index => (index + 1).toString)

  val cycle: Int = progress.sub.cycle.value

  val nod: Int = progress.sub.stageIndex.value

  private val nodMicros: Long = progress.total.toMicroseconds

  private val remainingNodMicros: Long = progress.remaining.toMicroseconds.max(0L).min(nodMicros)

  /** How far the current nod is, from 0 to 1. */
  val nodFraction: Double =
    if nodMicros > 0 then (nodMicros - remainingNodMicros).toDouble / nodMicros else 0.0

  /** How far the current cycle is, from 0 to 1. */
  val cycleFraction: Double = (nod + nodFraction) / nods.length

  /** What is left of the step: of this nod, of the cycle's other nods and of the other cycles. */
  val remaining: TimeSpan =
    val pendingNods: Long = (nods.length - 1 - nod) + nods.length.toLong * (cycles - 1 - cycle)
    TimeSpan.unsafeFromMicroseconds(remainingNodMicros + nodMicros * pendingNods.max(0L))

object NodAndShuffleProgressBars
    extends ReactFnComponent[NodAndShuffleProgressBars](props =>
      <.div(ObserveStyles.NodAndShuffleProgress)(
        <.div(ObserveStyles.NodAndShuffleProgressLabel)(
          renderProgressLabel(
            props.fileIds,
            props.remaining.some,
            props.sequenceStatus.isStepInterruptRequested,
            props.isPausedInStep,
            props.progress.stage
          )
        ),
        <.div(ObserveStyles.NodAndShuffleProgressBars)(
          <.span("Cycle"),
          SegmentedProgressBar(props.cycleLabels, props.cycle, props.cycleFraction),
          <.span("Nod"),
          SegmentedProgressBar(props.nodLabels, props.nod, props.nodFraction)
        )
      )
    )
