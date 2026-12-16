// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.data.NonEmptyChain
import cats.syntax.all.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import lucuma.react.common.*
import lucuma.ui.sequence.StepTypeDisplay
import observe.model.NsRunningState
import observe.model.ObserveStage
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.model.Subsystem
import observe.model.SubsystemOverrides
import observe.model.dhs.ImageFileId
import observe.model.enums.ActionStatus
import observe.model.enums.NsAction
import observe.model.enums.PendingObserveCmd
import observe.ui.ObserveStyles
import observe.ui.model.ObservationRequests
import observe.ui.model.enums.ClientMode

/**
 * What the progress of a step that nods and shuffles needs beyond the common.
 *
 * @param nodExposure
 *   the exposure time of one nod
 * @param running
 *   where the step is, as Observe runs it
 * @param pendingObserveCmd
 *   the pause or stop that waits for the end of the cycle
 */
case class NodAndShuffleStepState(
  cycles:            Int,
  nodExposure:       TimeSpan,
  running:           Option[NsRunningState],
  pendingObserveCmd: Option[PendingObserveCmd]
)

/**
 * @param nodAndShuffle
 *   set if the step nods and shuffles
 * @param scorpioChannels
 *   the exposure count of each planned channel of a Scorpio step
 */
case class StepProgressCell(
  clientMode:         ClientMode,
  instrument:         Instrument,
  stepId:             Step.Id,
  stepType:           StepTypeDisplay,
  isFinished:         Boolean,
  obsId:              Observation.Id,
  requests:           ObservationRequests,
  loadedStepId:       Option[Step.Id],
  fileIds:            Option[NonEmptyChain[ImageFileId]],
  sequenceStatus:     SequenceStatus,
  isPausedInStep:     Boolean,
  subsystemStatus:    Map[Subsystem, ActionStatus],
  subsystemOverrides: SubsystemOverrides,
  exposureTime:       TimeSpan,
  progress:           Option[StepProgress],
  nodAndShuffle:      Option[NodAndShuffleStepState],
  scorpioChannels:    List[(ScorpioFilter, Int)],
  isPreview:          Boolean
) extends ReactFnProps(StepProgressCell):

  // We can have a runningStepId but the state as Idle if last step was aborted.
  private val isRunning: Boolean =
    (sequenceStatus.isRunning && requests.subsystemInFlight(stepId)) ||
      (loadedStepId.contains_(stepId) && !sequenceStatus.isIdle && !sequenceStatus.isError)

  private val isBias: Boolean = stepType === StepTypeDisplay.Bias

  // The last progress report of the instrument for this step, of either kind.
  private val nodAndShuffleProgress: Option[StepProgress] =
    progress.filter(_.stepId === stepId)

  private val isLoadedStep: Boolean =
    loadedStepId.contains_(stepId)

  private val filesProgress: Option[StepProgress.Regular] =
    nodAndShuffleProgress.collect { case r: StepProgress.Regular if r.expected > 0 => r }

  // The server knows the settings the detectors are sent, which the step's own may not match
  private val barExposureTime: TimeSpan = filesProgress.fold(exposureTime)(_.total)

object StepProgressCell
    extends ReactFnComponent[StepProgressCell](props =>
      def exposureControlButtons(strip: ExposureControlButtons.Strip): VdomNode =
        ExposureControlButtons(
          props.obsId,
          props.instrument,
          props.sequenceStatus,
          props.stepId,
          props.isPausedInStep,
          props.progress.exists(_.isExposure),
          props.nodAndShuffle.isDefined,
          props.nodAndShuffle.exists(_.running.exists(_.action =!= NsAction.Done)),
          props.nodAndShuffleProgress.exists(_.stage === ObserveStage.ReadingOut),
          props.nodAndShuffle.flatMap(_.pendingObserveCmd),
          props.requests,
          strip
        )

      <.div(ObserveStyles.ConfiguringRow)(
        SubsystemControls(
          props.obsId,
          props.stepId,
          props.subsystemStatus.map(_._1).toList,
          props.subsystemStatus,
          props.requests.subsystemRun.getOrElse(props.stepId, Map.empty),
          props.sequenceStatus,
          props.subsystemOverrides,
          props.clientMode,
          props.isLoadedStep
        ),
        exposureControlButtons(ExposureControlButtons.Strip.Exposure),
        if (props.isBias)
          // BiasStatus(
          //   props.obsIdName,
          //   props.step.get.id,
          //   fileId,
          //   stopping = !paused && props.isStopping,
          //   paused
          // )
          EmptyVdom
        else if (props.isRunning)
          props.nodAndShuffle.fold[VdomNode](
            <.div(ObserveStyles.StepProgressColumn)(
              // The bar restarts when its length changes, as when the first report arrives
              React.Fragment.withKey(props.barExposureTime.toMicroseconds.toString)(
                ObservationProgressBar(
                  props.obsId,
                  props.stepId,
                  props.sequenceStatus,
                  props.barExposureTime,
                  props.progress,
                  props.fileIds,
                  props.isPausedInStep
                )
              ),
              props.filesProgress.map: f =>
                ScorpioChannelBars(
                  f,
                  props.scorpioChannels,
                  props.sequenceStatus,
                  props.isPausedInStep
                )
            )
          ): nodAndShuffle =>
            NodAndShuffleProgressBars(
              nodAndShuffle.cycles,
              nodAndShuffle.nodExposure,
              nodAndShuffle.running,
              props.nodAndShuffleProgress,
              props.sequenceStatus,
              props.fileIds,
              props.isPausedInStep,
              nodAndShuffle.pendingObserveCmd.isDefined,
              exposureControlButtons(ExposureControlButtons.Strip.EndOfCycle)
            )
        else EmptyVdom
      )
    )
