// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.data.NonEmptyChain
import cats.syntax.all.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.Instrument
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import lucuma.react.common.*
import lucuma.ui.sequence.StepTypeDisplay
import observe.model.NsRunningState
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.model.Subsystem
import observe.model.SubsystemOverrides
import observe.model.dhs.ImageFileId
import observe.model.enums.ActionStatus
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
  // Set if the step nods and shuffles.
  nodAndShuffle:      Option[NodAndShuffleStepState],
  isPreview:          Boolean
) extends ReactFnProps(StepProgressCell):
  // def stepSelected(i: Step.Id): Boolean =
  //   selectedStep.exists(_ === i) && !isPreview &&
  //     // Will we always require logging in?
  //     ( /*clientStatus.isLogged ||*/ seqOperations.resourceRunNotIdle(i))

  // We can have a runningStepId but the state as Idle if last step was aborted.
  private val isRunning: Boolean =
    (sequenceStatus.isRunning && requests.subsystemInFlight(stepId)) ||
      (loadedStepId.contains_(stepId) && !sequenceStatus.isIdle && !sequenceStatus.isError)

  // private val anyError: Boolean =
  //   subsystemStatus.exists(_._2 === ActionStatus.Failed)

  private val isBias: Boolean = stepType === StepTypeDisplay.Bias

  // The last progress report of the instrument for this step, while it nods and shuffles.
  private val nodAndShuffleProgress: Option[StepProgress.NodAndShuffle] =
    progress.flatMap(StepProgress.nodAndShuffle.getOption).filter(_.stepId === stepId)

  private val isLoadedStep: Boolean =
    loadedStepId.contains_(stepId)

  // def canControlThisStep(selected: Option[Step.Id], hasControls: Boolean): Boolean =
  //   hasControls && selected.exists(_ === step.get.id)

  // def detailRows(selected: Option[StepId], hasControls: Boolean): DetailRows =
  //   if (((isNS || isNSInError) && canControlThisStep(selected, hasControls)) || isNSObserving)
  //     DetailRows.TwoDetailRows
  //   else if (isACRunning || isACInError)
  //     DetailRows.OneDetailRow
  //   else
  //     DetailRows.NoDetailRows

object StepProgressCell
    extends ReactFnComponent[StepProgressCell](props =>
      val exposureControlButtons: TagMod =
        ExposureControlButtons(
          props.obsId,
          props.instrument,
          props.sequenceStatus,
          props.stepId,
          props.isPausedInStep,
          props.progress.exists(_.isExposure),
          props.nodAndShuffle.isDefined,
          props.nodAndShuffle.flatMap(_.pendingObserveCmd),
          props.requests
        ) // .when(props.controlButtonsActive)

        // def step.getSystemsStatus(step.get: Step): VdomElement =
        //   <.div(
        //     ObserveStyles.configuringRow,
        //     <.div(
        //       ObserveStyles.specialStateLabel,
        //       "Configuring"
        //     ),
        //     <.div(
        //       ObserveStyles.subsystems,
        //       Step.configStatus
        //         .getOption(step.get)
        //         .orEmpty
        //         .sortBy(_._1)
        //         .map(Function.tupled(statusLabel))
        //         .toTagMod
        //     )
        //   )

        // (props.sequenceState, props.step.get) match
        //       case (f, s) if s.status === StepState.Running && s.fileId.isEmpty && f.userStopRequested =>
        // Case pause at the sequence level
        // step.getObservationPausing(props)
        // EmptyVdom
        //       case (_, s) if s.status === StepState.Running && s.fileId.isEmpty                        =>
        // Case configuring, label and status icons
        // step.getSystemsStatus(s)
        // EmptyVdom
        // case (_, s) if s.isObservePaused && s.fileId.isDefined                =>
        // Case for exposure paused, label and control buttons
        // stepObservationStatusAndFile(props, s.fileId.orEmpty, paused = true)
        // case (_, s) if s.status === StepState.Running && s.fileId.isDefined   =>
        // Case for a exposure onging, progress bar and control buttons
        // stepObservationStatusAndFile(props, s.fileId.orEmpty, paused = false)
        // case (_, s) if s.wasSkipped                                                              =>
        //   <.p("Skipped")
        // case (_, _) if props.step.get.skip                                                       =>
        //   <.p("Skip")
        // case (_, s) if s.status === StepState.Completed && s.fileId.isDefined =>
        //   <.p(ObserveStyles.ComponentLabel, s.fileId.map(_.value).orEmpty)
        // case (_, s) if props.stepSelected(s.id) && s.canConfigure             =>
        //   // step.getSubsystemControl(props)
        //   EmptyVdom
        // case _                                                                =>
        // <.p(ObserveStyles.ComponentLabel, props.step.get.shortName)

        // if (props.isRunning)
        //   stepObservationStatusAndFile(props, ImageFileId(""), paused = false)
        // else
        //   <.p(ObserveStyles.ComponentLabel, "Pending")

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
        exposureControlButtons,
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
          // props.nsStatus.fold[VdomNode] {
          props.nodAndShuffle.fold[VdomNode](
            ObservationProgressBar(
              props.obsId,
              props.stepId,
              props.sequenceStatus,
              props.exposureTime,
              props.progress,
              props.fileIds,
              props.isPausedInStep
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
              nodAndShuffle.pendingObserveCmd.isDefined
            )
        else EmptyVdom
        // } { nsStatus =>
        //   // NodAndShuffleProgressMessage(props.obsIdName,
        //   //                              props.step.get.id,
        //   //                              fileId,
        //   //                              props.isStopping,
        //   //                              paused,
        //   //                              nsStatus
        //   // )
        //   EmptyVdom
        // },
      )
    )
