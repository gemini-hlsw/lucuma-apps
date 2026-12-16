// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.data.NonEmptyChain
import cats.syntax.all.*
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import lucuma.react.common.*
import lucuma.ui.components.SegmentedProgressBar
import observe.model.ObserveStage
import observe.model.SequenceStatus
import observe.model.StepProgress
import observe.model.dhs.ImageFileId
import observe.ui.ObserveStyles

/**
 * Component to wrap the progress bar
 */
case class ObservationProgressBar(
  obsId:          Observation.Id,
  stepId:         Step.Id,
  sequenceStatus: SequenceStatus,
  exposureTime:   TimeSpan,
  progress:       Option[StepProgress],
  fileIds:        Option[NonEmptyChain[ImageFileId]],
  isPausedInStep: Boolean
) extends ReactFnProps(ObservationProgressBar):
  // A pending "Hold sequence" request (sequence hold requested) does not affect the current
  // exposure.
  val isStepInterruptRequested: Boolean = sequenceStatus.isStepInterruptRequested

  val isStatic: Boolean =
    isStepInterruptRequested || !sequenceStatus.isRunning ||
      !progress.map(_.stage).contains_(ObserveStage.Exposure) ||
      isPausedInStep

  val runningProgress: Option[StepProgress] =
    progress
      .filter(_.stepId === stepId)
      .filter(_.stage =!= ObserveStage.Preparing)

  val progressRemainingTime: Option[TimeSpan] =
    runningProgress.map(_.remaining)

object ObservationProgressBar
    extends ReactFnComponent[ObservationProgressBar](props =>
      for smooth <- SmoothRemaining.useSmoothRemaining(
                      props.exposureTime,
                      props.progressRemainingTime,
                      props.isStatic,
                      props.isStepInterruptRequested
                    )
      yield
        val step: String =
          renderProgressLabel(
            props.fileIds,
            props.runningProgress.as(smooth.remaining),
            props.isStepInterruptRequested,
            props.sequenceStatus.isSequenceHoldRequested,
            props.isPausedInStep,
            props.progress.filter(_.stepId === props.stepId).map(_.stage)
          ).text

        val label: String =
          (step :: props.runningProgress.collect {
            case f: StepProgress.Regular if f.expected > 0 =>
              filesCount(f)
          }.toList)
            .filterNot(_.isEmpty)
            .mkString(" - ")

        SegmentedProgressBar(
          List(label),
          completed = 0,
          ongoing = props.runningProgress.foldMap(_ => smooth.fraction),
          clazz = ObserveStyles.ObservationStepProgressBar
        )
    )
