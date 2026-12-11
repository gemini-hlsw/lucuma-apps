// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.data.NonEmptyChain
import cats.syntax.all.*
import lucuma.core.enums.SmartGcalType
import lucuma.core.model.sequence.StepConfig
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.enums.StepExecutionState
import lucuma.ui.sequence.SequenceRow
import observe.model.ObserveStage
import observe.model.StepState
import observe.model.dhs.ImageFileId
import observe.model.enums.ExecutionStepType

/**
 * The message of a running step's progress: its files, once known, the time left, where in the step
 * it is, and its status.
 */
case class ProgressLabel(
  files:     Option[String],
  remaining: Option[String],
  status:    List[String],
  detail:    Option[String] = none
):
  def text: String =
    (files.toList ++ remaining.toList ++ detail.toList ++ status)
      .filterNot(_.isEmpty)
      .mkString(" - ")

/**
 * The message of a running step's progress, shown at the same moments as in Seqexec.
 *
 * @param fileIds
 *   the files of the step, once known
 * @param remainingTimeSpan
 *   the time left, once the instrument reports it
 * @param stage
 *   the stage the instrument last reported, if it reported any
 */
def renderProgressLabel(
  fileIds:                  Option[NonEmptyChain[ImageFileId]],
  remainingTimeSpan:        Option[TimeSpan],
  isStepInterruptRequested: Boolean,
  isSequenceHoldRequested:  Boolean,
  isPausedInStep:           Boolean,
  stage:                    Option[ObserveStage]
): ProgressLabel =
  // "mm:ss (s s) Remaining"
  def duration(remaining: TimeSpan): String =
    val remainingSecs: Int = (remaining.toMicroseconds / 1000000).toInt
    val remainingMins: Int = remainingSecs / 60
    val secsRemainder: Int = remainingSecs % 60
    val onlySecs: String   = if (remainingMins == 0) "" else s"($remainingSecs s)"
    List(f"$remainingMins:$secsRemainder%02d", onlySecs, "Remaining")
      .filterNot(_.isEmpty)
      .mkString(" ")

  val left: Option[TimeSpan] = remainingTimeSpan.filter(_.toMicroseconds > 0)

  // The step configures its subsystems before its observe starts. Its file may be known only once
  // it exposes, so the first progress report also marks the start.
  val files: Option[String] = fileIds.map(_.toList.mkString("/"))

  if files.isEmpty && remainingTimeSpan.isEmpty && stage.isEmpty then
    ProgressLabel(none, none, List(if isSequenceHoldRequested then "Holding..." else "Configuring"))
  else if isPausedInStep then ProgressLabel(files, left.map(duration), List("Paused"))
  else if isStepInterruptRequested then
    ProgressLabel(files, none, List("Stopping", "Reading out..."))
  else
    stage match
      case Some(ObserveStage.Preparing)  => ProgressLabel(files, none, List("Preparing"))
      case Some(ObserveStage.ReadingOut) => ProgressLabel(files, none, List("Reading out..."))
      case Some(ObserveStage.WritingMEF) => ProgressLabel(files, none, List("Writing file..."))
      case _                             =>
        remainingTimeSpan.fold(ProgressLabel(files, none, Nil)): _ =>
          left.fold(ProgressLabel(files, none, List("Reading out..."))): l =>
            ProgressLabel(files, duration(l).some, Nil)

extension [D](row: SequenceRow[D])
  def stepType(isNodAndShuffle: Boolean): Option[ExecutionStepType] =
    (row.stepConfig, isNodAndShuffle) match
      case (Some(StepConfig.Bias), _)                          => ExecutionStepType.Bias.some
      case (Some(StepConfig.Dark), true)                       => ExecutionStepType.NodAndShuffleDark.some
      case (Some(StepConfig.Dark), _)                          => ExecutionStepType.Dark.some
      case (Some(StepConfig.Gcal(_, _, _, _)), _)              => ExecutionStepType.Calibration.some
      case (Some(StepConfig.Science), true)                    => ExecutionStepType.NodAndShuffle.some
      case (Some(StepConfig.Science), _)                       => ExecutionStepType.Object.some
      case (Some(StepConfig.SmartGcal(SmartGcalType.Arc)), _)  => ExecutionStepType.Arc.some
      case (Some(StepConfig.SmartGcal(SmartGcalType.Flat)), _) => ExecutionStepType.Flat.some
      case (Some(StepConfig.SmartGcal(_)), _)                  => none // Unknown SmartGcal type
      case _                                                   => none
      // TODO ExecutionStepType.AlignAndCalib in GPI

  // TODO Rethink this. There's no Present steps anymore.
  def stepTime: StepTime =
    if (row.isFinished) StepTime.Past
    else StepTime.Future

  def isFirstInAtom: Boolean =
    row match
      case futureStep @ SequenceRow.FutureStep(_, _, _, _, _, _) => futureStep.firstOf.isDefined
      case _                                                     => false

  def stepState: StepState =
    row match
      case SequenceRow.FutureStep(_, _, _, _, _, _)               => StepState.Pending
      case SequenceRow.Executed.ExecutedStep(_, stepRecord, _, _) =>
        stepRecord.executionState match
          case StepExecutionState.NotStarted => StepState.Pending
          case StepExecutionState.Ongoing    => StepState.Running
          case StepExecutionState.Aborted    => StepState.Aborted
          case StepExecutionState.Completed  => StepState.Completed
          case StepExecutionState.Stopped    => StepState.Completed
          case StepExecutionState.Abandoned  => StepState.Failed("Abandoned")
      case _                                                      => StepState.Completed

  def fileIds: Option[NonEmptyChain[ImageFileId]] =
    row match
      case SequenceRow.Executed.ExecutedStep(_, stepRecord, _, _) =>
        NonEmptyChain
          .fromSeq(stepRecord.datasets)
          .map(_.map(ds => ImageFileId(ds.filename.format.stripSuffix(".fits"))))
      case _                                                      => none
