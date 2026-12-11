// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.Instrument
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Step
import lucuma.react.common.*
import lucuma.react.fa.IconSize
import lucuma.react.primereact.*
import lucuma.typed.primereact.components.ButtonGroup
import lucuma.ui.sequence.SequenceIcons
import observe.model.SequenceStatus
import observe.model.enums.PendingObserveCmd
import observe.model.operations.*
import observe.model.operations.Operations.*
import observe.ui.Icons
import observe.ui.ObserveStyles
import observe.ui.components.DefaultTooltipOptions
import observe.ui.model.AppContext
import observe.ui.model.ObservationRequests
import observe.ui.services.SequenceApi

/**
 * Contains a set of control buttons like stop/abort
 *
 * @param strip
 *   which of the buttons to show: those that act now, or those that act at the end of the cycle
 * @param isNodAndShuffle
 *   whether the step nods and shuffles: it can also be paused or stopped at the end of the cycle
 * @param pendingObserveCmd
 *   the pause or stop that waits for the end of the cycle
 */
case class ExposureControlButtons(
  obsId:             Observation.Id,
  instrument:        Instrument,
  sequenceStatus:    SequenceStatus,
  stepId:            Step.Id,
  isPausedInStep:    Boolean,
  isExposure:        Boolean,
  isNodAndShuffle:   Boolean,
  isNodding:         Boolean,
  isReadingOut:      Boolean,
  pendingObserveCmd: Option[PendingObserveCmd],
  requests:          ObservationRequests,
  strip:             ExposureControlButtons.Strip
) extends ReactFnProps(ExposureControlButtons):
  val operations: List[Operations] =
    instrument.operations(OperationLevel.Exposure, isPausedInStep, isMultiLevel = false)

  // A step that nods and shuffles can also be paused or stopped at the end of the cycle.
  val endOfCycleOperations: List[Operations] =
    if isNodAndShuffle then instrument.operations(OperationLevel.NsCycle, isPausedInStep, true)
    else Nil

  val isRunning: Boolean = sequenceStatus.isRunning

  // Only a stop/abort/pause-exposure already in progress (step interrupt requested) locks these
  // buttons. A pending "Hold sequence" request (sequence hold requested) lets the exposure run to
  // completion, so it must still be possible to stop or abort it.
  val isStepInterruptRequested: Boolean = sequenceStatus.isStepInterruptRequested

  val requestInFlight: Boolean = requests.stepRequestInFlight

  // Nothing can be asked of an exposure that is not exposing, unless it is paused, or that is
  // already being interrupted. One that waits for the end of the cycle to pause or stop still
  // exposes, and can be interrupted.
  val isLocked: Boolean =
    requestInFlight || !(isExposure || isPausedInStep) ||
      (isStepInterruptRequested && pendingObserveCmd.isEmpty)

  // As in Seqexec, these stay available through the nods between sub-exposures. Only one pause or
  // stop can wait for the end of the cycle.
  val isEndOfCycleLocked: Boolean =
    requestInFlight || !isNodding || isReadingOut || isPausedInStep ||
      pendingObserveCmd.isDefined || isStepInterruptRequested

// As `DefaultTooltipOptions`, but shown while the buttons are disabled, which is most of the step.
private val EndOfCycleTooltipOptions: TooltipOptions =
  TooltipOptions(
    position = Tooltip.Position.Top,
    showDelay = 100,
    autoHide = false,
    showOnDisabled = true
  )

object ExposureControlButtons
    extends ReactFnComponent[ExposureControlButtons](props =>
      for
        _           <- useGivenContext(AppContext)
        sequenceApi <- useContext(SequenceApi.ctx)
      yield
        def button(operation: Operations): VdomNode =
          operation match
            case ResumeExposure                           =>
              Button(
                clazz = ObserveStyles.PlayButton,
                icon = Icons.Play,
                tooltip = "Resume the current exposure",
                tooltipOptions = DefaultTooltipOptions,
                disabled = props.requestInFlight || !props.isPausedInStep,
                onClickE = _.stopPropagationCB >> sequenceApi.resumeExposure(props.obsId).runAsync
              )
            case PauseExposure | PauseExposureImmediately =>
              Button(
                clazz = ObserveStyles.PauseButton,
                icon = Icons.Pause,
                tooltip = "Pause the exposure now",
                tooltipOptions = DefaultTooltipOptions,
                // Pausing now would replace the command waiting for the end of the cycle.
                disabled =
                  props.isLocked || props.isPausedInStep || props.pendingObserveCmd.isDefined,
                onClickE = _.stopPropagationCB >> sequenceApi.pauseExposure(props.obsId).runAsync
              )
            case StopExposure | StopExposureImmediately   =>
              Button(
                clazz = ObserveStyles.StopButton,
                icon = Icons.Stop.withSize(IconSize.LG),
                tooltip = "Stop the exposure now",
                tooltipOptions = DefaultTooltipOptions,
                disabled = props.isLocked,
                onClickE = _.stopPropagationCB >> sequenceApi.stopExposure(props.obsId).runAsync
              )
            case AbortExposure                            =>
              Button(
                clazz = ObserveStyles.AbortButton,
                icon = SequenceIcons.XMark.withSize(IconSize.LG),
                tooltip = "Abort the current exposure",
                tooltipOptions = DefaultTooltipOptions,
                disabled = props.isLocked,
                onClickE = _.stopPropagationCB >> sequenceApi.abortExposure(props.obsId).runAsync
              )
            case PauseExposureGracefully                  =>
              Button(
                clazz = ObserveStyles.PauseButton,
                icon = Icons.Pause,
                tooltip = "Pause the current exposure at the end of the cycle",
                tooltipOptions = EndOfCycleTooltipOptions,
                loading = props.pendingObserveCmd.contains_(PendingObserveCmd.PauseGracefully),
                disabled = props.isEndOfCycleLocked,
                onClickE =
                  _.stopPropagationCB >> sequenceApi.pauseExposureGracefully(props.obsId).runAsync
              )
            case StopExposureGracefully                   =>
              Button(
                clazz = ObserveStyles.StopButton,
                icon = Icons.Stop.withSize(IconSize.LG),
                tooltip = "Stop the current exposure at the end of the cycle",
                tooltipOptions = EndOfCycleTooltipOptions,
                loading = props.pendingObserveCmd.contains_(PendingObserveCmd.StopGracefully),
                disabled = props.isEndOfCycleLocked,
                onClickE =
                  _.stopPropagationCB >> sequenceApi.stopExposureGracefully(props.obsId).runAsync
              )

        val controls: VdomNode =
          if props.operations.nonEmpty then
            ButtonGroup(ObserveStyles.ControlButtonStrip)(
              // ObserveStyles.notInMobile,
              TagMod.when(props.isRunning)(props.operations.map(button).toTagMod)
            )
          else EmptyVdom

        // Shown disabled when they do not apply, as the other controls, and hidden with them. Kept
        // in place either way, so that the progress next to it does not move.
        val endOfCycleControls: VdomNode =
          if props.endOfCycleOperations.nonEmpty then
            <.div(
              ObserveStyles.EndOfCycleControls,
              ObserveStyles.EndOfCycleControlsHidden.unless(props.isRunning)
            )(
              ButtonGroup(ObserveStyles.ControlButtonStrip |+| ObserveStyles.EndOfCycleButtonStrip)(
                props.endOfCycleOperations.map(button).toTagMod
              )
            )
          else EmptyVdom

        props.strip match
          case ExposureControlButtons.Strip.Exposure   => controls
          case ExposureControlButtons.Strip.EndOfCycle => endOfCycleControls
    ):

  /** The buttons that act on the exposure now, or those that act at the end of the cycle. */
  enum Strip:
    case Exposure, EndOfCycle
