// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui

import lucuma.react.common.style.Css

object ObserveStyles:
  val OnlySmallScreens = Css("only-small-screens")
  val OnlyLargeScreens = Css("only-large-screens")

  val LoginTitle: Css = Css("observe-login-title")

  val Centered: Css       = Css("observe-centered")
  val ComponentLabel: Css = Css("observe-component-label")
  val Shrinkable: Css     = Css("observe-shrinkable")

  // Prime components restyling
  val SequenceTabPanel: Css = Css("observe-sequence-tab-panel")

  val TopPanel: Css              = Css("observe-top-panel")
  val MainPanel: Css             = Css("observe-main-panel")
  val ActiveInstrumentLabel: Css = Css("observe-active-instrument-label")
  val LabelPointer: Css          = Css("observe-label-pointer")
  val TagDisabled: Css           = Css("observe-tag-disabled")

  val LogArea: Css = Css("observe-log-area")
  val Footer: Css  = Css("observe-footer")

  val ObservationArea: Css           = Css("observe-observation-area")
  val ObservationAreaError: Css      = Css("observe-observation-area-error")
  val SequenceTableToolbar: Css      = Css("observation-area-sequence-table-toolbar")
  val SequenceTableVisitButtons: Css = Css("observation-area-sequence-table-visit-buttons")
  val SequenceTableToolbarEnd: Css   = Css("observation-area-sequence-table-toolbar-end")

  val ObserveTable: Css = Css("observe-observe-table")

  val RowIdle: Css     = Css("observe-row-idle")
  val RowPositive: Css = Css("observe-row-positive")
  val RowWarning: Css  = Css("observe-row-warning")
  val RowActive: Css   = Css("observe-row-active")
  val RowNegative: Css = Css("observe-row-negative")
  val RowError: Css    = Css("observe-row-error")
  val RowDisabled: Css = Css("observe-row-disabled")
  val RowDone: Css     = Css("observe-row-done")

  val AcquisitionPrompt: Css        = Css("observe-acquisition-prompt")
  val AcquisitionPromptMain: Css    = Css("observe-acquisition-prompt-main")
  val AcquisitionPromptButtons: Css = Css("observe-acquisition-prompt-buttons")
  val AcquisitionPromptBusy: Css    = Css("observe-acquisition-prompt-busy")

  val ObsList: Css          = Css("observe-obs-list")
  val ObsListTableArea: Css = Css("observe-obs-list-table-area")
  val ObsListTable: Css     = Css("observe-obs-list-table")
  val LoadButtonCell: Css   = Css("observe-load-button-cell")
  val LoadButton: Css       = Css("observe-load-button")
  val LoadButtonGroup: Css  = Css("observe-load-button-group")
  val InQueueIcon: Css      = Css("observe-in-queue-icon")

  val DaytimeQueueTab: Css           = Css("observe-daytime-queue-tab")
  val DaytimeQueueControls: Css      = Css("observe-daytime-queue-controls")
  val DaytimeQueueToolbar: Css       = Css("observe-daytime-queue-toolbar")
  val DaytimeQueueToolbarGroup: Css  = Css("observe-daytime-queue-toolbar-group")
  val DaytimeQueueHoldButton: Css    = Css("observe-daytime-queue-hold-button")
  val DaytimeQueueModeItem: Css      = Css("observe-daytime-queue-mode-item")
  val DaytimeQueuePrediction: Css    = Css("observe-daytime-queue-prediction")
  val DaytimeQueuePredictionBar: Css = Css("observe-daytime-queue-prediction-bar")
  val DaytimeQueueLamps: Css         = Css("observe-daytime-queue-lamps")
  val DaytimeQueueLampsError: Css    = Css("observe-daytime-queue-lamps-error")
  val DaytimeQueueTable: Css         = Css("observe-daytime-queue-table")
  val DaytimeQueueActionButton: Css  = Css("observe-daytime-queue-action-button")
  val DaytimeQueuePauseRow: Css      = Css("observe-daytime-queue-pause-row")
  val DaytimeQueuePauseDivider: Css  = Css("observe-daytime-queue-pause-divider")
  val DaytimeQueueProgressBar: Css   = Css("observe-daytime-queue-progress-bar")
  val DaytimeQueueRemaining: Css     = Css("observe-daytime-queue-remaining")
  val DaytimeQueueEmpty: Css         = Css("observe-daytime-queue-empty")

  val ConfigSection: Css       = Css("observe-config-section")
  val AppShell: Css            = Css("observe-app-shell")
  val GuideBar: Css            = Css("observe-guide-bar")
  val ConditionsSection: Css   = Css("observe-conditions-section")
  val ConditionsLabel: Css     = Css("observe-conditions-label")
  val NamesSection: Css        = Css("observe-names-section")
  val ObserverArea: Css        = Css("observe-observer-area")
  val OperatorArea: Css        = Css("observe-operator-area")
  val ImageQualityArea: Css    = Css("observe-image-quality-area")
  val CloudExtinctionArea: Css = Css("observe-cloud-extinction-area")
  val WaterVaporArea: Css      = Css("observe-water-vapor-area")
  val SkyBackgroundArea: Css   = Css("observe-sky-background-area")

  val ConfiguringRow: Css = Css("observe-configuring-row")
  val StepTable: Css      = Css("observe-step-table")

  val StepRowWarning: Css        = Css("observe-step-row-warning")
  val StepRowError: Css          = Css("observe-step-row-error")
  val StepRowDone: Css           = Css("observe-step-row-done")
  val StepRowWithBreakpoint: Css = Css("observe-step-row-with-breakpoint")
  val StepRowInserted: Css       = Css("observe-step-row-inserted")
  val StepRowFirstInAtom: Css    = Css("observe-stepRow-first-in-atom")

  val ObservationStepProgressBar: Css = Css("observe-observation-progress-bar")
  val NodAndShuffleProgress: Css      = Css("observe-nod-and-shuffle-progress")
  val NodAndShuffleProgressLabel: Css = Css("observe-nod-and-shuffle-progress-label")
  val NodAndShuffleProgressBars: Css  = Css("observe-nod-and-shuffle-progress-bars")
  val ControlButtonStrip: Css         = Css("observe-control-button-strip")
  val PauseButton: Css                = Css("observe-pause-button")
  val SeqControlButtons: Css          = Css("observe-seq-control-buttons")
  val RewindButton: Css               = Css("observe-rewind-button")
  val SkipAcquisitionButton: Css      = Css("observe-skip-acquisition-button")
  val ResetAcquisitionButton: Css     = Css("observe-reset-acquisition-button")
  val UnloadButton: Css               = Css("observe-unload-button")
  val SequenceHoldButton: Css         = Css("observe-sequence-hold-button")
  val CancelSequenceHoldButton: Css   = Css("observe-cancel-sequence-hold-button")
  val CancelRewindButton: Css         = Css("observe-cancel-rewind-button")
  val StopButton: Css                 = Css("observe-stop-button")
  val PlayButton: Css                 = Css("observe-play-button")
  val AbortButton: Css                = Css("observe-abort-button")
  val ReloadButton: Css               = Css("observe-reload-button")
  val SingleButton: Css               = Css("observe-single-button")
  val IconSoft: Css                   = Css("observe-icon-soft")

  val GuidingCell: Css     = Css("observe-guiding-cell")
  val OffsetsBlock: Css    = Css("observe-offsets-block")
  val OffsetsNodLabel: Css = Css("observe-offsets-nod-label")
  val OffsetComponent: Css = Css("observe-offset-component")

  val StepTypeCell: Css              = Css("observe-step-type-cell")
  val StepTypeTag: Css               = Css("observe-step-type-tag")
  val StepTypeCompleted: Css         = Css("observe-step-type-completed")
  val StepTypeObject: Css            = Css("observe-step-type-object")
  val StepTypeArc: Css               = Css("observe-step-type-arc")
  val StepTypeFlat: Css              = Css("observe-step-type-flat")
  val StepTypeBias: Css              = Css("observe-step-type-bias")
  val StepTypeDark: Css              = Css("observe-step-type-dark")
  val StepTypeCalibration: Css       = Css("observe-step-type-calibration")
  val StepTypeAlignAndCalib: Css     = Css("observe-stepType-align-and-calib")
  val StepTypeNodAndShuffle: Css     = Css("observe-stepType-nod-and-shuffle")
  val StepTypeNodAndShuffleDark: Css = Css("observe-stepTypeNod-and-shuffle-dark")

  val BreakpointTableCell: Css = Css("observe-breakpoint-table-cell")

  val BreakpointHandle: Css = Css("observe-breakpoint-handle")
  val BreakpointIcon: Css   = Css("observe-breakpoint-icon")
  val ActiveBreakpoint: Css = Css("observe-active-breakpoint")
  val SkipHandle: Css       = Css("observe-skip-handle")
  val SkipIconSet: Css      = Css("observe-skip-icon-set")

  val DefaultCursor: Css     = Css("observe-default-cursor")
  val ConfigButtonStrip: Css = Css("observe-config-button-strip")
  val ConfigButton: Css      = Css("observe-config-button")

  val SyncingPanel: Css = Css("observe-syncing-panel")

  val ChecksOverrideDialog: Css        = Css("observe-checks-override-dialog")
  val SubsystemControlModesDialog: Css = Css("observe-systems-control-dialog")
  val SystemsControlRow: Css           = Css("observe-systems-control-row")
  val SystemsControlActive: Css        = Css("observe-systems-control-active")
  val SystemsControlRestart: Css       = Css("observe-systems-control-restart")
  val SystemsControlActions: Css       = Css("observe-systems-control-actions")
  val SystemsControlWarning: Css       = Css("observe-systems-control-warning")
  val RestartPending: Css              = Css("observe-restart-pending")

  val ObsHeader: Css            = Css("observe-obs-header")
  val ObsSummary: Css           = Css("observe-obs-summary")
  val ObsSummaryTitle: Css      = Css("observe-obs-summary-title")
  val ObsSummaryTitleText: Css  = Css("observe-obs-summary-title-text")
  val ObsSummaryTitleRef: Css   = Css("observe-obs-summary-title-ref")
  val ObsSummaryDetails: Css    = Css("observe-obs-summary-details")
  val ObsSummarySubsystems: Css = Css("observe-obs-summary-subsystems")
  val SubsystemToggle: Css      = Css("observe-subsystem-toggle")
  val SubsystemPill: Css        = Css("observe-subsystem-pill")
  val SubsystemModeTag: Css     = Css("observe-subsystem-mode-tag")
  val ObsSummaryButton: Css     = Css("observe-obs-summary-button")
  val ObsLoadSection: Css       = Css("observe-obs-load-section")

  val LogTable: Css          = Css("observe-log-table")
  val LogWarningRow: Css     = Css("observe-log-warning-row")
  val LogErrorRow: Css       = Css("observe-log-error-row")
  val LogHeaderRow: Css      = Css("observe-log-header-row")
  val LogTimezoneSwitch: Css = Css("observe-log-timezone-switch")

  val MainBodyLogWrapper: Css = Css("observe-main-body-log-wrapper")
  val MainBodyContent: Css    = Css("observe-main-body-content")

  val LogHeaderControls: Css = Css("observe-log-header-controls")
  val LogAreaContent: Css    = Css("observe-log-area-content")

  val ExternalLink: Css = Css("observe-external-link")

  val Popup: Css = Css("observe-popup")

  object Prime:
    val EmptyProgressBar: Css      = Css("p-progressbar p-component")
    val EmptyProgressBarLabel: Css = Css("p-progressbar-label")
