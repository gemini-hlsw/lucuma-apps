// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore

import cats.syntax.all.given
import explore.model.DismissedWarnings
import explore.model.enums.ObsValidationSeverity
import explore.model.enums.TargetType
import explore.model.formats.durationHMS
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.SchedulingMode
import lucuma.core.model.ObservationValidation
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.TimeSpan
import lucuma.ui.format.*
import lucuma.ui.syntax.render.*
import lucuma.ui.utils.Render

object render:
  given Render[TimingWindowRepeat] = Render.by:
    case TimingWindowRepeat(period, None)                     =>
      React.Fragment(
        "repeat ",
        <.b("forever"),
        " with a period of ",
        <.b(durationHMS.reverseGet(period))
      )
    case TimingWindowRepeat(period, Some(n)) if n.value === 1 =>
      React.Fragment(s"repeat ", <.b("once"), " after ", <.b(durationHMS.reverseGet(period)))
    case TimingWindowRepeat(period, Some(n))                  =>
      React.Fragment(
        "repeat ",
        <.b(n.value, " times"),
        " with a period of ",
        <.b(durationHMS.reverseGet(period))
      )

  // Timing window durations have a precision of one second, shown only when not zero.
  private def windowDuration(duration: TimeSpan): String =
    val d = duration.toDuration
    if d.toSecondsPart > 0 then DurationLongWithSecondsFormatter(d) else DurationLongFormatter(d)

  given Render[TimingWindowEnd.After] = Render.by:
    case TimingWindowEnd.After(duration, None)         =>
      React.Fragment("for ", <.b(windowDuration(duration)))
    case TimingWindowEnd.After(duration, Some(repeat)) =>
      React.Fragment(
        "for ",
        <.b(windowDuration(duration)),
        ", ",
        repeat.renderVdom
      )

  given Render[TargetType] = Render.by:
    case TargetType.Sidereal    => React.Fragment(Icons.Star, "Sidereal")
    case TargetType.Nonsidereal => React.Fragment(Icons.PlanetRinged, "Nonsidereal")

  def validationSeverityIcon(severity: ObsValidationSeverity): VdomNode =
    severity match
      case ObsValidationSeverity.Error            => Icons.ErrorIcon
      case ObsValidationSeverity.DismissedWarning => Icons.DismissedWarningIcon
      case ObsValidationSeverity.Warning          => Icons.MissingInfoIcon

  // One entry per validation: its code, flagged when dismissed, and then its messages.
  def validationsTooltip(
    validations: List[ObservationValidation],
    dismissed:   DismissedWarnings
  ): VdomNode =
    <.div(
      validations.toTagMod(using
        ov =>
          <.div(
            ov.code.name + ObsValidationSeverity.of(ov.code, dismissed).dismissedSuffix,
            <.ul(ov.messages.toList.toTagMod(using i => <.li(i)))
          )
      )
    )

  given Render[ObsValidationSeverity] = Render.by: severity =>
    React.Fragment(validationSeverityIcon(severity), " ", severity.fullLabel)

  // Empty when the scheduler is unconstrained, so that callers can omit the badge altogether.
  def schedulingModeBadge(schedulingMode: SchedulingMode): Option[VdomNode] =
    schedulingMode match
      case SchedulingMode.Unconstrained   => None
      case SchedulingMode.NoSplitting     =>
        Some(React.Fragment(Icons.DoNotSplitIcon, " No Splitting"))
      case SchedulingMode.Uninterruptible =>
        Some(React.Fragment(Icons.DoNotSplitIcon, " Uninterruptible"))
