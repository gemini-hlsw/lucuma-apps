// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.ui.ExploreStyles
import explore.itc.renderRequiredForITCIcon
import explore.model.TimeAndCountModeInfo
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.core.model.sequence.exposure.ExposureRules
import lucuma.core.util.TimeSpan
import lucuma.react.common.ReactFnProps
import lucuma.react.common.style.Css
import lucuma.react.primereact.Tooltip
import lucuma.react.primereact.TooltipOptions
import lucuma.refined.*
import lucuma.ui.input.*
import lucuma.ui.primereact.FormInputTextView
import lucuma.ui.primereact.clearable
import lucuma.ui.primereact.given
import lucuma.ui.syntax.all.given

import scala.scalajs.js.JSConverters.*

case class TimeAndCountFieldsEditor(
  instrument:      Option[Instrument],
  exposureRules:   List[ExposureRule],
  options:         View[TimeAndCountModeInfo],
  readonly:        Boolean,
  calibrationRole: Option[CalibrationRole],
  showCount:       Boolean,
  makeId:          NonEmptyString => NonEmptyString,
  labelClass:      Css,
  controlsWrapper: (VdomNode, Css) => VdomNode,
  enforceRules:    Boolean = true,
  timeNote:        Option[String] = none
) extends ReactFnProps[TimeAndCountFieldsEditor](TimeAndCountFieldsEditor.component)

object TimeAndCountFieldsEditor extends ConfigurationFormats:
  private type Props = TimeAndCountFieldsEditor

  protected val component =
    ScalaFnComponent[Props]: props =>
      val exposureTime = props.options.zoom(TimeAndCountModeInfo.time)
      val count        = props.options.zoom(TimeAndCountModeInfo.count)

      // GMOS and Flamingos 2 expose for whole seconds; the others accept fractions.
      val timeCodec: InputCodec[Option[TimeSpan]] =
        if props.enforceRules then
          props.instrument
            .collect { case Instrument.GmosSouth | Instrument.GmosNorth | Instrument.Flamingos2 =>
              inputCodecs.exposureTimeSeconds(props.exposureRules)
            }
            .getOrElse(inputCodecs.exposureTimeMilliseconds(props.exposureRules))
        else inputCodecs.exposureTimeMilliseconds(Nil)

      // A stored value, or one the codec lets through without `enforceRules`, can break a rule.
      // Reported as the ODB does: the errors, or the warnings when there are none.
      val timeProblems: List[String] =
        exposureTime.get.foldMap: t =>
          ExposureRules.check(props.exposureRules, t, ObserveClass.Science).map(_.message)

      React.Fragment(
        props.controlsWrapper(
          FormInputTextView(
            id = props.makeId("ExposureTime".refined),
            value = exposureTime,
            label = "Exp. Time",
            labelClass = props.labelClass,
            groupClass =
              ExploreStyles.WarningInput.when_(exposureTime.get.isEmpty || timeProblems.nonEmpty),
            codec = timeCodec,
            // A rule the typed value breaks is reported under the field: an error in place of the
            // value, a warning along with it.
            tooltip = timeProblems.headOption.as(timeProblems.mkString("\n")).orUndefined,
            tooltipOptions = TooltipOptions(position = Tooltip.Position.Bottom),
            postAddons =
              exposureTime.get.fold(List(props.calibrationRole.renderRequiredForITCIcon))(_ => Nil),
            // Where the time that runs is not the one typed, it is said beside it.
            units = props.timeNote.fold("s")(note => s"s ($note)"),
            disabled = props.readonly
          ).clearable(^.autoComplete.off),
          ExploreStyles.ExposureTimeModeTime
        ),
        Option.when(props.showCount):
          props.controlsWrapper(
            FormInputTextView(
              id = props.makeId("ExposureCount".refined),
              value = count,
              label = "Number of Exp.",
              labelClass = props.labelClass,
              groupClass = ExploreStyles.WarningInput.when_(count.get.isEmpty),
              codec = inputCodecs.ExposureCount,
              postAddons =
                count.get.fold(List(props.calibrationRole.renderRequiredForITCIcon))(_ => Nil),
              units = "#",
              disabled = props.readonly
            ).clearable(^.autoComplete.off),
            ExploreStyles.ExposureTimeModeCount
          )
      )
