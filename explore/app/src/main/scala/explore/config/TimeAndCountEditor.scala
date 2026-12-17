// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.ui.ExploreStyles
import explore.itc.renderRequiredForITCIcon
import explore.model.Constants
import explore.model.TimeAndCountModeInfo
import explore.model.enums.WavelengthUnits
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScienceMode
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.react.common.ReactFnProps
import lucuma.react.common.style.Css
import lucuma.refined.*
import lucuma.ui.primereact.FormInputTextView
import lucuma.ui.primereact.clearable
import lucuma.ui.primereact.given
import lucuma.ui.syntax.all.given

case class TimeAndCountEditor(
  instrument:      Option[Instrument],
  exposureRules:   List[ExposureRule],
  options:         View[TimeAndCountModeInfo],
  coadds:          Option[View[PosInt]] = none,
  scienceMode:     ScienceMode,
  readonly:        Boolean,
  units:           WavelengthUnits,
  calibrationRole: Option[CalibrationRole],
  showCount:       Boolean,
  makeId:          NonEmptyString => NonEmptyString,
  labelClass:      Css,
  controlsWrapper: (VdomNode, Css) => VdomNode,
  coaddsReadonly:  Boolean = false,
  enforceRules:    Boolean = true,
  timeNote:        Option[String] = none
) extends ReactFnProps[TimeAndCountEditor](TimeAndCountEditor.component)

object TimeAndCountEditor extends ConfigurationFormats:
  private type Props = TimeAndCountEditor

  protected val component =
    ScalaFnComponent[Props]: props =>
      val signalToNoiseAt = props.options.zoom(TimeAndCountModeInfo.at)

      React.Fragment(
        TimeAndCountFieldsEditor(
          props.instrument,
          props.exposureRules,
          props.options,
          props.readonly,
          props.calibrationRole,
          props.showCount,
          props.makeId,
          props.labelClass,
          props.controlsWrapper,
          props.enforceRules,
          props.timeNote
        ),
        props.coadds.map: coaddsView =>
          props.controlsWrapper(
            FormInputTextView(
              id = props.makeId("Coadds".refined),
              value = coaddsView,
              label = "Coadds",
              labelClass = props.labelClass,
              codec = inputCodecs.PositiveInt,
              disabled = props.readonly || props.coaddsReadonly
            )(^.autoComplete.off),
            ExploreStyles.ExposureTimeModeCoadds
          ),
        Option.when(props.scienceMode === ScienceMode.Spectroscopy):
          props.controlsWrapper(
            FormInputTextView(
              id = props.makeId("SignalToNoiseAt".refined),
              label = Constants.SignalToNoiseAtLabel,
              labelClass = props.labelClass,
              groupClass = ExploreStyles.WarningInput.when_(signalToNoiseAt.get.isEmpty),
              postAddons = signalToNoiseAt.get.fold(
                List(props.calibrationRole.renderRequiredForITCIcon)
              )(_ => Nil),
              value = signalToNoiseAt,
              units = props.units.symbol,
              codec = inputCodecs.wavelengthOptional(props.units),
              disabled = props.readonly
            ).clearable(^.autoComplete.off),
            ExploreStyles.ExposureTimeModeSignalToNoiseAt
          )
      )
