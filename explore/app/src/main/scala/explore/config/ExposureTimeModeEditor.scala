// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.View
import crystal.react.hooks.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.enums.ExposureTimeModeType
import explore.model.enums.ExposureTimeModeType.modeType
import explore.model.enums.WavelengthUnits
import explore.model.reusability.given
import japgolly.scalajs.react.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScienceMode
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps

// See parameter comments on `ExposureTimeModeEditorOptional`
final case class ExposureTimeModeEditor(
  instrument:               Option[Instrument],
  exposureRules:            List[ExposureRule],
  wavelength:               Option[Wavelength],
  exposureTimeMode:         View[ExposureTimeMode],
  coadds:                   Option[View[PosInt]] = none,
  scienceMode:              ScienceMode,
  readonly:                 Boolean,
  units:                    WavelengthUnits,
  calibrationRole:          Option[CalibrationRole],
  idPrefix:                 NonEmptyString,
  forceCount:               Option[PosInt] = none,
  forceModeType:            Option[ExposureTimeModeType] = none,
  forGridRow:               Boolean = false,
  isCustomized:             Boolean = false,
  revertCustomization:      Callback = Callback.empty,
  allowRevertCustomization: Boolean = true,
  resetToDerived:           Option[Callback] = none,
  coaddsReadonly:           Boolean = false,
  timeNote:                 Option[String] = none
) extends ReactFnProps(ExposureTimeModeEditor)

object ExposureTimeModeEditor
    extends ReactFnComponent[ExposureTimeModeEditor](props =>
      for
        oEtm     <- useStateView(props.exposureTimeMode.get.some)
        modeType <- useStateView(props.exposureTimeMode.get.modeType)
        _        <- useEffectWithDeps(props.exposureTimeMode.get)(etm => oEtm.set(etm.some))
      yield
        // ExposureTimeModeEditorOptional only ever sets the value, it never updates to None
        val oEtmWithOnMod = oEtm.withOnMod(_.foldMap(props.exposureTimeMode.set))
        ExposureTimeModeEditorOptional(
          props.instrument,
          props.exposureRules,
          props.wavelength,
          oEtmWithOnMod,
          modeType,
          props.coadds,
          props.scienceMode,
          props.readonly,
          props.units,
          props.calibrationRole,
          props.idPrefix,
          props.forceCount,
          props.forceModeType,
          props.forGridRow,
          props.isCustomized,
          props.revertCustomization,
          props.allowRevertCustomization,
          props.resetToDerived,
          props.coaddsReadonly,
          timeNote = props.timeNote
        )
    )
