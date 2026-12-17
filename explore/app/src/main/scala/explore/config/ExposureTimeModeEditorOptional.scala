// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.View
import crystal.react.hooks.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.CustomizedGroupAddon
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.SignalToNoiseModeInfo
import explore.model.TimeAndCountModeInfo
import explore.model.enums.ExposureTimeModeType
import explore.model.enums.ExposureTimeModeType.*
import explore.model.enums.WavelengthUnits
import explore.model.reusability.given
import japgolly.scalajs.react.*
import japgolly.scalajs.react.feature.ReactFragment
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScienceMode
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.react.common.ReactFnProps
import lucuma.react.common.style.Css
import lucuma.react.primereact.Button
import lucuma.refined.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.given

/**
 * @param exposureRules - The lucuma-core rules a typed exposure time is checked against; one it
 *    breaks is reported on the field and not set. See `ExposureTimeRules`.
 * @param idPrefix - Since we often have multiple exposure time editors on the page at one time, we add
 *    a prefix to the control ids.
 * @param forceCount - Forces the count for Time & Count to the provided value and does not display the
 *    count control. Used for acquisition customization where count is always 1.
 * @param forceModeType - Pins the exposure time mode to the given type and hides the mode
 *    selector. Used where the ODB accepts only one of the two modes, e.g. MOS acquisition. The
 *    customized addon lives on that selector, so it is hidden along with it.
 * @param forGridRow - Creates the controls suitable to laying them all out in a CSS Grid. Essentially,
 *    it wraps the Label/Input pairs in a `span` so there is only DOM element. The spans have a class
 *    so they can be assigned to a grid column via Css. It also adds the `HiddenLabel` class to the
 *    labels so they will be hidden from view while still being accessible to screen readers.
 * @param isCustomized - Shows the customized addon on the exposure mode dropdown, which reverts to
 *    the automatic value when clicked. The editor has no notion of a default, so the caller decides.
 *    Has no visible effect together with `forGridRow`, which hides the label the addon sits in.
 * @param revertCustomization - What the customized addon does when clicked. Only used when
 *    `isCustomized`.
 * @param allowRevertCustomization - Whether clicking the customized addon actually reverts. When
 *    false the addon still shows, but only to report that the value is customized.
 * @param resetToDerived - Shows a reset addon on the exposure mode dropdown that returns a telluric
 *    to its derived exposure time mode. Like the customized addon, it is hidden by `forGridRow`.
 * @param coaddsReadonly - Disables only the coadds control.
 * @param enforceRules - When false, a time that breaks `exposureRules` is set and only flagged on
 *    the field. Used by the requirements, where the rules are those of the selected configuration.
 * @param timeNote - Shown beside the Time & Count exposure time. Used where the exposure that runs
 *    is not the one typed, e.g. GMOS nod & shuffle, which rounds it.
 */
case class ExposureTimeModeEditorOptional(
  instrument:               Option[Instrument],
  exposureRules:            List[ExposureRule],
  wavelength:               Option[Wavelength],
  exposureTimeMode:         View[Option[ExposureTimeMode]],
  exposureTimeModeType:     View[ExposureTimeModeType],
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
  enforceRules:             Boolean = true,
  timeNote:                 Option[String] = none
) extends ReactFnProps[ExposureTimeModeEditorOptional](ExposureTimeModeEditorOptional.component)

object ExposureTimeModeEditorOptional:
  private type Props = ExposureTimeModeEditorOptional

  protected val component =
    ScalaFnComponent[Props]: props =>
      for
        signalToNoiseView <- useStateView(
                               props.exposureTimeMode.get
                                 .flatMap(SignalToNoiseModeInfo.fromModel)
                                 .getOrElse(SignalToNoiseModeInfo.default(props.scienceMode))
                             )
        timeAndCountView  <-
          useStateView(
            props.exposureTimeMode.get
              .flatMap(TimeAndCountModeInfo.fromModel)
              .getOrElse(TimeAndCountModeInfo.default(props.scienceMode, props.forceCount))
          )
        _                 <- useEffectWithDeps((props.exposureTimeMode.get, props.forceCount)): (exp, force) =>
                               // Exposure time mode updated upstream
                               exp
                                 .map: etm =>
                                   SignalToNoiseModeInfo.fromModel(etm).traverse(signalToNoiseView.set) *>
                                     TimeAndCountModeInfo.fromModel(etm).traverse(timeAndCountView.set) *>
                                     props.exposureTimeModeType.set(etm.modeType)
                                 .getOrElse:
                                   signalToNoiseView.set(SignalToNoiseModeInfo.default(props.scienceMode)) *>
                                     timeAndCountView.set(TimeAndCountModeInfo.default(props.scienceMode, force)) *>
                                     props.exposureTimeModeType.set(ExposureTimeModeType.SignalToNoise)
        _                 <- useEffectWithDeps(props.wavelength):
                               // Wavelength updated upstream, set `at` if empty
                               _.map: wv =>
                                 props.exposureTimeModeType.get match
                                   case ExposureTimeModeType.SignalToNoise =>
                                     signalToNoiseView.set(signalToNoiseView.get.withRequirementsWavelength(wv))
                                   case ExposureTimeModeType.TimeAndCount  =>
                                     timeAndCountView.set(timeAndCountView.get.withRequirementsWavelength(wv))
                               .getOrEmpty
      yield

        def makeId(base: NonEmptyString): NonEmptyString =
          NonEmptyString.unsafeFrom(s"${props.idPrefix}$base")

        def labelClass: Css = ExploreStyles.HiddenLabel.when_(props.forGridRow)

        // if it is for the grid row (ex. imaging filters grid), wrap everything in a span
        def controlsWrapper(node: VdomNode, clazz: Css): VdomNode =
          if props.forGridRow then <.span(node, clazz)
          else node

        val snModeView: View[SignalToNoiseModeInfo] = signalToNoiseView.withOnMod:
          case SignalToNoiseModeInfo(Some(value), Some(at)) =>
            props.exposureTimeMode.set(ExposureTimeMode.SignalToNoiseMode(value, at).some)
          case _                                            =>
            Callback.empty

        val tcModeView: View[TimeAndCountModeInfo] = timeAndCountView.withOnMod:
          case TimeAndCountModeInfo(Some(time), Some(count), Some(at)) =>
            props.exposureTimeMode.set(ExposureTimeMode.TimeAndCountMode(time, count, at).some)
          case _                                                       =>
            Callback.empty

        // A derived mode is always signal-to-noise, so there is no single control the
        // customization belongs to; the dropdown leads the group, so it carries the addon.
        val customizedAddon: VdomNode =
          if props.isCustomized then
            CustomizedGroupAddon(
              "automatic",
              props.revertCustomization,
              props.allowRevertCustomization
            )
          else EmptyVdom

        val resetAddon: VdomNode =
          props.resetToDerived.fold(EmptyVdom)(reset =>
            Button(
              icon = Icons.ArrowUTurnDownLeft,
              clazz = ExploreStyles.ResetToDerived,
              text = true,
              disabled = props.readonly,
              tooltip = "Reset to the value derived from the science observation",
              onClick = reset
            ).mini.compact
          )

        val modeSelector =
          FormEnumDropdownView(
            id = makeId("ExposureMode".refined),
            value = props.exposureTimeModeType,
            label = ReactFragment(
              "Exposure Mode",
              HelpIcon("configuration/exposure-mode.md".refined),
              customizedAddon,
              resetAddon
            ),
            labelClass = ExploreStyles.HiddenLabel.when_(props.forGridRow),
            onChangeE = (v, _) =>
              v match
                case Some(ExposureTimeModeType.SignalToNoise) =>
                  timeAndCountView.get match
                    case TimeAndCountModeInfo(_, _, Some(at)) =>
                      snModeView.mod:
                        case s @ SignalToNoiseModeInfo(_, None) => s.copy(at = Some(at))
                        case s                                  => s
                    case _                                    => Callback.empty
                case Some(ExposureTimeModeType.TimeAndCount)  =>
                  signalToNoiseView.get match
                    case SignalToNoiseModeInfo(_, Some(at)) =>
                      tcModeView.mod:
                        case s @ TimeAndCountModeInfo(_, _, None) => s.copy(at = Some(at))
                        case s                                    => s
                    case _                                  => Callback.empty
                case None                                     => Callback.empty
            ,
            disabled = props.readonly
          )

        val effectiveModeType =
          props.forceModeType.getOrElse(props.exposureTimeModeType.get)

        React.Fragment(
          if props.forceModeType.isEmpty then
            controlsWrapper(modeSelector, ExploreStyles.ExposureTimeModeMode)
          else EmptyVdom,
          if (effectiveModeType === ExposureTimeModeType.SignalToNoise)
            SignalToNoiseAtEditor(
              snModeView,
              props.scienceMode,
              props.readonly,
              props.units,
              props.calibrationRole,
              makeId,
              labelClass,
              controlsWrapper
            )
          else
            TimeAndCountEditor(
              props.instrument,
              props.exposureRules,
              tcModeView,
              props.coadds,
              props.scienceMode,
              props.readonly,
              props.units,
              props.calibrationRole,
              showCount = props.forceCount.isEmpty,
              makeId,
              labelClass,
              controlsWrapper,
              props.coaddsReadonly,
              props.enforceRules,
              props.timeNote
            )
        )
