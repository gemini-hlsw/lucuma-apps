// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.Endo
import cats.Eval
import cats.effect.IO
import cats.syntax.all.*
import clue.data.Input
import clue.data.syntax.*
import crystal.react.*
import crystal.react.hooks.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import explore.common.Aligner
import explore.components.ui.ExploreStyles
import explore.config.offsets.OffsetsButton
import explore.config.offsets.SequenceOffsets
import explore.model.ScorpioBlockTimeline
import explore.model.enums.WavelengthUnits
import explore.model.inputCodecs
import explore.model.reusability.given
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.ExposureTimeMode
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.odb.input.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.given

import scala.util.chaining.*

final case class ScorpioImagingConfigPanel(
  calibrationRole: Option[CalibrationRole],
  observingMode:   Aligner[ObservingMode.ScorpioImaging, ScorpioImagingInput],
  revertConfig:    Option[IO[Unit]],
  sequenceChanged: Callback,
  permissions:     ConfigEditPermissions,
  units:           WavelengthUnits
) extends ReactFnProps(ScorpioImagingConfigPanel)

object ScorpioImagingConfigPanel
    extends ReactFnComponent[ScorpioImagingConfigPanel](props =>
      for
        editState <- useStateView(ConfigEditState.View)
        // The expansion is too slow to run on each render when there are many steps.
        offsets   <- useMemo(
                       (props.observingMode.get.pattern,
                        props.observingMode.get.roundUp,
                        props.observingMode.get.stepCount
                       )
                     ): (pattern, roundUp, steps) =>
                       (SequenceOffsets.fromPattern(pattern, roundUp, steps),
                        Eval.later(SequenceOffsets.segmentsFromPattern(pattern, roundUp, steps))
                       )
      yield
        val readonly: Boolean = !props.permissions.isFullEdit

        val stepCountView: View[PosInt] = props.observingMode
          .zoom(ObservingMode.ScorpioImaging.stepCount, ScorpioImagingInput.stepCount.modify)
          .view(_.assign)

        val grView: View[ExposureTimeMode] = props.observingMode
          .zoom(
            ObservingMode.ScorpioImaging.gr,
            (f: Endo[Input[ExposureTimeModeInput]]) =>
              (in: ScorpioImagingInput) => f(in.g).pipe(etm => in.copy(g = etm, r = etm))
          )
          .view(_.toInput.assign)

        val izView: View[ExposureTimeMode] = props.observingMode
          .zoom(
            ObservingMode.ScorpioImaging.iz,
            (f: Endo[Input[ExposureTimeModeInput]]) =>
              (in: ScorpioImagingInput) => f(in.i).pipe(etm => in.copy(i = etm, z = etm))
          )
          .view(_.toInput.assign)

        val patternView: View[ImagingPattern] = props.observingMode
          .zoom(ObservingMode.ScorpioImaging.pattern, ScorpioImagingInput.pattern.modify)
          .view(_.toInput.assign)

        val roundUpView: View[Boolean] = props.observingMode
          .zoom(ObservingMode.ScorpioImaging.roundUp, ScorpioImagingInput.roundUp.modify)
          .view(_.assign)

        React.Fragment(
          <.div(ExploreStyles.ScorpioUpperGrid)(
            <.div(ExploreStyles.ScorpioExposureColumn)(
              <.div(LucumaPrimeStyles.FormColumnCompact)(
                FormInputTextView(
                  id = "scorpio-imaging-steps".refined,
                  value = stepCountView,
                  label = "Steps",
                  codec = inputCodecs.PositiveInt,
                  units = "#",
                  disabled = readonly
                )(^.autoComplete.off)
              ),
              ScorpioChannelsEditor(
                gr = grView,
                iz = izView,
                readonly = !props.permissions.canEditScienceEtm,
                units = props.units,
                calibrationRole = props.calibrationRole
              )
            ),
            <.div(LucumaPrimeStyles.FormColumnCompact)(
              ImagingPatternEditor(
                pattern = patternView,
                roundUp = roundUpView,
                exposuresPerOffset = none,
                readonly = readonly,
                // A click on the label would otherwise reach the button.
                labelExtra = <.span(^.onClick ==> (_.preventDefaultCB))(
                  OffsetsButton(offsets.value._1, none, offsets.value._2)
                ),
                segmentOffsets = offsets.value._2.some
              )
            )
          ),
          ScorpioBlockTimeline
            .fromMode(props.observingMode.get)
            .map[VdomNode](ScorpioBlockTimelineChart(_, none)),
          <.div(ExploreStyles.ScorpioLowerGrid)(
            AdvancedConfigButtons(
              editState = editState,
              isCustomized = false,
              revertConfig = props.revertConfig,
              revertCustomizations = Callback.empty,
              sequenceChanged = props.sequenceChanged,
              readonly = readonly,
              showAdvancedButton = false,
              showCustomizeButton = false
            )
          )
        )
    )
