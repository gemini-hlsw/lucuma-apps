// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.Endo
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
import explore.model.ScorpioBlockTimeline
import explore.model.enums.WavelengthUnits
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.ExposureTimeMode
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.odb.input.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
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
      for editState <- useStateView(ConfigEditState.View)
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

        // Offsets, sky count and sky offsets go together so the sky offsets follow the count.
        val offsetsView: View[ObservingMode.ScorpioImaging] = props.observingMode
          .viewMod(m =>
            _.copy(
              offsets = m.offsets.map(_.toInput).orUnassign,
              skyCount = m.skyCount.assign,
              skyOffsets = m.skyOffsets.map(_.toInput).orUnassign
            )
          )
          .withModPatch(
            ImagingOffsetsEditor.skyOffsetModifier(
              ObservingMode.ScorpioImaging.skyCount,
              ObservingMode.ScorpioImaging.skyOffsets
            )
          )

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
              ImagingOffsetsEditor(
                offsets = offsetsView.zoom(ObservingMode.ScorpioImaging.offsets),
                skyCount = offsetsView.zoom(ObservingMode.ScorpioImaging.skyCount),
                skyOffsets = offsetsView.zoom(ObservingMode.ScorpioImaging.skyOffsets),
                exposuresPerOffset = none,
                readonly = readonly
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
