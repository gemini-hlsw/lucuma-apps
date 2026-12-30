// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.Eval
import cats.data.NonEmptyList
import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.api.Refined
import eu.timepit.refined.types.numeric.PosInt
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.config.offsets.OffsetInput
import explore.config.offsets.OffsetsButton
import explore.config.offsets.SequenceOffsets
import explore.model.display.given
import explore.model.reusability.given
import io.circe.syntax.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.util.Effect
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.*
import lucuma.core.model.ExposureTimeMode
import lucuma.react.common.*
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.odb.input.*
import lucuma.ui.components.CopyControl
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.syntax.all.given

import scala.scalajs.LinkingInfo

/**
 * @param exposureTimeModes
 *   one per filter, for the number of exposures in the offsets plot
 * @param preImagingCheckbox
 *   whether pre-imaging is toggled by [[MosPreImagingCheckbox]] instead of the variant dropdown
 * @param presets
 *   shown before the offsets, for the modes with offset presets
 * @param defaultRandomShape
 *   the shape a new random offset generator starts with
 */
final case class ImagingVariantEditor(
  variant:            View[ImagingVariant],
  exposureTimeModes:  NonEmptyList[ExposureTimeMode],
  readonly:           Boolean,
  preImagingCheckbox: Boolean,
  presets:            VdomNode = EmptyVdom,
  defaultRandomShape: RandomOffsetShape = RandomOffsetShape.Square
) extends ReactFnProps(ImagingVariantEditor)

object ImagingVariantEditor
    extends ReactFnComponent[ImagingVariantEditor](props =>
      for
        // The expansion is too slow to run on each render when there are thousands of exposures.
        offsets <- useMemo((props.variant.get, props.exposureTimeModes.toList)): (variant, _) =>
                     val exposures: NonEmptyList[Option[PosInt]] =
                       props.exposureTimeModes
                         .map(ExposureTimeMode.timeAndCount.getOption(_).map(_.count))
                     (SequenceOffsets.fromVariant(variant, exposures),
                      exposures.exists(_.isEmpty),
                      Eval.later(SequenceOffsets.segmentsFromVariant(variant, exposures))
                     )
      yield
        val groupedView: Option[View[ImagingVariant.Grouped]]         =
          props.variant.zoom(ImagingVariant.grouped).toOptionView
        val interleavedView: Option[View[ImagingVariant.Interleaved]] =
          props.variant.zoom(ImagingVariant.interleaved).toOptionView

        // A click on a label is passed on to its dropdown, or to the button inside it.
        val noLabelActivation: TagMod = ^.onClick ==> (_.preventDefaultCB)

        val offsetsButton: VdomNode =
          <.span(noLabelActivation)(
            Option.when[VdomNode](LinkingInfo.developmentMode):
              CopyControl("", props.variant.get.toInput.asJson.spaces2, tooltips = false)
            ,
            OffsetsButton(
              offsets.value._1,
              Option.when(offsets.value._2):
                s"Filters in signal to noise mode are drawn with ${SequenceOffsets.NominalExposures} " +
                  "exposures. The real number comes from the ITC."
              ,
              segments = offsets.value._3
            )
          )

        val preImagingView: Option[View[ImagingVariant.PreImaging]] =
          props.variant
            .zoom(ImagingVariant.preImaging)
            .toOptionView
            .map:
              _.withOnMod(props.variant.set) // no extra work to do here.

        val isPreImaging: Boolean = props.variant.get.isPreImaging

        // Pre-imaging is only offered to leave it, never to enter it.
        val excludedVariants: Set[ImagingVariantType] =
          if isPreImaging then Set.empty else Set(ImagingVariantType.PreImaging)

        React.Fragment(
          Option.unless[VdomNode](props.preImagingCheckbox && isPreImaging):
            FormEnumDropdown[ImagingVariantType](
              id = "variant-type".refined,
              value = props.variant.get.variantType,
              exclude = excludedVariants,
              onChange = vt => props.variant.mod(_.toVariantType(vt)),
              label = React.Fragment(
                "Offset Variant",
                HelpIcon("configuration/imaging/variant-type.md".refined)
              ),
              clazz = LucumaPrimeStyles.FormField,
              disabled = props.readonly
            )
          ,
          groupedView.map[VdomNode]: grouped =>
            React.Fragment(
              FormEnumDropdownView(
                id = "wavelength-order".refined,
                value = grouped.zoom(ImagingVariant.Grouped.order),
                label = "Wavelength Order".some,
                clazz = LucumaPrimeStyles.FormField,
                disabled = props.readonly
              ),
              props.presets,
              ImagingPatternEditor(
                grouped.zoom(ImagingVariant.Grouped.pattern),
                grouped.zoom(ImagingVariant.Grouped.roundUp),
                grouped.zoom(ImagingVariant.Grouped.exposuresPerOffset).some,
                props.readonly,
                offsetsButton,
                offsets.value._3.some,
                props.defaultRandomShape
              )
            ),
          interleavedView.map[VdomNode]: interleaved =>
            React.Fragment(
              props.presets,
              ImagingPatternEditor(
                interleaved.zoom(ImagingVariant.Interleaved.pattern),
                interleaved.zoom(ImagingVariant.Interleaved.roundUp),
                interleaved.zoom(ImagingVariant.Interleaved.exposuresPerOffset).some,
                props.readonly,
                offsetsButton,
                offsets.value._3.some,
                props.defaultRandomShape
              )
            ),
          preImagingView.map[VdomNode]: preImaging =>
            React.Fragment(
              <.label(
                ExploreStyles.ImagingPreImagingOffsetsLabel,
                noLabelActivation,
                "Offsets",
                HelpIcon("configuration/imaging/offsets.md".refined),
                offsetsButton
              ),
              <.label(^.htmlFor := "preImaging-offset-1", "Offset 1:"),
              OffsetInput(
                id = "preImaging-offset-1".refined,
                offset = preImaging.zoom(ImagingVariant.PreImaging.offset1),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              <.label(^.htmlFor := "preImaging-offset-2", "Offset 2:"),
              OffsetInput(
                id = "preImaging-offset-2".refined,
                offset = preImaging.zoom(ImagingVariant.PreImaging.offset2),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              <.label(^.htmlFor := "preImaging-offset-3", "Offset 3:"),
              OffsetInput(
                id = "preImaging-offset-3".refined,
                offset = preImaging.zoom(ImagingVariant.PreImaging.offset3),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              <.label(^.htmlFor := "preImaging-offset-4", "Offset 4:"),
              OffsetInput(
                id = "preImaging-offset-4".refined,
                offset = preImaging.zoom(ImagingVariant.PreImaging.offset4),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              ImagingPatternEditor.exposuresPerOffsetInput(
                "preImaging-exposures-per-offset".refined,
                preImaging.zoom(ImagingVariant.PreImaging.exposuresPerOffset),
                props.readonly
              )
            )
        )
    )
