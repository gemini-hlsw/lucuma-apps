// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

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
import explore.config.offsets.TelescopeConfigGeneratorType
import explore.model.display.given
import explore.model.reusability.given
import io.circe.syntax.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.util.Effect
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.*
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.imaging.Segment
import lucuma.react.common.*
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingPattern.SkyBracket
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.odb.input.*
import lucuma.ui.components.CopyControl
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.syntax.all.given

import scala.scalajs.LinkingInfo
import scala.util.Random

/**
 * @param exposureTimeModes
 *   one per filter, for the number of exposures in the offsets plot
 * @param preImagingCheckbox
 *   whether pre-imaging is toggled by [[MosPreImagingCheckbox]] instead of the variant dropdown
 */
final case class ImagingVariantEditor(
  variant:            View[ImagingVariant],
  exposureTimeModes:  NonEmptyList[ExposureTimeMode],
  readonly:           Boolean,
  preImagingCheckbox: Boolean
) extends ReactFnProps(ImagingVariantEditor)

object ImagingVariantEditor
    extends ReactFnComponent[ImagingVariantEditor](props =>
      // 53 bits, the most a JSON number keeps in the browser.
      for
        seeds   <- useMemo(())(_ => (Random.nextLong(1L << 53), Random.nextLong(1L << 53)))
        // The expansion is too slow to run on each render when there are thousands of exposures.
        offsets <- useMemo((props.variant.get, props.exposureTimeModes.toList)): (variant, _) =>
                     val exposures: NonEmptyList[Option[PosInt]] =
                       props.exposureTimeModes
                         .map(ExposureTimeMode.timeAndCount.getOption(_).map(_.count))
                     (SequenceOffsets.fromVariant(variant, exposures), exposures.exists(_.isEmpty))
      yield
        val (objectSeed, skySeed) = seeds.value

        val groupedView: Option[View[ImagingVariant.Grouped]]         =
          props.variant.zoom(ImagingVariant.grouped).toOptionView
        val interleavedView: Option[View[ImagingVariant.Interleaved]] =
          props.variant.zoom(ImagingVariant.interleaved).toOptionView

        val skyOffsetModifier: (SkyBracket, SkyBracket) => SkyBracket =
          (oldBracket, newBracket) =>
            val updated: SkyBracket =
              ImagingOffsetsEditor
                .skyOffsetModifier(SkyBracket.skyCount, SkyBracket.skyOffsets)(oldBracket,
                                                                               newBracket
                )
            // A client seed keeps the positions through edits, and both sky copies take the same.
            SkyBracket.skyOffsets
              .modify(_.map(_.seeded(skySeed)))
              .andThen(SkyBracket.offsets.modify(_.map(_.seeded(objectSeed))))(updated)

        def segmentSummary(pattern: ImagingPattern, segment: Segment): String =
          val purpose: String   = segment.purpose match
            case OffsetPurpose.Object => "Object"
            case OffsetPurpose.Sky    => "Sky"
          val count: String     = segment.count.fold("all")(n => s"× $n")
          val generator: String =
            TelescopeConfigGeneratorType
              .fromTelescopeConfigGenerator(
                pattern.generators.lift(segment.generatorIdx).flatten
              )
              .shortName
          val guiding: String   = segment.guiding.fold("guiding per offset"):
            case StepGuideState.Enabled  => "guided"
            case StepGuideState.Disabled => "not guided"
          s"$purpose $count · $generator (#${segment.generatorIdx}) · $guiding"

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
            )
          )

        def offsetsEditor(
          pattern:            View[ImagingPattern],
          roundUp:            View[Boolean],
          exposuresPerOffset: View[PosInt]
        ): VdomNode =
          React.Fragment(offsetsInputs(pattern, exposuresPerOffset), roundUpCheckbox(roundUp))

        def roundUpCheckbox(roundUp: View[Boolean]): VdomNode =
          <.div(ExploreStyles.ImagingPreImagingOffsetsLabel)(
            CheckboxView(
              id = "round-up".refined,
              value = roundUp,
              label = "Take extra exposures to complete the last position and repetition",
              disabled = props.readonly
            )
          )

        def offsetsInputs(
          pattern:            View[ImagingPattern],
          exposuresPerOffset: View[PosInt]
        ): VdomNode =
          pattern
            .zoom(ImagingPattern.skyBracket)
            .toOptionView
            .map(_.withModPatch(skyOffsetModifier))
            .fold[VdomNode](
              React.Fragment(
                <.label(
                  noLabelActivation,
                  "Offsets",
                  HelpIcon("configuration/imaging/offsets.md".refined),
                  offsetsButton
                ),
                <.div(
                  pattern.get.segments.toList
                    .map(s => <.div(segmentSummary(pattern.get, s)))
                    .toTagMod,
                  <.div("Custom offset pattern. It can be edited through the API.")
                ),
                ImagingOffsetsEditor.exposuresPerOffsetInput(
                  "exposures-per-offset".refined,
                  exposuresPerOffset,
                  props.readonly
                )
              )
            ): bracket =>
              ImagingOffsetsEditor(
                offsets = bracket.zoom(SkyBracket.offsets),
                skyCount = bracket.zoom(SkyBracket.skyCount),
                skyOffsets = bracket.zoom(SkyBracket.skyOffsets),
                exposuresPerOffset = exposuresPerOffset.some,
                readonly = props.readonly,
                labelExtra = offsetsButton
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
              offsetsEditor(
                grouped.zoom(ImagingVariant.Grouped.pattern),
                grouped.zoom(ImagingVariant.Grouped.roundUp),
                grouped.zoom(ImagingVariant.Grouped.exposuresPerOffset)
              )
            ),
          interleavedView.map[VdomNode]: interleaved =>
            offsetsEditor(
              interleaved.zoom(ImagingVariant.Interleaved.pattern),
              interleaved.zoom(ImagingVariant.Interleaved.roundUp),
              interleaved.zoom(ImagingVariant.Interleaved.exposuresPerOffset)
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
              ImagingOffsetsEditor.exposuresPerOffsetInput(
                "preImaging-exposures-per-offset".refined,
                preImaging.zoom(ImagingVariant.PreImaging.exposuresPerOffset),
                props.readonly
              )
            )
        )
    )
