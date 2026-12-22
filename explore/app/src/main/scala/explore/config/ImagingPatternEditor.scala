// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import crystal.react.View
import eu.timepit.refined.types.numeric.PosInt
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.config.offsets.TelescopeConfigGeneratorType
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.*
import lucuma.core.model.sequence.imaging.Segment
import lucuma.react.common.*
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingPattern.SkyBracket
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given

import scala.util.Random

/**
 * Edits an imaging offset pattern as a sky bracket, or summarizes it when it is a custom pattern.
 *
 * @param exposuresPerOffset
 *   `None` for modes where the exposures at each offset come from elsewhere
 * @param labelExtra
 *   shown after the offsets label, such as the offsets plot button
 */
final case class ImagingPatternEditor(
  pattern:            View[ImagingPattern],
  roundUp:            View[Boolean],
  exposuresPerOffset: Option[View[PosInt]],
  readonly:           Boolean,
  labelExtra:         VdomNode = EmptyVdom
) extends ReactFnProps(ImagingPatternEditor)

object ImagingPatternEditor
    extends ReactFnComponent[ImagingPatternEditor](props =>
      // 53 bits, the most a JSON number keeps in the browser.
      for seeds <- useMemo(())(_ => (Random.nextLong(1L << 53), Random.nextLong(1L << 53)))
      yield
        val (objectSeed, skySeed) = seeds.value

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

        val offsetsInputs: VdomNode =
          props.pattern
            .zoom(ImagingPattern.skyBracket)
            .toOptionView
            .map(_.withModPatch(skyOffsetModifier))
            .fold[VdomNode](
              React.Fragment(
                // A click on the label would otherwise reach the button in labelExtra.
                <.label(
                  ^.onClick ==> (_.preventDefaultCB),
                  "Offsets",
                  HelpIcon("configuration/imaging/offsets.md".refined),
                  props.labelExtra
                ),
                <.div(
                  props.pattern.get.segments.toList
                    .map(s => <.div(segmentSummary(props.pattern.get, s)))
                    .toTagMod,
                  <.div("Custom offset pattern. It can be edited through the API.")
                ),
                props.exposuresPerOffset.map[VdomNode]:
                  ImagingOffsetsEditor.exposuresPerOffsetInput(
                    "exposures-per-offset".refined,
                    _,
                    props.readonly
                  )
              )
            ): bracket =>
              ImagingOffsetsEditor(
                offsets = bracket.zoom(SkyBracket.offsets),
                skyCount = bracket.zoom(SkyBracket.skyCount),
                skyOffsets = bracket.zoom(SkyBracket.skyOffsets),
                exposuresPerOffset = props.exposuresPerOffset,
                readonly = props.readonly,
                labelExtra = props.labelExtra
              )

        React.Fragment(
          offsetsInputs,
          <.div(ExploreStyles.ImagingPreImagingOffsetsLabel)(
            CheckboxView(
              id = "round-up".refined,
              value = props.roundUp,
              label = "Take extra exposures to complete the last position and repetition",
              disabled = props.readonly
            )
          )
        )
    )
