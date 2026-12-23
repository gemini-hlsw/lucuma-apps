// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.syntax.all.*
import crystal.react.View
import explore.components.ui.ExploreStyles
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.ImagingOffsetPreset
import lucuma.core.geom.OffsetGenerator
import lucuma.core.model.sequence.imaging.Pattern
import lucuma.core.model.sequence.imaging.PatternGenerator
import lucuma.core.util.Enumerated
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.TelescopeConfigGenerator
import lucuma.ui.primereact.*

/** The offset presets of an imaging mode, for the variants that have an offset pattern. */
object ImagingOffsetPresets:

  /** The preset the variant's pattern matches, `None` for a custom one. */
  def active[P <: ImagingOffsetPreset: Enumerated](variant: ImagingVariant): Option[P] =
    ImagingVariant.patternAndRoundUp
      .getOption(variant)
      .flatMap((pattern, _) => SequenceOffsets.toPattern(pattern))
      .flatMap(ImagingOffsetPreset.matching[P](_))

  /** Presets are meant to complete their last repetition, so applying one turns on round-up. */
  def select(preset: ImagingOffsetPreset): ImagingVariant => ImagingVariant =
    ImagingVariant.patternAndRoundUp.replace((toImagingPattern(preset.pattern), true))

  private val reset: ImagingVariant => ImagingVariant =
    ImagingVariant.patternAndRoundUp.replace((ImagingPattern.Default, false))

  // Seeds and guide states are written as the ODB returns them.
  private def toImagingPattern(p: Pattern): ImagingPattern =
    val generators: List[Option[TelescopeConfigGenerator]] = p.generators.toList.map:
      case PatternGenerator.NoOffsets            => none
      case PatternGenerator.Enumerated(values)   => TelescopeConfigGenerator.Enumerated(values).some
      case PatternGenerator.Computed(g, seed, n) =>
        val seedOpt: Option[Long] = g match
          case _: (OffsetGenerator.Random | OffsetGenerator.Spiral) => seed.some
          case _                                                    => none
        TelescopeConfigGenerator.FromOffsetGenerator(g, seedOpt, n).some
    ImagingPattern(
      generators,
      p.segments.map: s =>
        generators.lift(s.generatorIdx).flatten match
          case Some(_: TelescopeConfigGenerator.Enumerated) => s
          case _                                            => s.copy(guiding = s.guideState.some)
    )

  def apply[P <: ImagingOffsetPreset: Enumerated](
    variant:  View[ImagingVariant],
    readonly: Boolean
  ): VdomNode =
    ImagingVariant.patternAndRoundUp
      .getOption(variant.get)
      .map[VdomNode]: (pattern, _) =>
        <.div(
          LucumaPrimeStyles.FormColumnCompact,
          ExploreStyles.SlitTelescopeConfigEditor,
          ExploreStyles.SlitTelescopeConfigEditorInline
        )(
          OffsetPresetsHeader[P](
            id = "imaging-offset-preset".refined,
            helpId = "configuration/imaging/offsets.md".refined,
            presets = Enumerated[P].all,
            label = _.description,
            activePreset = active[P](variant.get),
            onSelect = _.map(p => variant.mod(select(p))).orEmpty,
            disabled = readonly,
            // The offsets editor only takes sky brackets: reverting is the way back to it.
            showRevert = !readonly && ImagingPattern.skyBracket.getOption(pattern).isEmpty,
            onRevert = variant.mod(reset),
            title = "Offset Preset"
          )
        )
