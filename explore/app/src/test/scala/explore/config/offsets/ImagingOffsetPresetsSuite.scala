// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.syntax.all.*
import lucuma.core.enums.Flamingos2ImagingOffsetPreset
import lucuma.core.enums.GnirsImagingOffsetPreset
import lucuma.core.enums.ImagingOffsetPreset
import lucuma.core.enums.WavelengthOrder
import lucuma.core.util.Enumerated
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.TelescopeConfigGenerator

class ImagingOffsetPresetsSuite extends munit.FunSuite:
  private val grouped: ImagingVariant =
    ImagingVariant.Grouped(WavelengthOrder.Decreasing, ImagingPattern.Default, false, 2.refined)

  private val interleaved: ImagingVariant =
    ImagingVariant.Interleaved(ImagingPattern.Default, false, 2.refined)

  private def checkSelected[P <: ImagingOffsetPreset: Enumerated]: Unit =
    for
      variant <- List(grouped, interleaved)
      preset  <- Enumerated[P].all
    do
      assertEquals(
        ImagingOffsetPresets.active[P](ImagingOffsetPresets.select(preset)(variant)),
        preset.some
      )

  test("a selected preset is the active one"):
    checkSelected[GnirsImagingOffsetPreset]
    checkSelected[Flamingos2ImagingOffsetPreset]

  test("the default pattern is not a preset"):
    assertEquals(ImagingOffsetPresets.active[GnirsImagingOffsetPreset](grouped), none)

  test("selecting a preset turns on round-up and keeps the other settings"):
    ImagingOffsetPresets.select(Flamingos2ImagingOffsetPreset.PointSource)(grouped) match
      case ImagingVariant.Grouped(order, _, roundUp, exposuresPerOffset) =>
        assertEquals(order, WavelengthOrder.Decreasing)
        assert(roundUp)
        assertEquals(exposuresPerOffset.value, 2)
      case v                                                             => fail(s"Unexpected variant $v")

  test("a preset is written as the ODB returns it: no grid seeds, explicit guide states"):
    val pattern = ImagingVariant.patternAndRoundUp
      .getOption(
        ImagingOffsetPresets.select(GnirsImagingOffsetPreset.ExtendedSourceKeyhole)(grouped)
      )
      .map(_._1)
      .getOrElse(fail("No pattern"))
    assert(pattern.segments.forall(_.guiding.isDefined))
    assert:
      pattern.generators.forall:
        case Some(TelescopeConfigGenerator.FromOffsetGenerator(_, seed, count)) =>
          seed.isEmpty && count.isEmpty
        case _                                                                  => false

  test("pre-imaging has no presets"):
    val preImaging: ImagingVariant = ImagingVariant.PreImaging.Default
    assertEquals(
      ImagingOffsetPresets.select(GnirsImagingOffsetPreset.StandardStar)(preImaging),
      preImaging
    )
