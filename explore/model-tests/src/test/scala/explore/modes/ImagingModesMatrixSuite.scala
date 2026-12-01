// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.modes

import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.*
import lucuma.core.math.Angle
import munit.FunSuite

class ImagingModesMatrixSuite extends FunSuite:

  private val allFilters =
    List("u", "g", "r", "i", "z", "EO466", "EO562", "EO716", "EO832", "Halpha")

  private def row(config: ItcInstrumentConfig): ImagingModeRow =
    ImagingModeRow(none, config, ModeAO.NoAO, Angle.fromDoubleArcseconds(60.0), none, none)

  private def visitor(instrument: Instrument, site: Site): ImagingModeRow =
    row(
      ItcInstrumentConfig.GenericImaging(
        instrument,
        NonEmptyString.unsafeFrom(allFilters.mkString(",")),
        site,
        none
      )
    )

  private val alopeke = visitor(Instrument.Alopeke, Site.GN)
  private val zorro   = visitor(Instrument.Zorro, Site.GS)

  private val gmosBroad  = row(
    ItcInstrumentConfig.GmosNorthImaging(GmosNorthFilter.GPrime, ItcInstrumentConfig.PlaceholderEtm)
  )
  private val gmosNarrow = row(
    ItcInstrumentConfig.GmosNorthImaging(GmosNorthFilter.Ha, ItcInstrumentConfig.PlaceholderEtm)
  )

  private val matrix = ImagingModesMatrix(List(alopeke, zorro, gmosBroad, gmosNarrow))

  private def selected(filterTypes: FilterType*): List[ImagingModeRow] =
    matrix.filtered(none, filterTypes.toSet, none)

  test("all rows show when no filter width is selected"):
    assertEquals(selected(), matrix.matrix)

  test("Alopeke and Zorro show for narrow band"):
    assertEquals(selected(FilterType.NarrowBand), List(alopeke, zorro, gmosNarrow))

  test("Alopeke and Zorro show for broad band"):
    assertEquals(selected(FilterType.BroadBand), List(alopeke, zorro, gmosBroad))

  test("Alopeke and Zorro hide for combination only"):
    assertEquals(selected(FilterType.Combination), Nil)

  test("every Alopeke and Zorro filter has a known width"):
    assertEquals(
      allFilters.filterNot(ImagingModeRow.visitorFilterType.contains),
      Nil
    )

  test("visitor filter label lists only the selected widths"):
    assertEquals(alopeke.filterLabel(Set.empty), allFilters.mkString(","))
    assertEquals(alopeke.filterLabel(Set(FilterType.BroadBand)), "u,g,r,i,z")
    assertEquals(
      zorro.filterLabel(Set(FilterType.NarrowBand)),
      "EO466,EO562,EO716,EO832,Halpha"
    )
    assertEquals(
      zorro.filterLabel(Set(FilterType.NarrowBand, FilterType.BroadBand)),
      allFilters.mkString(",")
    )

  test("non visitor filter label ignores the selected widths"):
    assertEquals(gmosBroad.filterLabel(Set(FilterType.NarrowBand)), "g")
