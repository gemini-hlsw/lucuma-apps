// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sequence

import cats.syntax.all.*
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.SequenceType
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.arb.ArbStep.given
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.ghost.arb.ArbGhostDynamicConfig.given
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gmos.arb.ArbDynamicConfig.given
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.arb.ArbIgrins2DynamicConfig.given
import lucuma.react.table.ColumnId
import munit.FunSuite
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary

import java.util.UUID

final class SequenceRowSuite extends FunSuite:

  private def row[D](using Arbitrary[Step[D]]): SequenceRow[D] =
    SequenceRow.FutureStep(
      arbitrary[Step[D]].sample.get,
      Atom.Id.fromUuid(new UUID(0L, 1L)),
      none,
      none,
      none,
      SequenceType.Science
    )

  // The empty-column check reads every value of every row, for every instrument.
  test("GHOST and IGRINS-2 rows have no grating or filter, and do not throw"):
    List(row[GhostDynamicConfig], row[Igrins2DynamicConfig]).foreach: r =>
      assertEquals(r.gratingName, none)
      assertEquals(r.filterName, none)
    assertEquals(
      SequenceColumns.emptyColumns(
        List(row[GhostDynamicConfig], row[Igrins2DynamicConfig]),
        isNodAndShuffle = true
      ),
      Set(
        SequenceColumns.WavelengthColumnId,
        SequenceColumns.FPUColumnId,
        SequenceColumns.GratingColumnId,
        SequenceColumns.FilterColumnId
      )
    )

  test("the nod & shuffle columns show only for nod & shuffle sequences"):
    val nodAndShuffleColumns: Set[ColumnId] =
      Set(
        SequenceColumns.NodCyclesColumnId,
        SequenceColumns.NodBPColumnId,
        SequenceColumns.NodBQColumnId
      )
    assertEquals(SequenceColumns.emptyColumns(Nil, isNodAndShuffle = false), nodAndShuffleColumns)
    assertEquals(SequenceColumns.emptyColumns(Nil, isNodAndShuffle = true), Set.empty[ColumnId])

  private def gmosRow(
    stepConfig:   StepConfig,
    observeClass: ObserveClass
  ): SequenceRow[gmos.DynamicConfig.GmosNorth] =
    SequenceRow.FutureStep(
      arbitrary[Step[gmos.DynamicConfig.GmosNorth]].sample.get
        .copy(stepConfig = stepConfig, observeClass = observeClass),
      Atom.Id.fromUuid(new UUID(0L, 1L)),
      none,
      none,
      none,
      SequenceType.Science
    )

  test("science and dark steps nod and shuffle, acquisition steps do not"):
    assert(gmosRow(StepConfig.Science, ObserveClass.Science).nodsAndShuffles)
    assert(gmosRow(StepConfig.Dark, ObserveClass.NightCal).nodsAndShuffles)
    assert(!gmosRow(StepConfig.Science, ObserveClass.Acquisition).nodsAndShuffles)
    assert(!gmosRow(StepConfig.Bias, ObserveClass.DayCal).nodsAndShuffles)
