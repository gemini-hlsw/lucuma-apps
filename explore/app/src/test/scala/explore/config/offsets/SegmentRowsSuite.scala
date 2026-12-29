// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.Segment
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingPattern.SkyBracket
import lucuma.schemas.model.TelescopeConfigGenerator

class SegmentRowsSuite extends munit.FunSuite:
  private val grid: Option[TelescopeConfigGenerator] = TelescopeConfigGeneratorType.FixedGrid.init

  private val bracket: ImagingPattern = SkyBracket(grid, 2.refined, grid).toPattern

  private def rowsOf(p: ImagingPattern): SegmentRows.Rows =
    SegmentRows.rows.getOption(p).getOrElse(fail("no rows"))

  // Every pattern the edits produce has to be one core accepts.
  private def assertValid(rs: SegmentRows.Rows): Unit =
    assert(SequenceOffsets.toPattern(SegmentRows.rows.replace(rs)(bracket)).isDefined, rs)

  test("a sky bracket is three rows in segment order"):
    val rs = rowsOf(bracket)
    assertEquals(rs.map(_.purpose).toList,
                 List(OffsetPurpose.Sky, OffsetPurpose.Object, OffsetPurpose.Sky)
    )
    assertEquals(rs.map(_.count.map(_.value)).toList, List(2.some, none, 2.some))
    assertValid(rs)

  // The ODB ties a manual guide star to the bracket, so an edit taken back must give it again.
  test("a sky bracket edited and restored is the same bracket"):
    val rs     = rowsOf(bracket)
    val edited = rs.map(r => if r.isAll then r else r.copy(count = PosInt1.some))
    val back   = SegmentRows.rows.replace(rs)(SegmentRows.rows.replace(edited)(bracket))
    assertEquals(back, bracket)
    assertEquals(ImagingPattern.skyBracket.getOption(back).isDefined, true)

  test("a segment's exposures per offset survives the rows"):
    val rs =
      rowsOf(bracket).map(r => r.copy(exposuresPerOffset = PosInt1.some.filter(_ => !r.isAll)))
    val p  = SegmentRows.rows.replace(rs)(bracket)
    assertEquals(p.segments.map(_.exposuresPerOffset).toList,
                 List(PosInt1.some, none, PosInt1.some)
    )
    assertEquals(rowsOf(p), rs)
    assertEquals(ImagingPattern.skyBracket.getOption(p), none)

  private def positionGuiding(r: SegmentRow): List[StepGuideState] =
    r.generator
      .flatMap(TelescopeConfigGenerator.enumerated.getOption)
      .foldMap(_.values.toList.map(_.guiding))

  test("an explicit list follows the purpose of its row"):
    val rs  = SegmentRows.setType(1, TelescopeConfigGeneratorType.Explicit):
      rowsOf(bracket).map(SegmentRow.fixedCount.modify(identity))
    assertEquals(positionGuiding(rs.toList(1)), List(StepGuideState.Enabled))
    val sky = SegmentRows.setPurpose(1, OffsetPurpose.Sky):
      SegmentRows.setPurpose(0, OffsetPurpose.Object)(rs)
    assertEquals(sky.toList(1).purpose, OffsetPurpose.Sky)
    assertEquals(positionGuiding(sky.toList(1)), List(StepGuideState.Disabled))

  test("a pattern with a shared generator has no rows"):
    val shared = ImagingPattern(
      List(grid),
      NonEmptyList.of(
        Segment(0, OffsetPurpose.Object, none, PosInt1.some),
        Segment(0, OffsetPurpose.Sky, none, PosInt1.some)
      )
    )
    assertEquals(SegmentRows.rows.getOption(shared), none)

  test("the only object row is kept, and is the only one that may take all"):
    val rs = rowsOf(bracket)
    assert(!SegmentRows.canDelete(rs, 1))
    assert(SegmentRows.canDelete(rs, 0))
    assertEquals(SegmentRows.delete(1)(rs), rs)
    assert(!SegmentRows.canDuplicate(rs, 1))
    assertEquals(SegmentRows.duplicate(1)(rs), rs)
    // No other row may become object while one takes all.
    assertEquals(SegmentRows.setPurpose(0, OffsetPurpose.Object)(rs), rs)

  test("edits keep the pattern valid"):
    val rs      = rowsOf(bracket)
    val counted = rs.map(SegmentRow.fixedCount.modify(identity))
    List(
      SegmentRows.add(rs),
      SegmentRows.duplicate(0)(rs),
      SegmentRows.delete(0)(rs),
      SegmentRows.move(0, 1)(rs),
      SegmentRows.setType(1, TelescopeConfigGeneratorType.Explicit)(rs),
      SegmentRows.setType(0, TelescopeConfigGeneratorType.Random)(rs),
      SegmentRows.setPurpose(0, OffsetPurpose.Object)(counted),
      SegmentRows.setPurpose(1, OffsetPurpose.Sky)(
        SegmentRows.setPurpose(0, OffsetPurpose.Object)(counted)
      )
    ).foreach(assertValid)

  test("an explicit list drops the segment guide state, another type restores it"):
    val explicit = SegmentRows.setType(0, TelescopeConfigGeneratorType.Explicit)(rowsOf(bracket))
    assertEquals(explicit.head.guiding, none)
    // The first row is sky: its positions start unguided, as the segment was.
    val unguided = TelescopeConfig.Default.copy(guiding = StepGuideState.Disabled)
    assertEquals(
      explicit.head.generator,
      TelescopeConfigGenerator.Enumerated(NonEmptyList.one(unguided)).some
    )
    val back     = SegmentRows.setType(0, TelescopeConfigGeneratorType.Spiral)(explicit)
    assertEquals(back.head.guiding, StepGuideState.Disabled.some)

  test("an object row without offsets gets some when it becomes sky"):
    val two  = NonEmptyList.of(
      SegmentRow(none, OffsetPurpose.Object, PosInt1.some, StepGuideState.Enabled.some, none),
      SegmentRow(grid, OffsetPurpose.Object, PosInt1.some, StepGuideState.Enabled.some, none)
    )
    val head = SegmentRows.setPurpose(0, OffsetPurpose.Sky)(two).head
    assert(head.generator.isDefined)
    assertEquals(head.guiding, StepGuideState.Disabled.some)

  test("a duplicated row keeps its seed, a new random row gets one"):
    val random = SegmentRows.seeded(7L)(
      SegmentRows.setType(0, TelescopeConfigGeneratorType.Random)(rowsOf(bracket))
    )
    val copies = SegmentRows.seeded(9L)(SegmentRows.duplicate(0)(random))
    assertEquals(copies.toList(0).generator, copies.toList(1).generator)
    assertEquals(
      copies.head.generator,
      TelescopeConfigGeneratorType.Random.init.map(_.seeded(7L))
    )

  private def PosInt1 = SegmentRow.NewSky.count.get
