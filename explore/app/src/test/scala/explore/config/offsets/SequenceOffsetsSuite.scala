// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.numeric.Positive
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.syntax.int.*
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.imaging.Segment
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingPattern.SkyBracket
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.TelescopeConfigGenerator

class SequenceOffsetsSuite extends munit.FunSuite:
  private def offset(p: Int, q: Int): Offset = Offset(p.arcsec.p, q.arcsec.q)

  private def obj(p: Int, q: Int): TelescopeConfig =
    TelescopeConfig(offset(p, q), StepGuideState.Enabled, OffsetPurpose.Object)

  private def sky(p: Int, q: Int): TelescopeConfig =
    TelescopeConfig(offset(p, q), StepGuideState.Disabled, OffsetPurpose.Sky)

  private def ofScience(visits: Offset*): SequenceOffsets =
    SequenceOffsets(visits.toList.distinct, Nil, visits.toList)

  test("each position is given once, and the visits keep the returns"):
    val configs =
      List(sky(60, 0), obj(1, 1), obj(1, 1), obj(2, 2), sky(60, 0), sky(70, 0), obj(1, 1))
    assertEquals(
      SequenceOffsets.fromTelescopeConfigs(configs),
      SequenceOffsets(
        science = List(offset(1, 1), offset(2, 2)),
        sky = List(offset(60, 0), offset(70, 0)),
        visits = List(
          offset(60, 0),
          offset(1, 1),
          offset(2, 2),
          offset(60, 0),
          offset(70, 0),
          offset(1, 1)
        )
      )
    )

  test("a sequence at the base position has no offsets"):
    assert(!SequenceOffsets.fromTelescopeConfigs(List(obj(0, 0), obj(0, 0))).hasOffsets)
    assert(SequenceOffsets.fromTelescopeConfigs(List(obj(0, 0), sky(60, 0))).hasOffsets)

  test("pre-imaging visits its four offsets, with no sky"):
    val offsets = List(offset(0, 0), offset(5, 0), offset(5, 5), offset(0, 5))
    val variant =
      ImagingVariant.PreImaging(offsets(0), offsets(1), offsets(2), offsets(3), 1.refined)
    assertEquals(
      SequenceOffsets.fromVariant(variant, NonEmptyList.of(none)),
      // The 10 nominal exposures go around more than twice.
      ofScience((offsets ++ offsets ++ offsets.take(2))*).some
    )

  test("a sky bracket variant visits its object and sky positions"):
    val generator = (c: TelescopeConfig) =>
      TelescopeConfigGenerator.Enumerated(NonEmptyList.of(c, c.copy(offset = offset(9, 9)))).some
    val variant   = ImagingVariant.Interleaved(
      SkyBracket(generator(obj(1, 1)), 1.refined, generator(sky(60, 0))).toPattern,
      roundUp = false,
      exposuresPerOffset = 1.refined
    )
    val offsets   =
      SequenceOffsets.fromVariant(variant, NonEmptyList.of(2.refined[Positive].some, none)).get
    assertEquals(offsets.science, List(offset(1, 1), offset(9, 9)))
    assertEquals(offsets.sky, List(offset(60, 0)))
    assertEquals(offsets.all, List(offset(60, 0), offset(1, 1), offset(9, 9)))
    // The bracket ends on the sky.
    assertEquals(offsets.visits.lastOption, offset(60, 0).some)

  private def segment(idx: Int, purpose: OffsetPurpose, n: Int): Segment =
    Segment(idx, purpose, none, PosInt.unsafeFrom(n).some)

  test("each segment gives the positions it adds to the sequence"):
    val grid      =
      TelescopeConfigGenerator
        .FromOffsetGenerator:
          OffsetGenerator.FixedGrid(FixedGridShape.TwoByTwo, 10.arcsec, 10.arcsec)
        .some
    val away      = TelescopeConfigGenerator.Enumerated(NonEmptyList.of(sky(60, 0))).some
    // Two object segments, the first without offsets, and a sky segment between them.
    val variant   = ImagingVariant.Interleaved(
      ImagingPattern(
        List(none, away, grid),
        NonEmptyList.of(
          segment(0, OffsetPurpose.Object, 1),
          segment(1, OffsetPurpose.Sky, 1),
          segment(2, OffsetPurpose.Object, 2)
        )
      ),
      roundUp = false,
      exposuresPerOffset = 1.refined
    )
    val exposures = NonEmptyList.of(6.refined[Positive].some)
    val whole     = SequenceOffsets.fromVariant(variant, exposures).get
    val segments  = SequenceOffsets.segmentsFromVariant(variant, exposures).map(_.get)
    assertEquals(segments(0), ofScience(Offset.Zero))
    assertEquals(segments(1), SequenceOffsets(Nil, List(offset(60, 0)), List(offset(60, 0))))
    assertEquals(segments(2).science.length, 4)
    assert(!segments(2).science.contains(Offset.Zero))
    assertEquals((segments(0).science ++ segments(2).science).toSet, whole.science.toSet)
    assertEquals(segments(1).sky, whole.sky)

  test("a segment with more exposures per offset than the ODB allows is not expanded"):
    val huge    = segment(0, OffsetPurpose.Object, 2)
      .copy(exposuresPerOffset = PosInt.unsafeFrom(1073741824).some)
    val variant = ImagingVariant.Interleaved(
      ImagingPattern(List(none), NonEmptyList.one(huge)),
      roundUp = true,
      exposuresPerOffset = 1.refined
    )
    assertEquals(SequenceOffsets.fromVariant(variant, NonEmptyList.of(none)), none)

  test("segments that share a generator are not told apart"):
    val away    = TelescopeConfigGenerator.Enumerated(NonEmptyList.of(sky(60, 0), sky(70, 0))).some
    val variant = ImagingVariant.Interleaved(
      ImagingPattern(
        List(away, none),
        NonEmptyList.of(
          segment(0, OffsetPurpose.Sky, 1),
          segment(1, OffsetPurpose.Object, 1),
          segment(0, OffsetPurpose.Sky, 1)
        )
      ),
      roundUp = false,
      exposuresPerOffset = 1.refined
    )
    assertEquals(
      SequenceOffsets.segmentsFromVariant(variant, NonEmptyList.of(2.refined[Positive].some)),
      Nil
    )

  test("a sequence over the limit is not computed"):
    def interleaved(skyCount: NonNegInt): ImagingVariant                           =
      val sky60 = TelescopeConfigGenerator.Enumerated(NonEmptyList.of(sky(60, 0))).some
      ImagingVariant.Interleaved(
        SkyBracket(none, skyCount, sky60).toPattern,
        roundUp = false,
        exposuresPerOffset = 1.refined
      )
    def positions(skyCount: NonNegInt, exposures: PosInt): Option[SequenceOffsets] =
      SequenceOffsets.fromVariant(interleaved(skyCount), NonEmptyList.of(exposures.some))

    // 400 exposures, each with 12 sky positions before and after: 10000 positions.
    assert(positions(12.refined, 400.refined).isDefined)
    assertEquals(positions(12.refined, 401.refined), none)
    assertEquals(positions(NonNegInt.MaxValue, PosInt.MaxValue), none)

  test("a generator with a fixed count over the limit is not computed"):
    def positions(count: PosInt): Option[SequenceOffsets] =
      val random  = TelescopeConfigGenerator
        .FromOffsetGenerator(OffsetGenerator.Random(Angle.fromDoubleArcseconds(10)),
                             1L.some,
                             count.some
        )
        .some
      val variant = ImagingVariant.Interleaved(
        SkyBracket(random, 0.refined, none).toPattern,
        roundUp = false,
        exposuresPerOffset = 1.refined
      )
      SequenceOffsets.fromVariant(variant, NonEmptyList.of(1.refined[Positive].some))

    assert(positions(10.refined).isDefined)
    assertEquals(positions(PosInt.MaxValue), none)

  test("a pattern takes one position per step"):
    val positions = NonEmptyList.of(obj(1, 1), obj(2, 2), obj(3, 3))
    val pattern   =
      SkyBracket(TelescopeConfigGenerator.Enumerated(positions).some, 0.refined, none).toPattern
    assertEquals(
      SequenceOffsets.fromPattern(pattern, roundUp = false, 2.refined),
      ofScience(offset(1, 1), offset(2, 2)).some
    )
    assertEquals(
      SequenceOffsets.fromPattern(pattern, roundUp = false, 4.refined),
      ofScience(offset(1, 1), offset(2, 2), offset(3, 3), offset(1, 1)).some
    )
