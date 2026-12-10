// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.data.NonEmptyList
import cats.data.NonEmptyMap
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import explore.model.ScorpioBlockTimeline.*
import lucuma.core.enums.ScorpioFilter
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.ObservingMode
import munit.FunSuite

class ScorpioBlockTimelineSuite extends FunSuite:
  private def seconds(s: Int): TimeSpan = TimeSpan.fromSecondsBounded(s.toDouble)

  private val readout: TimeSpan = seconds(20)
  private val write: TimeSpan   = seconds(10)

  private def exposures(time: Int, count: Int): Exposures =
    Exposures(seconds(time), PosInt.unsafeFrom(count))

  private def timeline(
    gr:        Exposures,
    iz:        Exposures,
    stepCount: Int = 4
  ): ScorpioBlockTimeline =
    ScorpioBlockTimeline(
      NonEmptyMap.of(
        ScorpioFilter.G -> gr,
        ScorpioFilter.R -> gr,
        ScorpioFilter.I -> iz,
        ScorpioFilter.Z -> iz
      ),
      PosInt.unsafeFrom(stepCount),
      readout,
      write
    )

  private def ends(t: ScorpioBlockTimeline, channel: ScorpioFilter, stepIndex: Int): TimeSpan =
    t.segments(channel).filter(_.stepIndex === stepIndex).last.end

  test("equal settings leave no idle time"):
    val t = timeline(exposures(300, 2), exposures(300, 2))
    // Each step is 2 x (300 + 20 + 10).
    assertEquals(t.steps.map(_.duration), NonEmptyList.of(660, 660, 660, 660).map(seconds))
    assertEquals(t.duration, seconds(2640))
    ScorpioFilter.visible.toList.foreach: channel =>
      t.steps.toList.foreach: step =>
        assertEquals(ends(t, channel, step.index), step.end)

  test("a faster pair ends early and the next step still starts aligned"):
    val t = timeline(exposures(300, 2), exposures(100, 1))
    assertEquals(t.duration, seconds(2640))
    assertEquals(ends(t, ScorpioFilter.G, 0), seconds(660))
    assertEquals(ends(t, ScorpioFilter.I, 0), seconds(130))
    ScorpioFilter.visible.toList.foreach: channel =>
      assertEquals(
        t.segments(channel)
          .filter(_.exposureIndex === 0)
          .filter(_.kind === SegmentKind.Science)
          .map(_.start),
        List(0, 660, 1320, 1980).map(seconds)
      )

  test("the slowest channel sets the step, whichever pair it is"):
    val t = timeline(exposures(100, 3), exposures(600, 1))
    // g/r: 3 x 130 = 390, i/z: 630.
    assertEquals(t.steps.head.duration, seconds(630))
    assertEquals(ends(t, ScorpioFilter.R, 0), seconds(390))

  test("every exposure is followed by its readout and write"):
    val t = timeline(exposures(300, 2), exposures(300, 2), stepCount = 1)
    assertEquals(
      t.segments(ScorpioFilter.G).map(s => (s.exposureIndex, s.kind, s.start, s.end)),
      List(
        (0, SegmentKind.Science, seconds(0), seconds(300)),
        (0, SegmentKind.Readout, seconds(300), seconds(320)),
        (0, SegmentKind.Write, seconds(320), seconds(330)),
        (1, SegmentKind.Science, seconds(330), seconds(630)),
        (1, SegmentKind.Readout, seconds(630), seconds(650)),
        (1, SegmentKind.Write, seconds(650), seconds(660))
      )
    )
    assertEquals(t.segments(ScorpioFilter.G).map(_.exposureCount.value).distinct, List(2))

  test("a step count of one is a one step block"):
    val t = timeline(exposures(60, 1), exposures(60, 1), stepCount = 1)
    assertEquals(t.steps.length, 1)
    assertEquals(t.duration, seconds(90))

  test("an imaging mode has one block per step, unknown unless every channel has time and count"):
    val at: Wavelength                     = Wavelength.fromIntNanometers(500).get
    val tc: ExposureTimeMode               =
      ExposureTimeMode.TimeAndCountMode(seconds(60), PosInt.unsafeFrom(2), at)
    val mode: ObservingMode.ScorpioImaging =
      ObservingMode.ScorpioImaging(
        PosInt.unsafeFrom(3),
        tc,
        tc,
        tc,
        tc,
        none,
        NonNegInt.unsafeFrom(0),
        none
      )
    assertEquals(ScorpioBlockTimeline.fromMode(mode).map(_.steps.length), 3.some)
    val sn: ExposureTimeMode               =
      ExposureTimeMode.SignalToNoiseMode(SignalToNoise.unsafeFromBigDecimalExact(10), at)
    assertEquals(ScorpioBlockTimeline.fromMode(mode.copy(z = sn)), none)

  test("the write time mirrors the ODB placeholder"):
    assertEquals(WriteTime, seconds(10))
