// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import munit.FunSuite

class GmosNodAndShuffleOptionSuite extends FunSuite:

  private val Position: TelescopeConfigSpec =
    TelescopeConfigSpec(Offset.Zero, StepGuideState.Enabled, none)

  private val At: Wavelength = Wavelength.fromIntNanometers(500).get

  private def cycles(count: Int): PosInt = PosInt.unsafeFrom(count)

  private def seconds(count: Int): TimeSpan = TimeSpan.unsafeFromMicroseconds(count * 1_000_000L)

  // As the ODB returns it for a signal to noise mode: 7 cycles of 60 s.
  private val Default: GmosNodAndShuffleOption =
    GmosNodAndShuffleOption(
      defaultTelescopeConfigA = Position,
      explicitTelescopeConfigA = none,
      defaultTelescopeConfigB = Position,
      explicitTelescopeConfigB = none,
      defaultUseElectronicOffsetting = false,
      explicitUseElectronicOffsetting = none,
      defaultShuffleOffset = PosInt.unsafeFrom(1392),
      explicitShuffleOffset = none,
      defaultTimePerPosition = 60.secTimeSpan,
      explicitTimePerPosition = none,
      timePerPosition = 60.secTimeSpan,
      defaultShuffleCycles = cycles(7),
      explicitShuffleCycles = none
    )

  private def timeAndCount(time: TimeSpan, count: Int = 3): ExposureTimeMode =
    ExposureTimeMode.TimeAndCountMode(time, cycles(count), At)

  private val SignalToNoiseMode: ExposureTimeMode =
    ExposureTimeMode.SignalToNoiseMode(SignalToNoise.unsafeFromBigDecimalExact(BigDecimal(100)), At)

  private def assertTimes(
    option:   GmosNodAndShuffleOption,
    count:    Int,
    position: TimeSpan,
    step:     TimeSpan
  ): Unit =
    assertEquals(option.shuffleCycles, cycles(count))
    assertEquals(option.timePerPosition, position)
    assertEquals(option.stepTime, step)

  // What the ODB makes of the option for a time and count step of `time`.
  private def assertAsOdb(option: GmosNodAndShuffleOption, time: TimeSpan, clue: String): Unit =
    val resolved: GmosNodAndShuffleConfig.Resolved =
      GmosNodAndShuffleConfig.Default
        .copy(
          explicitTimePerPosition = option.explicitTimePerPosition,
          explicitShuffleCycles = option.explicitShuffleCycles
        )
        .resolve(
          GmosNodAndShufflePreset.LongSlitNodAlongSlitCompact,
          option.shuffleOffset,
          none,
          time.some
        )
        .fold(message => fail(message), identity)
    assertEquals(resolved.nodAndShuffle.shuffleCycles, option.shuffleCycles, clue)
    assertEquals(resolved.timePerPosition, option.timePerPosition, clue)
    assertEquals(resolved.stepTime, option.stepTime, clue)

  // A linked edit sets the step to the time the option comes to.
  private def assertAsOdb(option: GmosNodAndShuffleOption, clue: String): Unit =
    assertAsOdb(option, option.stepTime, clue)

  test("a new step time: cycles of about 60 s per position"):
    assertTimes(Default.forStepTime(600.secTimeSpan), 5, 60.secTimeSpan, 600.secTimeSpan)
    assertTimes(Default.forStepTime(1200.secTimeSpan), 10, 60.secTimeSpan, 1200.secTimeSpan)

  // 500 s / 120 s = 4.2, so 4 cycles of 62.5 s, which rounds to 62 s
  test("a new step time: the step is the closest that an even time per position allows"):
    assertTimes(Default.forStepTime(500.secTimeSpan), 4, 62.secTimeSpan, 496.secTimeSpan)

  test("a new step time: at least one cycle of two seconds"):
    assertTimes(Default.forStepTime(1.secTimeSpan), 1, 2.secTimeSpan, 4.secTimeSpan)

  test("a new step time: the cycles and the time per position go back to their defaults"):
    val edited: GmosNodAndShuffleOption =
      Default.copy(explicitTimePerPosition = 30.secTimeSpan.some,
                   explicitShuffleCycles = cycles(3).some
      )
    val linked: GmosNodAndShuffleOption = edited.forStepTime(600.secTimeSpan)
    assertEquals(linked.explicitTimePerPosition, none)
    assertEquals(linked.explicitShuffleCycles, none)
    assertTimes(linked, 5, 60.secTimeSpan, 600.secTimeSpan)

  test("a new step time: as the ODB resolves it"):
    (1 to 3000).foreach: step =>
      assertAsOdb(Default.forStepTime(seconds(step)), seconds(step), s"step of $step s")

  test("a new time per position: the cycles stay and the step follows"):
    val linked: GmosNodAndShuffleOption =
      Default.forStepTime(600.secTimeSpan).withLinkedTimePerPosition(30.secTimeSpan.some)
    assertEquals(linked.explicitTimePerPosition, 30.secTimeSpan.some)
    assertEquals(linked.explicitShuffleCycles, none)
    assertTimes(linked, 5, 30.secTimeSpan, 300.secTimeSpan)

  test("a new time per position: an even number of seconds"):
    val linked: GmosNodAndShuffleOption =
      Default.forStepTime(600.secTimeSpan).withLinkedTimePerPosition(45.secTimeSpan.some)
    assertEquals(linked.explicitTimePerPosition, 46.secTimeSpan.some)
    assertTimes(linked, 5, 46.secTimeSpan, 460.secTimeSpan)

  test("a time per position back to its default: the cycles stay"):
    val linked: GmosNodAndShuffleOption =
      Default
        .forStepTime(600.secTimeSpan)
        .withLinkedTimePerPosition(30.secTimeSpan.some)
        .withLinkedTimePerPosition(none)
    assertEquals(linked.explicitTimePerPosition, none)
    assertTimes(linked, 5, 60.secTimeSpan, 600.secTimeSpan)

  test("new cycles: the time per position stays and the step follows"):
    val linked: GmosNodAndShuffleOption =
      Default.forStepTime(600.secTimeSpan).withLinkedShuffleCycles(cycles(10).some)
    assertEquals(linked.explicitShuffleCycles, cycles(10).some)
    assertEquals(linked.explicitTimePerPosition, none)
    assertTimes(linked, 10, 60.secTimeSpan, 1200.secTimeSpan)

  test("cycles back to their default: the step stays"):
    val linked: GmosNodAndShuffleOption =
      Default
        .forStepTime(600.secTimeSpan)
        .withLinkedShuffleCycles(cycles(10).some)
        .withLinkedShuffleCycles(none)
    assertEquals(linked.explicitShuffleCycles, none)
    assertTimes(linked, 10, 60.secTimeSpan, 1200.secTimeSpan)

  test("linked edits: the ODB resolves the step they come to the same way"):
    val start: GmosNodAndShuffleOption = Default.forStepTime(600.secTimeSpan)
    for
      position <- 1 to 200
      count    <- 1 to 20
    do
      val time: Option[TimeSpan] = seconds(position).some
      assertAsOdb(start.withLinkedTimePerPosition(time), s"$position s per position")
      assertAsOdb(
        start.withLinkedShuffleCycles(cycles(count).some).withLinkedTimePerPosition(time),
        s"$count cycles, then $position s per position"
      )
      assertAsOdb(
        start.withLinkedTimePerPosition(time).withLinkedShuffleCycles(cycles(count).some),
        s"$position s per position, then $count cycles"
      )
      assertAsOdb(
        start
          .withLinkedTimePerPosition(time)
          .withLinkedShuffleCycles(cycles(count).some)
          .withLinkedShuffleCycles(none),
        s"$position s per position, then $count cycles and back"
      )

  test(
    "exposure time mode: a new time and count time sets the cycles and the time per position anew"
  ):
    val edited: GmosNodAndShuffleOption =
      Default.forStepTime(600.secTimeSpan).withLinkedShuffleCycles(cycles(10).some)
    val option: GmosNodAndShuffleOption =
      edited.withExposureTimeMode(timeAndCount(edited.stepTime), timeAndCount(500.secTimeSpan))
    assertEquals(option.explicitShuffleCycles, none)
    assertTimes(option, 4, 62.secTimeSpan, 496.secTimeSpan)

  test("exposure time mode: an edit of the count leaves nod & shuffle alone"):
    val edited: GmosNodAndShuffleOption =
      Default.forStepTime(600.secTimeSpan).withLinkedShuffleCycles(cycles(10).some)
    assertEquals(
      edited.withExposureTimeMode(timeAndCount(edited.stepTime),
                                  timeAndCount(edited.stepTime, count = 5)
      ),
      edited
    )

  test("exposure time mode: signal to noise leaves nod & shuffle alone"):
    assertEquals(Default.withExposureTimeMode(timeAndCount(600.secTimeSpan), SignalToNoiseMode),
                 Default
    )

  test("exposure time mode: turning time and count on keeps what was set"):
    val edited: GmosNodAndShuffleOption = Default.copy(explicitShuffleCycles = cycles(4).some)
    val option: GmosNodAndShuffleOption =
      edited.withExposureTimeMode(SignalToNoiseMode, timeAndCount(600.secTimeSpan))
    // 600 s / (2 positions x 4 cycles) = 75 s, which rounds to 76 s
    assertEquals(option.explicitShuffleCycles, cycles(4).some)
    assertTimes(option, 4, 76.secTimeSpan, 608.secTimeSpan)
    assertAsOdb(option, 600.secTimeSpan, "4 cycles in 600 s")

  private def position(
    p:       Int,
    q:       BigDecimal,
    guiding: StepGuideState,
    purpose: OffsetPurpose
  ): TelescopeConfigSpec =
    TelescopeConfigSpec(
      Offset(Offset.P(Angle.fromBigDecimalArcseconds(BigDecimal(p))),
             Offset.Q(Angle.fromBigDecimalArcseconds(q))
      ),
      guiding,
      purpose.some
    )

  private def onObject(q: BigDecimal): TelescopeConfigSpec =
    position(0, q, StepGuideState.Enabled, OffsetPurpose.Object)

  private val Sky: TelescopeConfigSpec =
    position(60, BigDecimal(60), StepGuideState.Disabled, OffsetPurpose.Sky)

  // As the ODB returns it for a micro shuffle mask of 4" slits: a nod of a quarter of the slit.
  private val MicroShuffleMask: GmosNodAndShuffleOption =
    Default.copy(defaultTelescopeConfigA = onObject(BigDecimal(-1)),
                 defaultTelescopeConfigB = onObject(BigDecimal(1))
    )

  // As the ODB returns it for a band shuffle mask: on the target, then to sky.
  private val BandShuffleMask: GmosNodAndShuffleOption =
    Default.copy(defaultTelescopeConfigA = onObject(BigDecimal(0)), defaultTelescopeConfigB = Sky)

  private val ForMos: NonEmptyList[GmosNodAndShufflePreset] = GmosNodAndShufflePreset.ForMos

  private def handEdited(option: GmosNodAndShuffleOption): GmosNodAndShuffleOption =
    option.copy(
      explicitTelescopeConfigA = onObject(BigDecimal(-3)).some,
      explicitTelescopeConfigB = onObject(BigDecimal(3)).some
    )

  test("MOS presets: the defaults of a micro shuffle mask are the micro shuffle preset"):
    assertEquals(MicroShuffleMask.preset(ForMos),
                 GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit.some
    )

  test("MOS presets: the defaults of a band shuffle mask are the nod to sky preset"):
    assertEquals(BandShuffleMask.preset(ForMos), GmosNodAndShufflePreset.MosNodToSky.some)

  test("MOS presets: micro shuffle on a micro shuffle mask leaves the positions to the ODB"):
    val option =
      handEdited(MicroShuffleMask).withPreset(GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit)
    assertEquals((option.explicitTelescopeConfigA, option.explicitTelescopeConfigB), (none, none))

  // lucuma-core has no micro shuffle positions for a mask of another design.
  test("MOS presets: a band shuffle mask does not offer micro shuffle"):
    assertEquals(ForMos.filter(BandShuffleMask.offers), List(GmosNodAndShufflePreset.MosNodToSky))
    assertEquals(
      BandShuffleMask.withPreset(GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit),
      BandShuffleMask
    )

  test("MOS presets: a micro shuffle mask offers both"):
    assertEquals(ForMos.filter(MicroShuffleMask.offers), ForMos.toList)

  test("MOS presets: hand-edited positions are no preset"):
    assertEquals(handEdited(BandShuffleMask).preset(ForMos), none)

  // The first MOS preset is micro shuffle, which is not what a band shuffle mask defaults to.
  test("default positions: back to nod to sky on a band shuffle mask"):
    val option = handEdited(BandShuffleMask).withDefaultPositions
    assertEquals((option.explicitTelescopeConfigA, option.explicitTelescopeConfigB), (none, none))
    assertEquals(option.preset(ForMos), GmosNodAndShufflePreset.MosNodToSky.some)

  test("default positions: back to the mask's nod on a micro shuffle mask"):
    val option = handEdited(MicroShuffleMask).withDefaultPositions
    assertEquals((option.telescopeConfigA, option.telescopeConfigB),
                 (onObject(BigDecimal(-1)), onObject(BigDecimal(1)))
    )
