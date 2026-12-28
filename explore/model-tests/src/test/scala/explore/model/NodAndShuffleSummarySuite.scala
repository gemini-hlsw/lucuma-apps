// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import clue.data.Input
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GmosCustomSlitWidth
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.syntax.timespan.*
import lucuma.schemas.ObservationDB.Types.GmosNodAndShuffleConfigInput
import lucuma.schemas.ObservationDB.Types.ObservingModeInput
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.odb.input.*
import munit.FunSuite

class NodAndShuffleSummarySuite extends FunSuite:

  private val At: Wavelength = Wavelength.fromIntNanometers(500).get

  private val SignalToNoiseMode: ExposureTimeMode =
    ExposureTimeMode.SignalToNoiseMode(SignalToNoise.unsafeFromBigDecimalExact(BigDecimal(100)), At)

  private val TimeAndCountMode: ExposureTimeMode =
    ExposureTimeMode.TimeAndCountMode(960.secTimeSpan, PosInt.unsafeFrom(3), At)

  private val Summary: NodAndShuffleSummary =
    NodAndShuffleSummary(PosInt.unsafeFrom(8), 60.secTimeSpan)

  private def mos(
    nodAndShuffle: Option[NodAndShuffleSummary],
    etm:           ExposureTimeMode
  ): ObservingModeSummary =
    ObservingModeSummary.GmosNorthMos(
      GmosNorthGrating.R831_G5302,
      none,
      GmosCustomSlitWidth.CustomWidth_0_50,
      CentralWavelength(At),
      etm,
      nodAndShuffle
    )

  private def nodAndShuffleOf(summary: ObservingModeSummary): Input[GmosNodAndShuffleConfigInput] =
    ObservingModeInput.gmosNorthMos
      .andThen(ObservingModeInput.GmosNorthMos.value)
      .getOption(summary.toInput)
      .fold(Input.ignore)(_.nodAndShuffle)

  test("a mode that does not nod and shuffle turns the option off"):
    assertEquals(NodAndShuffleSummary.toInput(none, SignalToNoiseMode), Input.unassign)

  test("signal to noise: the cycles and the time per position are set"):
    val input: Option[GmosNodAndShuffleConfigInput] =
      NodAndShuffleSummary.toInput(Summary.some, SignalToNoiseMode).toOption
    assertEquals(input.flatMap(_.explicitShuffleCycles.toOption), PosInt.unsafeFrom(8).some)
    assertEquals(input.flatMap(_.explicitTimePerPosition.toOption), 60.secTimeSpan.toInput.some)

  // The step time and the cycles already give the time per position.
  test("time and count: the cycles are set and an explicit time per position is cleared"):
    val input: Option[GmosNodAndShuffleConfigInput] =
      NodAndShuffleSummary.toInput(Summary.some, TimeAndCountMode).toOption
    assertEquals(input.flatMap(_.explicitShuffleCycles.toOption), PosInt.unsafeFrom(8).some)
    assertEquals(input.map(_.explicitTimePerPosition), Input.unassign.some)

  test("everything else is left as it is"):
    val input: Option[GmosNodAndShuffleConfigInput] =
      NodAndShuffleSummary.toInput(Summary.some, SignalToNoiseMode).toOption
    assertEquals(input.map(_.explicitTelescopeConfigA), Input.ignore.some)
    assertEquals(input.map(_.explicitTelescopeConfigB), Input.ignore.some)
    assertEquals(input.map(_.explicitShuffleOffset), Input.ignore.some)
    assertEquals(input.map(_.explicitUseElectronicOffsetting), Input.ignore.some)

  test("choosing a mode that nods and shuffles turns the option on"):
    assert(nodAndShuffleOf(mos(Summary.some, SignalToNoiseMode)).toOption.isDefined)

  test("choosing a mode that does not turns it off"):
    assertEquals(nodAndShuffleOf(mos(none, SignalToNoiseMode)), Input.unassign)
