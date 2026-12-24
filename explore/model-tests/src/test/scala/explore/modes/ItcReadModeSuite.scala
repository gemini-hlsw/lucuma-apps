// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.modes

import cats.syntax.all.*
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsFpuSlit
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.GnirsReadMode
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.refined.*
import lucuma.schemas.model.CentralWavelength
import munit.FunSuite

/** The read mode given to the ITC is the one the ODB gives it for the same configuration. */
final class ItcReadModeSuite extends FunSuite:

  private val At: Wavelength = Wavelength.fromIntNanometers(2200).get

  private def timeAndCount(time: TimeSpan): ExposureTimeMode =
    ExposureTimeMode.TimeAndCountMode(time, 1.refined, At)

  private val SignalToNoiseMode: ExposureTimeMode =
    ExposureTimeMode.SignalToNoiseMode(SignalToNoise.unsafeFromBigDecimalExact(100), At)

  private def gnirsImaging(
    exposureTimeMode: ExposureTimeMode,
    explicitReadMode: Option[GnirsReadMode]
  ): ItcInstrumentConfig.GnirsImaging =
    ItcInstrumentConfig.GnirsImaging(
      GnirsFilter.K,
      GnirsCamera.ShortBlue,
      exposureTimeMode,
      1.refined,
      none,
      explicitReadMode
    )

  private def gnirsSpectroscopy(
    exposureTimeMode: ExposureTimeMode,
    explicitReadMode: Option[GnirsReadMode]
  ): ItcInstrumentConfig.GnirsSpectroscopy =
    ItcInstrumentConfig.GnirsSpectroscopy(
      GnirsGrating.D32,
      GnirsFpu.Spectroscopy.Slit(GnirsFpuSlit.LongSlit_0_30),
      GnirsFilter.Order3,
      GnirsPrism.Mirror,
      GnirsCamera.ShortBlue,
      exposureTimeMode,
      InstrumentOverrides
        .GnirsSpectroscopy(CentralWavelength(At), 1.refined, explicitReadMode)
        .some,
      none
    )

  private def flamingos2Spectroscopy(
    exposureTimeMode: ExposureTimeMode,
    explicitReadMode: Option[Flamingos2ReadMode]
  ): ItcInstrumentConfig.Flamingos2Spectroscopy =
    ItcInstrumentConfig.Flamingos2Spectroscopy(
      Flamingos2Disperser.R1200JH,
      Flamingos2Filter.JH,
      Flamingos2Fpu.LongSlit2.some,
      explicitReadMode,
      exposureTimeMode
    )

  private def flamingos2Imaging(
    exposureTimeMode: ExposureTimeMode,
    explicitReadMode: Option[Flamingos2ReadMode]
  ): ItcInstrumentConfig.Flamingos2Imaging =
    ItcInstrumentConfig.Flamingos2Imaging(Flamingos2Filter.J, exposureTimeMode, explicitReadMode)

  test("GNIRS imaging with no explicit read mode stays on Bright for long exposures"):
    assertEquals(gnirsImaging(timeAndCount(500.msTimeSpan), none).readMode,
                 GnirsReadMode.VeryBright
    )
    assertEquals(gnirsImaging(timeAndCount(10.secTimeSpan), none).readMode, GnirsReadMode.Bright)
    assertEquals(gnirsImaging(timeAndCount(40.secTimeSpan), none).readMode, GnirsReadMode.Bright)
    assertEquals(gnirsImaging(timeAndCount(120.secTimeSpan), none).readMode, GnirsReadMode.Bright)

  test("GNIRS spectroscopy with no explicit read mode follows the exposure time"):
    assertEquals(
      gnirsSpectroscopy(timeAndCount(500.msTimeSpan), none).readMode,
      GnirsReadMode.VeryBright
    )
    assertEquals(gnirsSpectroscopy(timeAndCount(10.secTimeSpan), none).readMode,
                 GnirsReadMode.Bright
    )
    assertEquals(gnirsSpectroscopy(timeAndCount(40.secTimeSpan), none).readMode,
                 GnirsReadMode.Faint
    )
    assertEquals(
      gnirsSpectroscopy(timeAndCount(120.secTimeSpan), none).readMode,
      GnirsReadMode.VeryFaint
    )

  test("Flamingos 2 spectroscopy with no explicit read mode follows the exposure time"):
    assertEquals(
      flamingos2Spectroscopy(timeAndCount(10.secTimeSpan), none).readMode,
      Flamingos2ReadMode.Bright
    )
    assertEquals(
      flamingos2Spectroscopy(timeAndCount(30.secTimeSpan), none).readMode,
      Flamingos2ReadMode.Medium
    )
    assertEquals(
      flamingos2Spectroscopy(timeAndCount(90.secTimeSpan), none).readMode,
      Flamingos2ReadMode.Faint
    )

  test("Flamingos 2 imaging with no explicit read mode is always Bright"):
    assertEquals(
      flamingos2Imaging(timeAndCount(90.secTimeSpan), none).readMode,
      Flamingos2ReadMode.Bright
    )

  test("an explicit read mode is used in time and count mode"):
    val time: ExposureTimeMode = timeAndCount(30.secTimeSpan)
    assertEquals(
      gnirsImaging(time, GnirsReadMode.Faint.some).readMode,
      GnirsReadMode.Faint
    )
    assertEquals(
      gnirsSpectroscopy(time, GnirsReadMode.VeryFaint.some).readMode,
      GnirsReadMode.VeryFaint
    )
    assertEquals(
      flamingos2Spectroscopy(time, Flamingos2ReadMode.Faint.some).readMode,
      Flamingos2ReadMode.Faint
    )
    assertEquals(
      flamingos2Imaging(time, Flamingos2ReadMode.Faint.some).readMode,
      Flamingos2ReadMode.Faint
    )

  test("in signal to noise mode the explicit read mode is not used"):
    assertEquals(
      gnirsImaging(SignalToNoiseMode, GnirsReadMode.Faint.some).readMode,
      GnirsReadMode.Bright
    )
    assertEquals(
      flamingos2Imaging(SignalToNoiseMode, Flamingos2ReadMode.Faint.some).readMode,
      Flamingos2ReadMode.Bright
    )

  test("without its explicit read mode a configuration equals its modes table row"):
    val time: ExposureTimeMode = timeAndCount(30.secTimeSpan)
    assertEquals(
      gnirsImaging(time, GnirsReadMode.Faint.some).withoutExplicitReadMode,
      gnirsImaging(time, none)
    )
    assertEquals(
      gnirsSpectroscopy(time, GnirsReadMode.Faint.some).withoutExplicitReadMode,
      gnirsSpectroscopy(time, none)
    )
    assertEquals(
      flamingos2Spectroscopy(time, Flamingos2ReadMode.Faint.some).withoutExplicitReadMode,
      flamingos2Spectroscopy(time, none)
    )
    assertEquals(
      flamingos2Imaging(time, Flamingos2ReadMode.Faint.some).withoutExplicitReadMode,
      flamingos2Imaging(time, none)
    )
