// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import lucuma.core.util.TimeSpan
import munit.FunSuite

class AltairGuideDefaultsSuite extends FunSuite {

  private def ms(v: Int): TimeSpan = TimeSpan.unsafeFromMicroseconds(v * 1000L)

  test("The STRAP magnitude is a step of 0.5 between 10 and 19") {
    assertEquals(AltairGuideDefaults.ttgsMagnitude(15.2), 15.0)
    assertEquals(AltairGuideDefaults.ttgsMagnitude(15.3), 15.5)
    assertEquals(AltairGuideDefaults.ttgsMagnitude(5.0), 10.0)
    assertEquals(AltairGuideDefaults.ttgsMagnitude(22.0), 19.0)
  }

  test("The STRAP exposure follows the list of TCC") {
    val expected = List(
      19.0 -> 50,
      18.5 -> 50,
      18.0 -> 50,
      17.5 -> 20,
      17.0 -> 10,
      16.5 -> 5,
      16.0 -> 5,
      15.5 -> 2,
      15.0 -> 1,
      10.0 -> 1
    )
    expected.foreach((mag, e) => assertEquals(AltairGuideDefaults.ttgsExposure(mag), ms(e), mag))
  }

  test("The SFO exposure is the one of STRAP") {
    assertEquals(AltairGuideDefaults.sfoExposure(17.3), ms(20))
    assertEquals(AltairGuideDefaults.sfoExposure(12.0), ms(1))
  }

  test("The AO exposure and its magnitude follow the table of TCC") {
    List((11.0, 1), (12.0, 2), (13.0, 5), (14.0, 10), (15.0, 20)).foreach { (mag, e) =>
      assertEquals(AltairGuideDefaults.aoExposure(mag), ms(e), mag)
      assertEquals(AltairGuideDefaults.aoMagnitude(ms(e)), mag, e)
    }
  }

  test("The magnitudes and exposures that TCC does not have for the AO get the shortest") {
    List(5.0, 10.9, 11.5, 15.5, 20.0).foreach(m =>
      assertEquals(AltairGuideDefaults.aoExposure(m), ms(1), m)
    )
    assertEquals(AltairGuideDefaults.aoMagnitude(ms(3)), 11.0)
  }

}
