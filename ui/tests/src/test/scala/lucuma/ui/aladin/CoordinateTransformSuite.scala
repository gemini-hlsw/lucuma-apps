// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin

import lucuma.ui.aladin.facade.CoordinateTransform

class CoordinateTransformSuite extends munit.FunSuite:

  // Helper to check if two doubles are approximately equal
  def assertApproxEqual(actual: Double, expected: Double, tolerance: Double = 1e-6): Unit =
    val diff = Math.abs(actual - expected)
    assert(
      diff < tolerance,
      s"Expected $expected, got $actual (diff: $diff, tolerance: $tolerance)"
    )

  // Helper for round-trip testing
  def testRoundTrip(
    pOffset:   Double,
    qOffset:   Double,
    baseRa:    Double,
    baseDec:   Double,
    testName:  String,
    tolerance: Double = 100.0 // 100 microarcseconds = 0.0001 arcsec default
  ): Unit =
    test(s"Round-trip: $testName"):
      val (ra, dec) = CoordinateTransform.offsetToRaDec(pOffset, qOffset, baseRa, baseDec)
      val (p, q)    = CoordinateTransform.raDecToOffset(ra, dec, baseRa, baseDec)

      assertApproxEqual(p, pOffset, tolerance)
      assertApproxEqual(q, qOffset, tolerance)

  // Test zero offsets
  test("Zero offsets should return base coordinates"):
    val (ra, dec) = CoordinateTransform.offsetToRaDec(0.0, 0.0, 180.0, 45.0)
    assertApproxEqual(ra, 180.0)
    assertApproxEqual(dec, 45.0)

  test("Identical positions should give zero offsets"):
    val (p, q) = CoordinateTransform.raDecToOffset(180.0, 45.0, 180.0, 45.0)
    assertApproxEqual(p, 0.0)
    assertApproxEqual(q, 0.0)

  // Test at equator (Dec = 0)
  testRoundTrip(
    pOffset = 1000_000_000.0, // 1000 arcsec west
    qOffset = 1000_000_000.0, // 1000 arcsec north
    baseRa = 180.0,
    baseDec = 0.0,
    "Equator (Dec=0°) with 1000\" offsets"
  )

  testRoundTrip(
    pOffset = 100_000_000.0, // 100 arcsec west
    qOffset = 0.0,           // no north offset
    baseRa = 180.0,
    baseDec = 0.0,
    "Equator (Dec=0°) with pure P offset"
  )

  testRoundTrip(
    pOffset = 0.0,           // no west offset
    qOffset = 100_000_000.0, // 100 arcsec north
    baseRa = 180.0,
    baseDec = 0.0,
    "Equator (Dec=0°) with pure Q offset"
  )

  // Test at mid-latitude (Dec = 45)
  testRoundTrip(
    pOffset = 1000_000_000.0,
    qOffset = 1000_000_000.0,
    baseRa = 180.0,
    baseDec = 45.0,
    "Mid-latitude (Dec=45°) with 1000\" offsets"
  )

  testRoundTrip(
    pOffset = 500_000_000.0,
    qOffset = 500_000_000.0,
    baseRa = 90.0,
    baseDec = 45.0,
    "Mid-latitude (Dec=45°) with 500\" offsets at RA=90°"
  )

  // Test at high latitude (Dec = 75)
  testRoundTrip(
    pOffset = 500_000_000.0,
    qOffset = 500_000_000.0,
    baseRa = 180.0,
    baseDec = 75.0,
    "High latitude (Dec=75°) with 500\" offsets",
    tolerance = 1000.0 // Higher tolerance for high latitudes
  )

  testRoundTrip(
    pOffset = 100_000_000.0,
    qOffset = 100_000_000.0,
    baseRa = 180.0,
    baseDec = 75.0,
    "High latitude (Dec=75°) with 100\" offsets",
    tolerance = 500.0
  )

  // Test near pole (Dec = 85)
  testRoundTrip(
    pOffset = 100_000_000.0,
    qOffset = 100_000_000.0,
    baseRa = 180.0,
    baseDec = 85.0,
    "Near pole (Dec=85°) with 100\" offsets",
    tolerance = 1000.0
  )

  testRoundTrip(
    pOffset = 50_000_000.0,
    qOffset = 50_000_000.0,
    baseRa = 0.0,
    baseDec = 85.0,
    "Near pole (Dec=85°) with 50\" offsets at RA=0°",
    tolerance = 1000.0
  )

  // Test very near pole (Dec = 89)
  testRoundTrip(
    pOffset = 50_000_000.0,
    qOffset = 50_000_000.0,
    baseRa = 180.0,
    baseDec = 89.0,
    "Very near pole (Dec=89°) with 50\" offsets",
    tolerance = 5000.0
  )

  testRoundTrip(
    pOffset = 10_000_000.0,
    qOffset = 10_000_000.0,
    baseRa = 180.0,
    baseDec = 89.0,
    "Very near pole (Dec=89°) with 10\" offsets",
    tolerance = 2000.0
  )

  // Test at pole (Dec = 89.9)
  testRoundTrip(
    pOffset = 10_000_000.0,
    qOffset = 10_000_000.0,
    baseRa = 180.0,
    baseDec = 89.9,
    "Extreme pole (Dec=89.9°) with 10\" offsets",
    tolerance = 10000.0 // Very high tolerance near pole
  )

  // At the exact pole, north is along the base meridian and continues past the pole
  for
    dec <- List(90.0, -90.0)
    ra  <- List(0.0, 180.0, 360.0)
  do
    testRoundTrip(
      pOffset = 100_000_000.0,
      qOffset = 50_000_000.0,
      baseRa = ra,
      baseDec = dec,
      s"Exact pole (Dec=$dec°, RA=$ra°)",
      tolerance = 1.0
    )

  test("A P offset at the north pole moves a quarter turn in RA, not along the meridian"):
    val (ra, dec) = CoordinateTransform.offsetToRaDec(100_000_000.0, 0.0, 0.0, 90.0)
    assertApproxEqual(ra, 270.0)
    assertApproxEqual(dec, 90.0 - 100.0 / 3600.0)

  // Test small offsets (precision check)
  testRoundTrip(
    pOffset = 1_000_000.0, // 1 arcsec
    qOffset = 1_000_000.0,
    baseRa = 180.0,
    baseDec = 45.0,
    "Small offsets (1 arcsec) at mid-latitude",
    tolerance = 5.0        // Small tolerance for 1 arcsec offsets
  )

  testRoundTrip(
    pOffset = 100_000.0, // 0.1 arcsec
    qOffset = 100_000.0,
    baseRa = 180.0,
    baseDec = 45.0,
    "Tiny offsets (0.1 arcsec) at mid-latitude",
    tolerance = 30.0     // Looser tolerance for very small offsets
  )

  // Test large offsets
  testRoundTrip(
    pOffset = 5000_000_000.0, // 5000 arcsec
    qOffset = 5000_000_000.0,
    baseRa = 180.0,
    baseDec = 0.0,
    "Large offsets (5000\") at equator"
  )

  testRoundTrip(
    pOffset = 2000_000_000.0, // 2000 arcsec
    qOffset = 2000_000_000.0,
    baseRa = 180.0,
    baseDec = 30.0,
    "Large offsets (2000\") at Dec=30°"
  )

  // Test RA wraparound at 0/360 boundary
  test("RA wraparound near 0° should work correctly"):
    // Move 2 degrees west from RA=1° should wrap to ~359°
    val (ra1, dec1) = CoordinateTransform.offsetToRaDec(
      7_200_000_000.0, // 2 degrees = 7200 arcsec westward
      0.0,
      1.0,
      0.0
    )

    // Should wrap to ~359 degrees
    assert(ra1 > 358.0 && ra1 < 360.0, s"Expected RA near 359°, got $ra1")
    assertApproxEqual(dec1, 0.0, 0.01)

  test("RA wraparound from 359° should work correctly"):
    // Move 2 degrees east from RA=359° should wrap to ~1°
    val (ra2, dec2) = CoordinateTransform.offsetToRaDec(
      -7_200_000_000.0, // 2 degrees = 7200 arcsec eastward
      0.0,
      359.0,
      0.0
    )

    // Should wrap to ~1 degree
    assert(ra2 > 0.0 && ra2 < 2.0, s"Expected RA near 1°, got $ra2")
    assertApproxEqual(dec2, 0.0, 0.01)

  // Test negative offsets
  testRoundTrip(
    pOffset = -1000_000_000.0, // 1000 arcsec east
    qOffset = -1000_000_000.0, // 1000 arcsec south
    baseRa = 180.0,
    baseDec = 45.0,
    "Negative offsets (east/south)"
  )

  // Test asymmetric offsets
  testRoundTrip(
    pOffset = 1000_000_000.0,
    qOffset = 100_000_000.0,
    baseRa = 180.0,
    baseDec = 45.0,
    "Asymmetric offsets (P >> Q)"
  )

  testRoundTrip(
    pOffset = 100_000_000.0,
    qOffset = 1000_000_000.0,
    baseRa = 180.0,
    baseDec = 45.0,
    "Asymmetric offsets (Q >> P)"
  )

  // Test southern hemisphere
  testRoundTrip(
    pOffset = 500_000_000.0,
    qOffset = 500_000_000.0,
    baseRa = 180.0,
    baseDec = -45.0,
    "Southern hemisphere (Dec=-45°)"
  )

  testRoundTrip(
    pOffset = 100_000_000.0,
    qOffset = 100_000_000.0,
    baseRa = 180.0,
    baseDec = -85.0,
    "Near south pole (Dec=-85°)",
    tolerance = 1000.0 // Higher tolerance for high latitudes
  )

  // Test that Q offset increases declination
  test("Positive Q offset should increase declination"):
    val (_, dec) = CoordinateTransform.offsetToRaDec(
      0.0,
      1000_000_000.0, // 1000 arcsec north
      180.0,
      0.0
    )

    val expectedDec = 1000.0 / 3600.0 // Convert arcsec to degrees
    assertApproxEqual(dec, expectedDec, 0.001) // Tight tolerance at equator

  // Test that P offset decreases RA (westward)
  test("Positive P offset should decrease RA (westward)"):
    val (ra, _) = CoordinateTransform.offsetToRaDec(
      1000_000_000.0, // 1000 arcsec west
      0.0,
      180.0,
      0.0
    )

    val expectedRa = 180.0 - 1000.0 / 3600.0 // Convert arcsec to degrees
    assertApproxEqual(ra, expectedRa, 0.001) // Tight tolerance at equator

  // Test consistency between forward and reverse at multiple scales
  test("Consistency across multiple scales"):
    val scales  = List(1.0, 10.0, 100.0, 1000.0, 10000.0) // microarcseconds
    val baseRa  = 180.0
    val baseDec = 60.0

    scales.foreach: scale =>
      val pOffset = 100000.0 * scale
      val qOffset = 100000.0 * scale

      val (ra, dec) = CoordinateTransform.offsetToRaDec(pOffset, qOffset, baseRa, baseDec)
      val (p, q)    = CoordinateTransform.raDecToOffset(ra, dec, baseRa, baseDec)

      // Use scale-dependent tolerance with minimum of 50 microarcsec
      val tolerance = Math.max(50.0, scale * 100.0)
      assertApproxEqual(p, pOffset, tolerance)
      assertApproxEqual(q, qOffset, tolerance)
