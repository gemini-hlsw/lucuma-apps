// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import lucuma.core.math.Angle
import lucuma.core.math.Offset

/**
 * Coordinate transformation utilities for converting between P/Q offset coordinates and RA/Dec
 * celestial coordinates using proper spherical geometry.
 *
 * P/Q Coordinate System:
 *   - Origin: (baseRa, baseDec)
 *   - P axis: Increases to the WEST (negative RA direction)
 *   - Q axis: Increases to the NORTH (positive Dec direction)
 *   - Units: Microarcseconds (μas)
 *
 * RA/Dec Coordinate System:
 *   - Spherical celestial coordinates
 *   - RA: Right Ascension in degrees [0, 360)
 *   - Dec: Declination in degrees [-90, 90]
 *
 * Mathematical Approach: This implementation uses proper spherical trigonometry (great circle
 * formulas) to ensure accurate transformations at ALL declinations, including near the poles. It
 * follows the same approach as Aladin Lite's Circle rendering (Circle.js:237-245).
 */
object CoordinateTransform:

  private val MicroArcSecPerDegree = 3600.0 * 1000000.0
  private val MicroArcSecPerRadian = MicroArcSecPerDegree * 180.0 / Math.PI

  /**
   * Convert P/Q microarcsecond offsets to RA/Dec celestial coordinates using proper spherical
   * geometry.
   *
   * This function uses great circle formulas to compute the new position on the celestial sphere
   * given offsets in the P/Q plane. This approach is accurate at all declinations, including near
   * the poles.
   *
   * Mathematical Details:
   *   1. Convert P/Q offsets to angular distance and position angle
   *   1. Apply spherical trigonometry to compute new position:
   *      - sin(dec') = sin(dec₀)·cos(d) + cos(dec₀)·sin(d)·cos(θ)
   *      - ra' = ra₀ + atan2(sin(θ)·sin(d)·cos(dec₀), cos(d) - sin(dec₀)·sin(dec')) where d is
   *        angular distance, θ is position angle
   *
   * This matches the approach used in Aladin Lite's Circle.js (lines 237-245).
   *
   * @param microArcSecP
   *   P offset in microarcseconds (positive = west)
   * @param microArcSecQ
   *   Q offset in microarcseconds (positive = north)
   * @param baseRa
   *   Base RA in degrees (center of P/Q coordinate system)
   * @param baseDec
   *   Base Dec in degrees (center of P/Q coordinate system)
   * @return
   *   Tuple of (RA, Dec) in degrees
   *
   * @example
   *   {{{
   *   // 1000 arcseconds west and north from (180°, 45°)
   *   val (ra, dec) = offsetToRaDec(1000_000_000, 1000_000_000, 180.0, 45.0)
   *   }}}
   */
  def offsetToRaDec(
    microArcSecP: Double,
    microArcSecQ: Double,
    baseRa:       Double,
    baseDec:      Double
  ): (Double, Double) =
    // Convert microarcseconds to radians
    val offsetPRad = microArcSecP / MicroArcSecPerRadian
    val offsetQRad = microArcSecQ / MicroArcSecPerRadian

    // Compute angular distance and position angle
    // P is west (negative RA), Q is north (positive Dec)
    val angularDistance = Math.sqrt(offsetPRad * offsetPRad + offsetQRad * offsetQRad)

    if angularDistance == 0.0 then (baseRa, baseDec)
    else
      // Position angle: measured from north (Q axis) through east
      // atan2(-P, Q) gives angle from north, with P positive = west
      val positionAngle = Math.atan2(-offsetPRad, offsetQRad)

      val baseDecRad = Math.toRadians(baseDec)
      val baseRaRad  = Math.toRadians(baseRa)

      // Step along the sphere as a unit vector. The asin/atan2 form of the great circle
      // formulas divides rounding noise by cos(dec₀), which collapses shapes at the poles.
      val (sinDec0, cosDec0) = (Math.sin(baseDecRad), Math.cos(baseDecRad))
      val (sinRa0, cosRa0)   = (Math.sin(baseRaRad), Math.cos(baseRaRad))
      val (sinD, cosD)       = (Math.sin(angularDistance), Math.cos(angularDistance))
      val north              = sinD * Math.cos(positionAngle)
      val east               = sinD * Math.sin(positionAngle)

      val x = cosD * cosDec0 * cosRa0 - north * sinDec0 * cosRa0 - east * sinRa0
      val y = cosD * cosDec0 * sinRa0 - north * sinDec0 * sinRa0 + east * cosRa0
      val z = cosD * sinDec0 + north * cosDec0

      val newDecRad = Math.atan2(z, Math.hypot(x, y))
      val newRaRad  = Math.atan2(y, x)

      // Convert back to degrees and normalize RA to [0, 360)
      val newRa  = Math.toDegrees(newRaRad) % 360.0
      val newDec = Math.toDegrees(newDecRad)

      (if newRa < 0 then newRa + 360.0 else newRa, newDec)

  /**
   * Convert RA/Dec celestial coordinates to P/Q microarcsecond offsets using proper spherical
   * geometry.
   *
   * This is the inverse of offsetToRaDec, using spherical distance and position angle formulas to
   * compute the P/Q offsets from a given RA/Dec position.
   *
   * Mathematical Details:
   *   1. Compute angular distance using spherical law of cosines: cos(d) = sin(dec₀)·sin(dec) +
   *      cos(dec₀)·cos(dec)·cos(Δra)
   *   1. Compute position angle: θ = atan2(sin(Δra)·cos(dec), cos(dec₀)·sin(dec) -
   *      sin(dec₀)·cos(dec)·cos(Δra))
   *   1. Convert to P/Q offsets:
   *      - P = -d·sin(θ) (negative because P increases west)
   *      - Q = d·cos(θ) (positive because Q increases north)
   *
   * @param ra
   *   RA in degrees
   * @param dec
   *   Dec in degrees
   * @param baseRa
   *   Base RA in degrees (center of P/Q coordinate system)
   * @param baseDec
   *   Base Dec in degrees (center of P/Q coordinate system)
   * @return
   *   Tuple of (P, Q) offsets in microarcseconds
   *
   * @example
   *   {{{
   *   // Convert (179°, 45.5°) to offsets from base (180°, 45°)
   *   val (p, q) = raDecToOffset(179.0, 45.5, 180.0, 45.0)
   *   }}}
   */
  def raDecToOffset(
    ra:      Double,
    dec:     Double,
    baseRa:  Double,
    baseDec: Double
  ): (Double, Double) =
    val raRad      = Math.toRadians(ra)
    val decRad     = Math.toRadians(dec)
    val baseRaRad  = Math.toRadians(baseRa)
    val baseDecRad = Math.toRadians(baseDec)

    // Compute RA difference, handling wraparound
    val deltaRa = raRad - baseRaRad

    if deltaRa == 0.0 && dec == baseDec then (0.0, 0.0)
    else
      // Compute angular distance using spherical law of cosines
      // cos(d) = sin(dec₀)·sin(dec) + cos(dec₀)·cos(dec)·cos(Δra)
      val cosAngularDistance =
        Math.sin(baseDecRad) * Math.sin(decRad) +
          Math.cos(baseDecRad) * Math.cos(decRad) * Math.cos(deltaRa)

      // East and north components of the target as seen from the base
      val east  = Math.sin(deltaRa) * Math.cos(decRad)
      val north = Math.cos(baseDecRad) * Math.sin(decRad) -
        Math.sin(baseDecRad) * Math.cos(decRad) * Math.cos(deltaRa)

      // atan2 keeps the precision acos loses for small distances
      val angularDistance = Math.atan2(Math.hypot(east, north), cosAngularDistance)

      // Handle zero distance case (might occur due to rounding)
      if angularDistance == 0.0 then (0.0, 0.0)
      else
        val positionAngle = Math.atan2(east, north)

        // Convert to P/Q offsets
        // P increases to the west (negative RA direction), so negate the sine component
        // Q increases to the north (positive Dec direction)
        val offsetQRad = angularDistance * Math.cos(positionAngle)
        val offsetPRad = -angularDistance * Math.sin(positionAngle)

        (offsetPRad * MicroArcSecPerRadian, offsetQRad * MicroArcSecPerRadian)

  // The geometry engines flip p so it increases to the left; the functions above work in that
  // flipped space, so an Offset's p is negated on the way in and out.
  private def micros(a: Angle): Double = Angle.signedMicroarcseconds.get(a).toDouble

  /** RA/Dec in degrees of a shape vertex. */
  def offsetToRaDec(o: Offset, baseRa: Double, baseDec: Double): (Double, Double) =
    offsetToRaDec(-micros(o.p.toAngle), micros(o.q.toAngle), baseRa, baseDec)
