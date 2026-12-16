// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.syntax.all.*
import lucuma.core.util.TimeSpan

/**
 * The Altair guide parameters that a client can leave out, when they come from the magnitude of the
 * Altair guide star. The tables are the ones of TCC. TCC only offers some magnitudes, so the
 * magnitude is rounded to the closest one it offers, and limited to the ones it has.
 */
object AltairGuideDefaults {

  private val MinTtgsMagnitude = 10.0
  private val MaxTtgsMagnitude = 19.0

  /** The magnitude that STRAP is configured for, which has to be one of the 0.5 steps of TCC. */
  def ttgsMagnitude(guideStarMagnitude: Double): Double =
    (Math.round(guideStarMagnitude * 2) / 2.0).max(MinTtgsMagnitude).min(MaxTtgsMagnitude)

  /** Exposure of STRAP, for a magnitude that is one of the 0.5 steps of TCC. */
  def ttgsExposure(ttgsMagnitude: Double): TimeSpan =
    ms(
      if (ttgsMagnitude >= 18.0) 50
      else if (ttgsMagnitude >= 17.5) 20
      else if (ttgsMagnitude >= 17.0) 10
      else if (ttgsMagnitude >= 16.0) 5
      else if (ttgsMagnitude >= 15.5) 2
      else 1
    )

  /** TCC sets the exposure of SFO to the one of STRAP when the magnitude of STRAP is chosen. */
  def sfoExposure(guideStarMagnitude: Double): TimeSpan =
    ttgsExposure(ttgsMagnitude(guideStarMagnitude))

  /** The exposure times of the Altair wavefront sensor that TCC offers, in ms. */
  val AoExposuresMs: List[Int] = List(1, 2, 5, 10, 20)

  /**
   * The exposure of the Altair wavefront sensor that TCC shows for a magnitude. Only the magnitudes
   * 11 to 15 have one, the others get the shortest, as in TCC.
   */
  def aoExposure(guideStarMagnitude: Double): TimeSpan =
    ms(
      if (guideStarMagnitude === 12.0) 2
      else if (guideStarMagnitude === 13.0) 5
      else if (guideStarMagnitude === 14.0) 10
      else if (guideStarMagnitude === 15.0) 20
      else 1
    )

  /**
   * The magnitude that TCC prepares the control matrix with before it closes the AO loop, for the
   * exposure of the Altair wavefront sensor. The ones that TCC does not offer get the lowest one.
   */
  def aoMagnitude(exposure: TimeSpan): Double =
    exposure.toMicroseconds match {
      case 2000L  => 12.0
      case 5000L  => 13.0
      case 10000L => 14.0
      case 20000L => 15.0
      case _      => 11.0
    }

  private def ms(v: Int): TimeSpan = TimeSpan.unsafeFromMicroseconds(v * 1000L)

}
