// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import lucuma.core.enums.AltairMode
import lucuma.core.util.TimeSpan

/**
 * The tip/tilt guide star sensor (STRAP), which in the laser guide star modes receives the light of
 * the natural guide star. Using it includes closing its tip/tilt correction.
 *
 * @param magnitude
 *   magnitude of the tip/tilt guide star. TCC takes the exposure time, the gain and the flux mode
 *   of STRAP from it. If it is not defined, it is derived from the magnitude of the Altair guide
 *   star
 */
case class AltairTtgsGuideConfig(magnitude: Option[Double]) derives Eq

/**
 * The focus sensor (SFO), which in the laser guide star modes receives the light of the natural
 * guide star. Using it includes closing its focus correction.
 *
 * @param exposure
 *   exposure time of the focus sensor. If it is not defined, it is derived from the magnitude of
 *   the Altair guide star
 */
case class AltairSfoGuideConfig(exposure: Option[TimeSpan]) derives Eq

/**
 * The parameters of the Altair panel of TCC that depend on the Altair mode. The mode where the OI
 * is a source of tip/tilt and focus is not supported anymore, so it is not here.
 */
enum AltairGuideMode derives Eq {

  /**
   * Natural guide star: the star drives both the high order correction and the tip/tilt.
   *
   * @param oiBlend
   *   blend the OIWFS with Altair
   */
  case Ngs(oiBlend: Boolean)

  /**
   * Laser guide star: the laser drives the high order correction, and the natural guide star goes
   * to STRAP and SFO for tip/tilt and focus. Each sensor is used only if it is defined.
   */
  case Lgs(ttgs: Option[AltairTtgsGuideConfig], sfo: Option[AltairSfoGuideConfig])

  /**
   * Laser guide star, with PWFS1 as the source of tip/tilt and focus, so STRAP and SFO are not
   * used. The high order corrections can be enabled first, to check the flux in the sensors, and
   * the PWFS1 corrections later.
   *
   * @param p1TipTiltFocus
   *   use PWFS1 as the source of tip/tilt and focus
   */
  case LgsP1(p1TipTiltFocus: Boolean)

  /** The Altair mode that these parameters are for. */
  def altairMode: AltairMode = this match {
    case Ngs(_)    => AltairMode.Ngs
    case Lgs(_, _) => AltairMode.Lgs
    case LgsP1(_)  => AltairMode.LgsP1
  }

}

/**
 * The parameters that TCC sets in the Altair panel to guide with it.
 *
 * @param correct
 *   close the AO loop, that is, apply its corrections
 * @param mode
 *   the parameters that depend on the Altair mode
 * @param aoExposure
 *   exposure time of the Altair wavefront sensor, which is the AO control of the Altair panel of
 *   TCC. It is one of 1, 2, 5, 10 or 20 ms. TCC uses it only to choose the magnitude with which the
 *   control matrix is prepared before closing the AO loop. If it is not defined, it is derived from
 *   the magnitude of the Altair guide star
 */
case class AltairGuideConfig(
  correct:    Boolean,
  mode:       AltairGuideMode,
  aoExposure: Option[TimeSpan] = none
) derives Eq
