// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.model

import cats.Eq
import cats.derived.*

/**
 * State of Altair that TCC shows in its guide picture and in its Altair panel.
 *
 * @param aoLoopClosed
 *   Is the AO loop closed? It is the inner loop, where the Altair wavefront sensor drives its
 *   deformable mirror.
 * @param aoLoopSettled
 *   Has the AO loop settled?
 * @param laserMode
 *   Is Altair set up to use the laser wavefront sensor (LGS)? Otherwise it uses the natural guide
 *   star.
 * @param strapOn
 *   Is STRAP, the tip-tilt sensor of the laser mode, on?
 * @param sfoOn
 *   Is the slow focus sensor integrating?
 * @param strapLoopClosed
 *   Is the STRAP tip/tilt correction closed? STRAP is a subsystem of Altair that is used only with
 *   the laser star.
 * @param sfoLoopClosed
 *   Is the SFO focus correction closed? SFO is a subsystem of Altair that is used only with the
 *   laser star.
 * @param oiBlend
 *   Is the OI wavefront sensor blended into the Altair correction?
 * @param lgsP1Source
 *   Is PWFS1 the source of the tip-tilt in the LGS mode?
 * @param lgsOiSource
 *   Is the OIWFS the source of the tip-tilt in the LGS mode?
 */
case class AltairGuideState(
  aoLoopClosed:    Boolean,
  aoLoopSettled:   Boolean,
  laserMode:       Boolean,
  strapOn:         Boolean,
  sfoOn:           Boolean,
  strapLoopClosed: Boolean,
  sfoLoopClosed:   Boolean,
  oiBlend:         Boolean,
  lgsP1Source:     Boolean,
  lgsOiSource:     Boolean
) derives Eq

object AltairGuideState {
  val default: AltairGuideState =
    AltairGuideState(false, false, false, false, false, false, false, false, false, false)
}
