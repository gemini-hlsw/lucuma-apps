// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.model

import cats.Eq
import cats.derived.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.FieldLens
import lucuma.core.math.Angle
import lucuma.odb.data.AltairConfiguration
import navigate.model.enums.AltairBeamSplitter

/**
 * The Altair configuration that comes with a slew or a TCS configuration. It has the same
 * parameters as the Altair panel of TCC. The ones that can be taken from the observation (the mode,
 * the field lens, the neutral density filter and the guide star magnitude) and the ones that cannot
 * are all decided by the client. The cassegrain rotator mode is not here: the observation has one
 * for every instrument, so it goes in the rotator tracking configuration.
 *
 * @param explicitFieldLens
 *   the field lens position chosen by the user, or none for the automatic choice
 * @param guideStarMagnitude
 *   the magnitude of the Altair guide star, as used to prepare the control matrix
 * @param seeing
 *   the current seeing estimate (r0), as it is given to the TCS
 * @param windSpeed
 *   the current wind speed aloft, in m/s
 * @param deployAdc
 *   whether the atmospheric dispersion corrector is deployed
 * @param adjustAdc
 *   whether the corrector is adjusted during the exposure
 * @param force
 *   redo the setup of the wavefront sensor even if Altair seems to be set up already
 */
case class AltairConfig(
  mode:               AltairMode,
  explicitFieldLens:  Option[FieldLens],
  ndFilter:           AltairNdFilter,
  guideStarMagnitude: Double,
  seeing:             Double,
  windSpeed:          Double,
  beamSplitter:       AltairBeamSplitter,
  deployAdc:          Boolean,
  adjustAdc:          Boolean,
  force:              Boolean
) derives Eq {

  /**
   * The field lens position to use, given how far the guide star is from the base: the laser modes
   * always use it, and in natural guide star mode the explicit choice wins over the one that
   * depends on the separation.
   */
  def fieldLens(guideStarSeparation: Option[Angle]): Option[FieldLens] =
    AltairConfiguration.fieldLens(mode, explicitFieldLens, guideStarSeparation)

}
