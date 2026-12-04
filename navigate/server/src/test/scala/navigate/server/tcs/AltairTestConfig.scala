// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import lucuma.core.enums.AltairMode
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.FieldLens
import navigate.model.AltairConfig
import navigate.model.enums.AltairBeamSplitter

object AltairTestConfig {
  val guideStarMagnitude: Double       = 11.0
  val seeing: Double                   = 0.2
  val windSpeed: Double                = 5.0
  val beamSplitter: AltairBeamSplitter = AltairBeamSplitter.Bs8505000

  /** An Altair configuration for tests, with the parameters the tests don't care about fixed. */
  def apply(
    mode:      AltairMode,
    fieldLens: Option[FieldLens],
    ndFilter:  AltairNdFilter,
    force:     Boolean = false
  ): AltairConfig =
    AltairConfig(
      mode,
      fieldLens,
      ndFilter,
      guideStarMagnitude = guideStarMagnitude,
      seeing = seeing,
      windSpeed = windSpeed,
      beamSplitter = beamSplitter,
      deployAdc = true,
      adjustAdc = true,
      force = force
    )

}
