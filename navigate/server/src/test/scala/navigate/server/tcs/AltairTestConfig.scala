// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import lucuma.core.enums.AltairMode
import lucuma.core.enums.AltairNdFilter
import lucuma.core.enums.FieldLens
import navigate.model.AltairConfig
import navigate.model.enums.AltairBeamSplitter

object AltairTestConfig {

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
      guideStarMagnitude = 11.0,
      seeing = 0.2,
      windSpeed = 5.0,
      beamSplitter = AltairBeamSplitter.Bs8505000,
      deployAdc = true,
      adjustAdc = true,
      force = force
    )

}
