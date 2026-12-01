// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.View
import explore.config.DaytimeCalibrationSetsTable.*
import explore.model.Igrins2DaytimeSetup
import explore.model.inputCodecs
import lucuma.core.enums.Instrument
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.MaxRecommendedExposureTime
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.DaytimeCalibrationSet

private[config] object Igrins2DaytimeCalibrationColumns:

  // The ODB warns of long exposures in science steps alone, so calibrations are warned of here.
  private def exposureWarning(exposure: TimeSpan): Option[String] =
    Option.when(exposure > MaxRecommendedExposureTime):
      s"The maximum recommended exposure time is ${ExposureRule.formatSeconds(MaxRecommendedExposureTime)} seconds."

  def apply(
    setsView: View[List[DaytimeCalibrationSet]],
    editable: Boolean
  ): List[ColDef.Type] =
    val setup: Int => View[Igrins2DynamicConfig] =
      setupView(setsView, Igrins2DaytimeSetup.setup, Igrins2DaytimeSetup.default)

    columns(
      Instrument.Igrins2,
      setsView,
      editable,
      List(
        exposureColumn(editable, _ => inputCodecs.Igrins2CalibrationExposure, exposureWarning)(
          setup(_).zoom(Igrins2DynamicConfig.exposure)
        )
      )
    )
