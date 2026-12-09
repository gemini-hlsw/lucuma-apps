// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.ExposureTimeRules
import explore.model.enums.ExposureTimeModeType
import explore.model.enums.WavelengthUnits
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScienceMode
import lucuma.core.model.ExposureTimeMode
import lucuma.react.common.Css
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.ui.primereact.*

/**
 * Exposure editor for the SCORPIO visible channels. g/r and i/z share a detector controller, so
 * each pair is edited through a single view.
 */
final case class ScorpioChannelsEditor(
  gr:              View[ExposureTimeMode],
  iz:              View[ExposureTimeMode],
  readonly:        Boolean,
  units:           WavelengthUnits,
  calibrationRole: Option[CalibrationRole]
) extends ReactFnProps(ScorpioChannelsEditor)

object ScorpioChannelsEditor
    extends ReactFnComponent[ScorpioChannelsEditor](props =>
      def channelRow(name: String, etm: View[ExposureTimeMode]): VdomNode =
        React.Fragment.withKey(name)(
          <.label(ExploreStyles.ScorpioChannelLabel, name),
          ExposureTimeModeEditor(
            instrument = Instrument.Scorpio.some,
            exposureRules = ExposureTimeRules(Instrument.Scorpio.some),
            wavelength = none,
            exposureTimeMode = etm,
            scienceMode = ScienceMode.Imaging,
            readonly = props.readonly,
            units = props.units,
            calibrationRole = props.calibrationRole,
            idPrefix = NonEmptyString.unsafeFrom(s"scorpio-$name"),
            forceModeType = ExposureTimeModeType.TimeAndCount.some,
            forGridRow = true
          )
        )

      def pairLink(a: String, b: String, rows: Css): VdomNode =
        <.span(
          ExploreStyles.ScorpioChannelLink,
          rows,
          ^.title := s"$a and $b share a detector controller, so their exposures are always equal",
          Icons.LockKeyhole
        )

      <.div(ExploreStyles.ScorpioChannelGrid)(
        <.label(
          LucumaPrimeStyles.FormFieldLabel,
          ExploreStyles.ExposureTimeModeTime,
          "Exp. Time"
        ),
        <.label(
          LucumaPrimeStyles.FormFieldLabel,
          ExploreStyles.ExposureTimeModeCount,
          "Number of Exp."
        ),
        channelRow("g", props.gr),
        channelRow("r", props.gr),
        channelRow("i", props.iz),
        channelRow("z", props.iz),
        pairLink("g", "r", ExploreStyles.ScorpioChannelLinkGR),
        pairLink("i", "z", ExploreStyles.ScorpioChannelLinkIZ)
      )
    )
