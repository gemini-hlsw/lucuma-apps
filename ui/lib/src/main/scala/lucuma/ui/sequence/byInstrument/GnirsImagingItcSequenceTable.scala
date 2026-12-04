// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sequence.byInstrument

import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.SequenceType
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.schemas.model.GnirsAcquisitionItcResult
import lucuma.schemas.model.ItcResultValues
import lucuma.schemas.model.PeakPixel
import lucuma.ui.sequence.SignalToNoiseValue

/**
 * GNIRS imaging science steps take the ITC result for their filter, but the acquisition has an ITC
 * result of its own. Sky frames such as the keyhole image are left out by their offset purpose (see
 * `getSignalToNoise`); the exposure check here also leaves out on-target steps whose exposure was
 * edited, since the ITC values only hold for the exposure it computed.
 */
trait GnirsImagingItcSequenceTable extends ImagingSequenceTable[GnirsDynamicConfig, GnirsFilter]:
  def acquisitionItc: Option[GnirsAcquisitionItcResult]

  private def acquisitionItcFor(d: GnirsDynamicConfig): Option[ItcResultValues] =
    acquisitionItc.filter(_.exposureTime === d.exposure).map(_.values)

  override def signalToNoise
    : SequenceType => Option[NonEmptyString] => GnirsDynamicConfig => Option[SignalToNoiseValue] =
    // GNIRS acquisition repeats are coadds, so the total S/N is what one acquisition step delivers.
    case SequenceType.Acquisition =>
      _ => d => acquisitionItcFor(d).map(SignalToNoiseValue.fromItc(_)(_.total.value))
    case SequenceType.Science     => super.signalToNoise(SequenceType.Science)

  override def peakPixel
    : SequenceType => Option[NonEmptyString] => GnirsDynamicConfig => Option[PeakPixel] =
    case SequenceType.Acquisition => _ => d => acquisitionItcFor(d).flatMap(_.peakPixel)
    case SequenceType.Science     => super.peakPixel(SequenceType.Science)
