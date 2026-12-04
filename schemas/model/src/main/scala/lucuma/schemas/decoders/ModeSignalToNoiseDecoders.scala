// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.decoders

import cats.syntax.option.*
import eu.timepit.refined.types.numeric.PosInt
import io.circe.ACursor
import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.refined.given
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GnirsFilter
import lucuma.core.math.Wavelength
import lucuma.core.util.TimeSpan
import lucuma.itc.SignalToNoiseAt
import lucuma.itc.client.json.decoders.given
import lucuma.odb.json.time.decoder.given
import lucuma.odb.json.wavelength.decoder.given
import lucuma.schemas.model.GnirsAcquisitionItcResult
import lucuma.schemas.model.GnirsCentralWavelengthItcResult
import lucuma.schemas.model.ItcResultValues
import lucuma.schemas.model.ModeSignalToNoise
import lucuma.schemas.model.PeakPixel

trait ModeSignalToNoiseDecoders:
  private given Decoder[PeakPixel] = Decoder.instance: c =>
    for
      flux <- c.downField("flux").as[Double]
      adu  <- c.downField("adu").as[Int]
    yield PeakPixel(flux, adu)

  private def itcResultValues(c: ACursor): Decoder.Result[ItcResultValues] =
    for
      sn   <- c.downField("signalToNoiseAt").as[Option[SignalToNoiseAt]]
      peak <- c.downField("peakPixel").as[Option[PeakPixel]]
    yield ItcResultValues(sn, peak)

  given Decoder[ModeSignalToNoise.Spectroscopy] = Decoder.instance: c =>
    for
      acquisition <- itcResultValues(c.downField("acquisition").downField("selected"))
      science     <- itcResultValues(c.downField("spectroscopyScience").downField("selected"))
    yield ModeSignalToNoise.Spectroscopy(acquisition.some, science)

  // Science only spectroscopy has no acquisition in the schema. This is not the same as an
  // acquisition result without a signal to noise, which is what a saturated acquisition looks like.
  private val scienceOnlySpectroscopyDecoder: Decoder[ModeSignalToNoise.Spectroscopy] =
    Decoder.instance: c =>
      itcResultValues(c.downField("spectroscopyScience").downField("selected"))
        .map(ModeSignalToNoise.Spectroscopy(none, _))

  private val gnirsCentralWavelengthDecoder: Decoder[GnirsCentralWavelengthItcResult] =
    Decoder.instance: c =>
      val selected = c.downField("results").downField("selected")
      for
        centralWavelength <- c.downField("centralWavelength").as[Wavelength]
        exposureTime      <- selected.downField("exposureTime").as[TimeSpan]
        coadds            <- selected.downField("coadds").as[PosInt]
        values            <- itcResultValues(selected)
      yield GnirsCentralWavelengthItcResult(centralWavelength, exposureTime, coadds, values)

  given Decoder[ModeSignalToNoise.GnirsSpectroscopy] = Decoder.instance: c =>
    for
      acquisition <- itcResultValues(c.downField("acquisition").downField("selected"))
      science     <-
        c.downField("gnirsSpectroscopyScience")
          .as[List[GnirsCentralWavelengthItcResult]](using
            Decoder.decodeList(using gnirsCentralWavelengthDecoder)
          )
    yield ModeSignalToNoise.GnirsSpectroscopy(acquisition, science)

  private def itcTupleDecoder[Filter: Decoder]: Decoder[(Filter, ItcResultValues)] =
    Decoder.instance: c =>
      for
        filter <- c.downField("filter").as[Filter]
        itc    <- itcResultValues(c.downField("results").downField("selected"))
      yield (filter, itc)

  private def itcTupleListDecoder[Filter: Decoder]: Decoder[List[(Filter, ItcResultValues)]] =
    summon[Decoder[List[(Filter, ItcResultValues)]]](using
      Decoder.decodeList(using itcTupleDecoder[Filter])
    )

  given Decoder[ModeSignalToNoise.GmosNorthImaging] = Decoder.instance:
    _.downField("gmosNorthImagingScience")
      .as[List[(GmosNorthFilter, ItcResultValues)]](using itcTupleListDecoder[GmosNorthFilter])
      .map(m => ModeSignalToNoise.GmosNorthImaging(m.toMap))

  given Decoder[ModeSignalToNoise.GmosSouthImaging] = Decoder.instance:
    _.downField("gmosSouthImagingScience")
      .as[List[(GmosSouthFilter, ItcResultValues)]](using itcTupleListDecoder[GmosSouthFilter])
      .map(m => ModeSignalToNoise.GmosSouthImaging(m.toMap))

  given Decoder[ModeSignalToNoise.Flamingos2Imaging] = Decoder.instance:
    _.downField("flamingos2ImagingScience")
      .as[List[(Flamingos2Filter, ItcResultValues)]](using itcTupleListDecoder[Flamingos2Filter])
      .map(m => ModeSignalToNoise.Flamingos2Imaging(m.toMap))

  private val gnirsAcquisitionDecoder: Decoder[GnirsAcquisitionItcResult] =
    Decoder.instance: c =>
      val selected = c.downField("selected")
      for
        exposureTime <- selected.downField("exposureTime").as[TimeSpan]
        values       <- itcResultValues(selected)
      yield GnirsAcquisitionItcResult(exposureTime, values)

  // The query aliases the nullable `ItcGnirsImaging.acquisition`, since GraphQL won't merge it
  // with the non-null `acquisition` of the spectroscopy types in the same selection.
  given Decoder[ModeSignalToNoise.GnirsImaging] = Decoder.instance: c =>
    for
      acquisition <-
        c.downField("gnirsImagingAcquisition")
          .as[Option[GnirsAcquisitionItcResult]](using
            Decoder.decodeOption(using gnirsAcquisitionDecoder)
          )
      science     <-
        c.downField("gnirsImagingScience")
          .as[List[(GnirsFilter, ItcResultValues)]](using itcTupleListDecoder[GnirsFilter])
    yield ModeSignalToNoise.GnirsImaging(acquisition, science.toMap)

  given Decoder[ModeSignalToNoise.GhostIfu] = Decoder.instance: c =>
    for
      red  <- itcResultValues(c.downField("red").downField("selected"))
      blue <- itcResultValues(c.downField("blue").downField("selected"))
    yield ModeSignalToNoise.GhostIfu(red, blue)

  given Decoder[ModeSignalToNoise] = Decoder.instance: c =>
    if c.value.isNull then Right(ModeSignalToNoise.Undefined)
    else
      c.downField("itcType")
        .as[String]
        .flatMap:
          case "SPECTROSCOPY"              =>
            c.as[ModeSignalToNoise.Spectroscopy]
          case "SCIENCE_ONLY_SPECTROSCOPY" =>
            scienceOnlySpectroscopyDecoder(c)
          case "GNIRS_SPECTROSCOPY"        =>
            c.as[ModeSignalToNoise.GnirsSpectroscopy]
          case "GMOS_NORTH_IMAGING"        =>
            c.as[ModeSignalToNoise.GmosNorthImaging]
          case "GMOS_SOUTH_IMAGING"        =>
            c.as[ModeSignalToNoise.GmosSouthImaging]
          case "FLAMINGOS_2_IMAGING"       =>
            c.as[ModeSignalToNoise.Flamingos2Imaging]
          case "GNIRS_IMAGING"             =>
            c.as[ModeSignalToNoise.GnirsImaging]
          case "GHOST_IFU"                 =>
            c.as[ModeSignalToNoise.GhostIfu]
          case other                       =>
            Left(DecodingFailure(s"Unknown itcType: $other", c.history))
