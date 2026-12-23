// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.data.NonEmptyList
import cats.derived.*
import cats.kernel.Order
import clue.data.Input
import clue.data.syntax.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.Flamingos2CustomSlitWidth
import lucuma.core.enums.Flamingos2Disperser
import lucuma.core.enums.Flamingos2Filter
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosCustomSlitWidth
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosNorthGrating
import lucuma.core.enums.GmosNorthIfuFpu
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.GmosSouthGrating
import lucuma.core.enums.GmosSouthIfuFpu
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsFpuSlit
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.Instrument
import lucuma.core.enums.KeckInstrument
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.ScorpioFpu
import lucuma.core.enums.SubaruInstrument
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.math.Angle
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.syntax.display.*
import lucuma.core.util.Display
import lucuma.core.util.TimeSpan
import lucuma.schemas.ObservationDB.Types.DaytimeCalibrationInput
import lucuma.schemas.ObservationDB.Types.ExchangeInput
import lucuma.schemas.ObservationDB.Types.Flamingos2CustomMaskInput
import lucuma.schemas.ObservationDB.Types.Flamingos2ImagingInput
import lucuma.schemas.ObservationDB.Types.Flamingos2LongSlitInput
import lucuma.schemas.ObservationDB.Types.Flamingos2MosInput
import lucuma.schemas.ObservationDB.Types.GhostIfuInput
import lucuma.schemas.ObservationDB.Types.GmosCustomMaskInput
import lucuma.schemas.ObservationDB.Types.GmosNodAndShuffleConfigInput
import lucuma.schemas.ObservationDB.Types.GmosNorthIfuInput
import lucuma.schemas.ObservationDB.Types.GmosNorthImagingInput
import lucuma.schemas.ObservationDB.Types.GmosNorthLongSlitInput
import lucuma.schemas.ObservationDB.Types.GmosNorthMosInput
import lucuma.schemas.ObservationDB.Types.GmosSouthIfuInput
import lucuma.schemas.ObservationDB.Types.GmosSouthImagingInput
import lucuma.schemas.ObservationDB.Types.GmosSouthLongSlitInput
import lucuma.schemas.ObservationDB.Types.GmosSouthMosInput
import lucuma.schemas.ObservationDB.Types.GnirsCentralWavelengthConfigInput
import lucuma.schemas.ObservationDB.Types.GnirsIfuInput
import lucuma.schemas.ObservationDB.Types.GnirsImagingInput
import lucuma.schemas.ObservationDB.Types.GnirsLongSlitInput
import lucuma.schemas.ObservationDB.Types.Igrins2LongSlitInput
import lucuma.schemas.ObservationDB.Types.ObservingModeInput
import lucuma.schemas.ObservationDB.Types.ScorpioImagingInput
import lucuma.schemas.ObservationDB.Types.ScorpioLongSlitInput
import lucuma.schemas.ObservationDB.Types.VisitorInput
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.model.GmosNodAndShuffleOption
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.odb.input.*
import lucuma.ui.display.given
import monocle.Lens

/**
 * The nod & shuffle of a mode as a summary shows it: the cycles of a step and the time at each nod
 * position of a cycle.
 */
case class NodAndShuffleSummary(cycles: PosInt, timePerPosition: TimeSpan) derives Order:
  // Whole seconds are the rule, so decimals only show when there are any.
  def format: String =
    val seconds: BigDecimal = timePerPosition.toSeconds
    val time: String        =
      if seconds.isWhole then seconds.toBigInt.toString
      else seconds.bigDecimal.stripTrailingZeros.toPlainString
    s"N&S ${cycles}x${time}s"

object NodAndShuffleSummary:
  /**
   * What turns nod & shuffle on as the summary describes it, or off when the mode does not nod and
   * shuffle. Every other setting is left as it is. A time and count mode sets the time of a whole
   * step, so there the time per position follows from the cycles: an explicit one is cleared, or it
   * would come back when the mode changes to signal to noise.
   */
  def toInput(
    nodAndShuffle:    Option[NodAndShuffleSummary],
    exposureTimeMode: ExposureTimeMode
  ): Input[GmosNodAndShuffleConfigInput] =
    nodAndShuffle
      .map: summary =>
        val timePerPosition: Option[TimeSpan] =
          Option.when(GmosNodAndShuffleOption.StepTime.getOption(exposureTimeMode).isEmpty):
            summary.timePerPosition
        GmosNodAndShuffleConfigInput(
          explicitTimePerPosition = timePerPosition.map(_.toInput).orUnassign,
          explicitShuffleCycles = summary.cycles.assign
        )
      .orUnassign

  /** What a mode's summary line ends with: nothing when the mode does not nod and shuffle. */
  def suffix(nodAndShuffle: Option[NodAndShuffleSummary]): String =
    nodAndShuffle.fold("")(n => s" ${n.format}")

// Observing mode with explicit values merged over defaults. Used for grouping observations by configuration.
enum ObservingModeSummary derives Order:
  // TODO: Update for acquisition customization?
  case GmosNorthLongSlit(
    grating:           GmosNorthGrating,
    filter:            Option[GmosNorthFilter],
    fpu:               GmosNorthFpu,
    centralWavelength: CentralWavelength,
    ampReadMode:       GmosAmpReadMode,
    roi:               GmosRoi,
    exposureTimeMode:  ExposureTimeMode,
    nodAndShuffle:     Option[NodAndShuffleSummary]
  )                                                        extends ObservingModeSummary
  // TODO: Update for acquisition customization?
  case GmosSouthLongSlit(
    grating:           GmosSouthGrating,
    filter:            Option[GmosSouthFilter],
    fpu:               GmosSouthFpu,
    centralWavelength: CentralWavelength,
    ampReadMode:       GmosAmpReadMode,
    roi:               GmosRoi,
    exposureTimeMode:  ExposureTimeMode,
    nodAndShuffle:     Option[NodAndShuffleSummary]
  )                                                        extends ObservingModeSummary
  case GmosNorthMos(
    grating:           GmosNorthGrating,
    filter:            Option[GmosNorthFilter],
    slitWidth:         GmosCustomSlitWidth,
    centralWavelength: CentralWavelength,
    exposureTimeMode:  ExposureTimeMode,
    nodAndShuffle:     Option[NodAndShuffleSummary]
  )                                                        extends ObservingModeSummary
  case GmosSouthMos(
    grating:           GmosSouthGrating,
    filter:            Option[GmosSouthFilter],
    slitWidth:         GmosCustomSlitWidth,
    centralWavelength: CentralWavelength,
    exposureTimeMode:  ExposureTimeMode,
    nodAndShuffle:     Option[NodAndShuffleSummary]
  )                                                        extends ObservingModeSummary
  case GmosNorthIfu(
    grating:           GmosNorthGrating,
    filter:            Option[GmosNorthFilter],
    fpu:               GmosNorthIfuFpu,
    centralWavelength: CentralWavelength,
    exposureTimeMode:  ExposureTimeMode
  )                                                        extends ObservingModeSummary
  case GmosSouthIfu(
    grating:           GmosSouthGrating,
    filter:            Option[GmosSouthFilter],
    fpu:               GmosSouthIfuFpu,
    centralWavelength: CentralWavelength,
    exposureTimeMode:  ExposureTimeMode,
    nodAndShuffle:     Option[NodAndShuffleSummary]
  )                                                        extends ObservingModeSummary
  // TODO: Update for acquisition customization?
  case Flamingos2LongSlit(
    grating:          Flamingos2Disperser,
    filter:           Flamingos2Filter,
    fpu:              Flamingos2Fpu,
    exposureTimeMode: ExposureTimeMode
  )                                                        extends ObservingModeSummary
  case Flamingos2Mos(
    grating:          Flamingos2Disperser,
    filter:           Flamingos2Filter,
    slitWidth:        Flamingos2CustomSlitWidth,
    exposureTimeMode: ExposureTimeMode
  )                                                        extends ObservingModeSummary
  case GmosNorthImaging(
    variant:     ImagingVariant,
    filters:     NonEmptyList[ObservingMode.GmosNorthImaging.ImagingFilter],
    ampReadMode: GmosAmpReadMode,
    roi:         GmosRoi
  )                                                        extends ObservingModeSummary
  case GmosSouthImaging(
    variant:     ImagingVariant,
    filters:     NonEmptyList[ObservingMode.GmosSouthImaging.ImagingFilter],
    ampReadMode: GmosAmpReadMode,
    roi:         GmosRoi
  )                                                        extends ObservingModeSummary
  case Igrins2LongSlit(exposureTimeMode: ExposureTimeMode) extends ObservingModeSummary
  case Flamingos2Imaging(
    variant: ImagingVariant,
    filters: NonEmptyList[ObservingMode.Flamingos2Imaging.ImagingFilter]
  )                                                        extends ObservingModeSummary
  case GnirsImaging(
    variant: ImagingVariant,
    filters: NonEmptyList[ObservingMode.GnirsImaging.ImagingFilter],
    camera:  GnirsCamera
  )                                                        extends ObservingModeSummary
  case GnirsSpectroscopy(
    filter:            GnirsFilter,
    fpu:               GnirsFpu.Spectroscopy,
    prism:             GnirsPrism,
    grating:           GnirsGrating,
    camera:            GnirsCamera,
    centralWavelength: CentralWavelength,
    exposureTimeMode:  ExposureTimeMode
  )                                                        extends ObservingModeSummary
  case GhostIfu(
    resolutionMode: GhostResolutionMode,
    stepCount:      PosInt,
    red:            ObservingMode.GhostIfu.GhostDetector,
    blue:           ObservingMode.GhostIfu.GhostDetector
  )                                                        extends ObservingModeSummary
  case ScorpioLongSlit(
    fpu:     ScorpioFpu,
    g:       ExposureTimeMode,
    r:       ExposureTimeMode,
    i:       ExposureTimeMode,
    z:       ExposureTimeMode,
    repeats: PosInt
  )                                                        extends ObservingModeSummary
  case ScorpioImaging(
    stepCount: PosInt,
    g:         ExposureTimeMode,
    r:         ExposureTimeMode,
    i:         ExposureTimeMode,
    z:         ExposureTimeMode,
    pattern:   ImagingPattern,
    roundUp:   Boolean
  )                                                        extends ObservingModeSummary
  case Visitor(
    mode:               VisitorObservingModeType,
    centralWavelength:  CentralWavelength,
    agsDiameter:        Angle,
    scienceFovDiameter: Angle,
    name:               Option[NonEmptyString],
    totalRequestTime:   Option[TimeSpan]
  )                                                        extends ObservingModeSummary
  case KeckExchange(
    keckInstrument: KeckInstrument
  )                                                        extends ObservingModeSummary
  case SubaruExchange(
    subaruInstrument: SubaruInstrument
  )                                                        extends ObservingModeSummary
  case DaytimeCalibration(
    instrument: Instrument
  )                                                        extends ObservingModeSummary

  def obsModeType: ObservingModeType = this match
    case GmosNorthLongSlit(_, _, _, _, _, _, _, _)              => ObservingModeType.GmosNorthLongSlit
    case GmosSouthLongSlit(_, _, _, _, _, _, _, _)              => ObservingModeType.GmosSouthLongSlit
    case GmosNorthMos(_, _, _, _, _, _)                         => ObservingModeType.GmosNorthMos
    case GmosSouthMos(_, _, _, _, _, _)                         => ObservingModeType.GmosSouthMos
    case GmosNorthIfu(_, _, _, _, _)                            => ObservingModeType.GmosNorthIfu
    case GmosSouthIfu(_, _, _, _, _, _)                         => ObservingModeType.GmosSouthIfu
    case Flamingos2LongSlit(_, _, _, _)                         => ObservingModeType.Flamingos2LongSlit
    case Flamingos2Mos(_, _, _, _)                              => ObservingModeType.Flamingos2Mos
    case Flamingos2Imaging(_, _)                                => ObservingModeType.Flamingos2Imaging
    case GnirsImaging(_, _, _)                                  => ObservingModeType.GnirsImaging
    case GmosNorthImaging(_, _, _, _)                           => ObservingModeType.GmosNorthImaging
    case GmosSouthImaging(_, _, _, _)                           => ObservingModeType.GmosSouthImaging
    case Igrins2LongSlit(_)                                     => ObservingModeType.Igrins2LongSlit
    case GnirsSpectroscopy(fpu = GnirsFpu.Spectroscopy.Slit(_)) => ObservingModeType.GnirsLongSlit
    case GnirsSpectroscopy(fpu = GnirsFpu.Spectroscopy.Ifu(_))  => ObservingModeType.GnirsIfu
    case GhostIfu(_, _, _, _)                                   => ObservingModeType.GhostIfu
    case ScorpioLongSlit(_, _, _, _, _, _)                      => ObservingModeType.ScorpioLongSlit
    case _: ScorpioImaging                                      => ObservingModeType.ScorpioImaging
    case Visitor(mode, _, _, _, _, _)                           => mode
    case KeckExchange(_)                                        => ObservingModeType.ExchangeKeck
    case SubaruExchange(_)                                      => ObservingModeType.ExchangeSubaru
    case DaytimeCalibration(_)                                  => ObservingModeType.DaytimeCalibration

  def toInput: ObservingModeInput = this match
    case GmosNorthLongSlit(grating, filter, fpu, centralWavelength, ampReadMode, roi, etm, ns) =>
      ObservingModeInput.GmosNorthLongSlit(
        GmosNorthLongSlitInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          explicitAmpReadMode = ampReadMode.assign,
          explicitRoi = roi.assign,
          exposureTimeMode = etm.toInput.assign,
          nodAndShuffle = NodAndShuffleSummary.toInput(ns, etm)
        )
      )
    case GmosSouthLongSlit(grating, filter, fpu, centralWavelength, ampReadMode, roi, etm, ns) =>
      ObservingModeInput.GmosSouthLongSlit(
        GmosSouthLongSlitInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          explicitAmpReadMode = ampReadMode.assign,
          explicitRoi = roi.assign,
          exposureTimeMode = etm.toInput.assign,
          nodAndShuffle = NodAndShuffleSummary.toInput(ns, etm)
        )
      )
    case GmosNorthMos(grating, filter, slitWidth, centralWavelength, etm, ns)                  =>
      ObservingModeInput.GmosNorthMos(
        GmosNorthMosInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          customMask = GmosCustomMaskInput(slitWidth = slitWidth.assign).assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          exposureTimeMode = etm.toInput.assign,
          nodAndShuffle = NodAndShuffleSummary.toInput(ns, etm)
        )
      )
    case GmosSouthMos(grating, filter, slitWidth, centralWavelength, etm, ns)                  =>
      ObservingModeInput.GmosSouthMos(
        GmosSouthMosInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          customMask = GmosCustomMaskInput(slitWidth = slitWidth.assign).assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          exposureTimeMode = etm.toInput.assign,
          nodAndShuffle = NodAndShuffleSummary.toInput(ns, etm)
        )
      )
    case GmosNorthIfu(grating, filter, fpu, centralWavelength, etm)                            =>
      ObservingModeInput.GmosNorthIfu(
        GmosNorthIfuInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          exposureTimeMode = etm.toInput.assign
        )
      )
    case GmosSouthIfu(grating, filter, fpu, centralWavelength, etm, ns)                        =>
      ObservingModeInput.GmosSouthIfu(
        GmosSouthIfuInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          exposureTimeMode = etm.toInput.assign,
          nodAndShuffle = NodAndShuffleSummary.toInput(ns, etm)
        )
      )
    case Flamingos2LongSlit(disperser, filter, fpu, etm)                                       =>
      ObservingModeInput.Flamingos2LongSlit(
        Flamingos2LongSlitInput(
          disperser = disperser.assign,
          filter = filter.assign,
          fpu = fpu.assign,
          exposureTimeMode = etm.toInput.assign
        )
      )
    case Flamingos2Mos(disperser, filter, slitWidth, etm)                                      =>
      ObservingModeInput.Flamingos2Mos(
        Flamingos2MosInput(
          disperser = disperser.assign,
          filter = filter.assign,
          customMask = Flamingos2CustomMaskInput(slitWidth = slitWidth.assign).assign,
          exposureTimeMode = etm.toInput.assign
        )
      )
    case GmosNorthImaging(variant, filters, ampReadMode, roi)                                  =>
      ObservingModeInput.GmosNorthImaging(
        GmosNorthImagingInput(
          variant = variant.toInput.assign,
          filters = filters.toList.map(_.toInput).assign,
          explicitAmpReadMode = ampReadMode.assign,
          explicitRoi = roi.assign
        )
      )
    case GmosSouthImaging(variant, filters, ampReadMode, roi)                                  =>
      ObservingModeInput.GmosSouthImaging(
        GmosSouthImagingInput(
          // no etm yet
          variant = variant.toInput.assign,
          filters = filters.toList.map(_.toInput).assign,
          explicitAmpReadMode = ampReadMode.assign,
          explicitRoi = roi.assign
        )
      )
    case Flamingos2Imaging(variant, filters)                                                   =>
      ObservingModeInput.Flamingos2Imaging(
        Flamingos2ImagingInput(
          variant = variant.toInput.assign,
          filters = filters.toList.map(_.toInput).assign
        )
      )
    case GnirsImaging(variant, filters, camera)                                                =>
      ObservingModeInput.GnirsImaging(
        GnirsImagingInput(
          variant = variant.toInput.assign,
          filters = filters.toList.map(_.toInput).assign,
          camera = camera.assign
        )
      )
    case Igrins2LongSlit(etm)                                                                  =>
      ObservingModeInput.Igrins2LongSlit(
        Igrins2LongSlitInput(exposureTimeMode = etm.toInput.assign)
      )
    case GnirsSpectroscopy(filter, fpu, prism, grating, camera, centralWavelength, etm)        =>
      val centralWavelengths = List(
        GnirsCentralWavelengthConfigInput(
          centralWavelength = centralWavelength.value.toInput,
          exposureTimeMode = etm.toInput.assign
        )
      ).assign
      fpu match
        case GnirsFpu.Spectroscopy.Slit(f) =>
          ObservingModeInput.GnirsLongSlit(
            GnirsLongSlitInput(
              filter = filter.assign,
              fpu = f.assign,
              prism = prism.assign,
              grating = grating.assign,
              camera = camera.assign,
              centralWavelengths = centralWavelengths
            )
          )
        case GnirsFpu.Spectroscopy.Ifu(f)  =>
          ObservingModeInput.GnirsIfu(
            GnirsIfuInput(
              filter = filter.assign,
              fpu = f.assign,
              prism = prism.assign,
              grating = grating.assign,
              camera = camera.assign,
              centralWavelengths = centralWavelengths
            )
          )
    case GhostIfu(resolutionMode, stepCount, red, blue)                                        =>
      ObservingModeInput.GhostIfu(
        GhostIfuInput(
          stepCount = stepCount.assign,
          resolutionMode = resolutionMode.assign,
          red = red.toInput.assign,
          blue = blue.toInput.assign
        )
      )
    case ScorpioLongSlit(fpu, g, r, i, z, repeats)                                             =>
      ObservingModeInput.ScorpioLongSlit(
        ScorpioLongSlitInput(
          fpu = fpu.assign,
          g = g.toInput.assign,
          r = r.toInput.assign,
          i = i.toInput.assign,
          z = z.toInput.assign,
          repeats = repeats.assign
        )
      )
    case ScorpioImaging(stepCount, g, r, i, z, pattern, roundUp)                               =>
      ObservingModeInput.ScorpioImaging(
        ScorpioImagingInput(
          stepCount = stepCount.assign,
          g = g.toInput.assign,
          r = r.toInput.assign,
          i = i.toInput.assign,
          z = z.toInput.assign,
          pattern = pattern.toInput.assign,
          roundUp = roundUp.assign
        )
      )
    case Visitor(mode,
                 centralWavelength,
                 agsDiameter,
                 scienceFovDiameter,
                 name,
                 totalRequestTime
        ) =>
      ObservingModeInput.Visitor(
        VisitorInput(
          mode = mode.assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          agsDiameter = agsDiameter.toInput.assign,
          scienceFovDiameter = scienceFovDiameter.toInput.assign,
          name = name.orUnassign,
          totalRequestTime = totalRequestTime.map(_.toInput).orUnassign
        )
      )
    case KeckExchange(keckInstrument)                                                          =>
      ObservingModeInput.Exchange(
        ExchangeInput(
          keckInstrument = keckInstrument.assign,
          totalRequestTime = TimeSpan.Zero.toInput.assign
        )
      )
    case SubaruExchange(subaruInstrument)                                                      =>
      ObservingModeInput.Exchange(
        ExchangeInput(
          subaruInstrument = subaruInstrument.assign,
          totalRequestTime = TimeSpan.Zero.toInput.assign
        )
      )
    case DaytimeCalibration(instrument)                                                        =>
      ObservingModeInput.DaytimeCalibration(DaytimeCalibrationInput(instrument = instrument.assign))

  // For the dropdown for selecting an existing configuration. The line breaks will be a single space in the dropdown,
  // but will be rendered with line breaks in the dropdown panel.
  def dropdownEntry: String =
    def formatSn(sn: SignalToNoise): String        =
      f"S/N = ${sn.toBigDecimal}%.0f"
    def formatAt(wv: Wavelength): String           =
      f"at ${wv.toNanometers}%.1f nm"
    def formatCount(time: TimeSpan, count: PosInt) =
      s"$count x ${time.toSeconds.toInt}s"

    extension (etm: ExposureTimeMode)
      def formatSpec: String    = etm match
        case ExposureTimeMode.SignalToNoiseMode(value, at)      =>
          s"${formatSn(value)} ${formatAt(at)}"
        case ExposureTimeMode.TimeAndCountMode(time, count, at) =>
          s"${formatCount(time, count)} ${formatAt(at)}"
      def formatImaging: String = etm match
        case ExposureTimeMode.SignalToNoiseMode(value, _)      =>
          formatSn(value)
        case ExposureTimeMode.TimeAndCountMode(time, count, _) =>
          formatCount(time, count)

    // An imaging filter line: the exposure time mode, then any non-default settings that
    // choosing the entry would copy along with it.
    def formatImagingFilter(
      filter: String,
      etm:    ExposureTimeMode,
      extras: Option[String]*
    ): String =
      s"$filter (${(etm.formatImaging :: extras.toList.flatten).mkString(", ")})"

    this match
      case GmosNorthLongSlit(grating, filter, fpu, centralWavelength, ampReadMode, roi, etm, ns) =>
        val cwvStr    = formatAt(centralWavelength.value)
        val filterStr = filter.fold("None")(_.shortName)
        s"GMOS-N Longslit\n${grating.shortName} $cwvStr $filterStr  ${fpu.shortName} ${ampReadMode.shortName} ${roi.shortName}${NodAndShuffleSummary.suffix(ns)} (${etm.formatSpec})"
      case GmosSouthLongSlit(grating, filter, fpu, centralWavelength, ampReadMode, roi, etm, ns) =>
        val cwvStr    = formatAt(centralWavelength.value)
        val filterStr = filter.fold("None")(_.shortName)
        s"GMOS-S Longslit\n${grating.shortName} $cwvStr $filterStr  ${fpu.shortName} ${ampReadMode.shortName} ${roi.shortName}${NodAndShuffleSummary.suffix(ns)} (${etm.formatSpec})"
      case GmosNorthMos(grating, filter, slitWidth, centralWavelength, etm, ns)                  =>
        val cwvStr    = formatAt(centralWavelength.value)
        val filterStr = filter.fold("None")(_.shortName)
        s"GMOS-N MOS\n${grating.shortName} $cwvStr $filterStr  ${slitWidth.shortName}${NodAndShuffleSummary.suffix(ns)} (${etm.formatSpec})"
      case GmosSouthMos(grating, filter, slitWidth, centralWavelength, etm, ns)                  =>
        val cwvStr    = formatAt(centralWavelength.value)
        val filterStr = filter.fold("None")(_.shortName)
        s"GMOS-S MOS\n${grating.shortName} $cwvStr $filterStr  ${slitWidth.shortName}${NodAndShuffleSummary.suffix(ns)} (${etm.formatSpec})"
      case GmosNorthIfu(grating, filter, fpu, centralWavelength, etm)                            =>
        val cwvStr    = formatAt(centralWavelength.value)
        val filterStr = filter.fold("None")(_.shortName)
        s"GMOS-N IFU\n${grating.shortName} $cwvStr $filterStr  ${fpu.shortName} (${etm.formatSpec})"
      case GmosSouthIfu(grating, filter, fpu, centralWavelength, etm, ns)                        =>
        val cwvStr    = formatAt(centralWavelength.value)
        val filterStr = filter.fold("None")(_.shortName)
        s"GMOS-S IFU\n${grating.shortName} $cwvStr $filterStr  ${fpu.shortName}${NodAndShuffleSummary.suffix(ns)} (${etm.formatSpec})"
      case Flamingos2LongSlit(grating, filter, fpu, etm)                                         =>
        s"Flamingos2 Longslit\n${grating.shortName} ${filter.shortName} ${fpu.shortName} (${etm.formatSpec})"
      case Flamingos2Mos(grating, filter, slitWidth, etm)                                        =>
        s"Flamingos2 MOS\n${grating.shortName} ${filter.shortName} ${slitWidth.shortName} (${etm.formatSpec})"
      case Flamingos2Imaging(variant, filters)                                                   =>
        val filterStr =
          filters
            .map(i =>
              formatImagingFilter(
                i.filter.shortName,
                i.exposureTimeMode,
                i.explicitReadMode.map(_.shortName.capitalize),
                i.explicitReads.map(r => s"${r.reads} reads")
              )
            )
            .toList
            .mkString("\n")
        s"Flamingos2 Imaging ${variant.variantType.name}\n$filterStr"
      case GnirsImaging(variant, filters, camera)                                                =>
        val filterStr =
          filters
            .map(i =>
              formatImagingFilter(
                i.filter.shortName,
                i.exposureTimeMode,
                Option.when(i.coadds.value > 1)(s"${i.coadds} coadds"),
                i.explicitReadMode.map(_.shortName)
              )
            )
            .toList
            .mkString("\n")
        s"GNIRS Imaging ${camera.shortName} ${variant.variantType.name}\n$filterStr"
      case GmosNorthImaging(variant, filters, ampReadMode, roi)                                  =>
        val filterStr =
          filters
            .map(i => s"${i.filter.shortName} (${i.exposureTimeMode.formatImaging})")
            .toList
            .mkString("\n")
        s"GMOS-N Imaging ${variant.variantType.name}\n$filterStr\n${ampReadMode.shortName} ${roi.shortName}"
      case GmosSouthImaging(variant, filters, ampReadMode, roi)                                  =>
        val filterStr = filters
          .map(i => s"${i.filter.shortName} (${i.exposureTimeMode.formatImaging})")
          .toList
          .mkString("\n")
        s"GMOS-S Imaging ${variant.variantType.name}\n$filterStr\n${ampReadMode.shortName} ${roi.shortName}"
      case Igrins2LongSlit(etm)                                                                  =>
        s"IGRINS-2 Longslit (${etm.formatSpec})"
      case GnirsSpectroscopy(_, fpu, prism, grating, camera, centralWavelength, etm)             =>
        val prismSummary: String      = prism match
          case GnirsPrism.Mirror => ""
          case p                 => s" ${p.shortName}"
        val wavelengthSummary: String =
          f"${centralWavelength.value.toMicrometers.value}%.2fµm"
        val fpuSummary: String        = fpu match
          case GnirsFpu.Spectroscopy.Slit(s) => s"${s.shortName} slit"
          case GnirsFpu.Spectroscopy.Ifu(i)  => i.shortName
        s"GNIRS Spectroscopy\n${camera.shortName} ${grating.longName} @ $wavelengthSummary$prismSummary $fpuSummary (${etm.formatSpec})"
      case GhostIfu(resolutionMode, steps, red, blue)                                            =>
        extension (detector: ObservingMode.GhostIfu.GhostDetector)
          def summary: String =
            val tAndC        = detector.timeAndCount
            val tAndCSummary =
              s"(${tAndC.count} x ${tAndC.time.toSeconds.toInt}s/step ${formatAt(tAndC.at)})"
            s"${detector.readMode.shortName} ${detector.binning.shortName} $tAndCSummary"
        s"GHOST IFU ${resolutionMode.shortName}\n${steps.value} steps\nBlue: ${blue.summary}\nRed: ${red.summary}"
      case ScorpioLongSlit(fpu, g, r, i, z, repeats)                                             =>
        s"SCORPIO Longslit ${fpu.shortName}\n${repeats.value} repeats\ng: ${g.formatSpec}\nr: ${r.formatSpec}\ni: ${i.formatSpec}\nz: ${z.formatSpec}"
      case ScorpioImaging(stepCount = stepCount, g = g, r = r, i = i, z = z)                     =>
        s"SCORPIO Imaging\n${stepCount.value} steps\ng: ${g.formatSpec}\nr: ${r.formatSpec}\ni: ${i.formatSpec}\nz: ${z.formatSpec}"
      case Visitor(VisitorObservingModeType.VisitorNorth, _, _, _, Some(name), _)                =>
        s"Gemini North Visitor: ${name.value}"
      case Visitor(VisitorObservingModeType.VisitorSouth, _, _, _, Some(name), _)                =>
        s"Gemini South Visitor: ${name.value}"
      case Visitor(mode, _, _, _, _, _)                                                          =>
        mode.shortName
      case KeckExchange(keckInstrument)                                                          =>
        s"Keck Exchange: ${keckInstrument.longName}"
      case SubaruExchange(subaruInstrument)                                                      =>
        s"Subaru Exchange: ${subaruInstrument.longName}"
      case DaytimeCalibration(instrument)                                                        =>
        s"${instrument.shortName}"

object ObservingModeSummary:
  // These are needed for derviving ObservingModeSummary's Order instance, but actual order is immaterial
  private given Order[ExposureTimeMode.SignalToNoiseMode] = Order.by(sn => (sn.value, sn.at))
  private given Order[ExposureTimeMode.TimeAndCountMode]  =
    Order.by(tc => (tc.time, tc.count, tc.at))

  extension (etm: ExposureTimeMode)
    private def withMininumAt: ExposureTimeMode = ExposureTimeMode.at.replace(Wavelength.Min)(etm)

  // To make comparisons equal and grouping work, we'll set the wavelangthAt of all the filters to the minimum wavelength.
  // The @ wavelength is not actually used for imaging, but some reaason observations have differing values for it.
  def normalizeImagingFiltersAt[I, F](
    filters: NonEmptyList[I],
    lens:    Lens[I, ExposureTimeMode]
  ): NonEmptyList[I] =
    filters.map(i => lens.modify(_.withMininumAt)(i))

  private def nodAndShuffleSummary(
    option: Option[GmosNodAndShuffleOption]
  ): Option[NodAndShuffleSummary] =
    option.map(o => NodAndShuffleSummary(o.shuffleCycles, o.timePerPosition))

  def fromObservingMode(observingMode: ObservingMode): ObservingModeSummary =
    observingMode match
      case n: ObservingMode.GmosNorthLongSlit  =>
        GmosNorthLongSlit(
          n.grating,
          n.filter,
          n.fpu,
          n.centralWavelength,
          n.ampReadMode,
          n.roi,
          n.exposureTimeMode,
          nodAndShuffleSummary(n.nodAndShuffle)
        )
      case s: ObservingMode.GmosSouthLongSlit  =>
        GmosSouthLongSlit(
          s.grating,
          s.filter,
          s.fpu,
          s.centralWavelength,
          s.ampReadMode,
          s.roi,
          s.exposureTimeMode,
          nodAndShuffleSummary(s.nodAndShuffle)
        )
      case n: ObservingMode.GmosNorthMos       =>
        GmosNorthMos(
          n.grating,
          n.filter,
          n.customMask.slitWidth,
          n.centralWavelength,
          n.exposureTimeMode,
          nodAndShuffleSummary(n.nodAndShuffle)
        )
      case s: ObservingMode.GmosSouthMos       =>
        GmosSouthMos(
          s.grating,
          s.filter,
          s.customMask.slitWidth,
          s.centralWavelength,
          s.exposureTimeMode,
          nodAndShuffleSummary(s.nodAndShuffle)
        )
      case m: ObservingMode.GmosNorthIfu       =>
        GmosNorthIfu(
          m.grating,
          m.filter,
          m.fpu,
          m.centralWavelength,
          m.exposureTimeMode
        )
      case m: ObservingMode.GmosSouthIfu       =>
        GmosSouthIfu(
          m.grating,
          m.filter,
          m.fpu,
          m.centralWavelength,
          m.exposureTimeMode,
          nodAndShuffleSummary(m.nodAndShuffle)
        )
      case f: ObservingMode.Flamingos2LongSlit =>
        Flamingos2LongSlit(f.disperser, f.filter, f.fpu, f.exposureTimeMode)
      case f: ObservingMode.Flamingos2Mos      =>
        Flamingos2Mos(f.disperser, f.filter, f.customMask.slitWidth, f.exposureTimeMode)
      case f: ObservingMode.Flamingos2Imaging  =>
        Flamingos2Imaging(f.variant, f.filters)
      case g: ObservingMode.GnirsImaging       =>
        GnirsImaging(
          g.variant,
          normalizeImagingFiltersAt(g.filters,
                                    ObservingMode.GnirsImaging.ImagingFilter.exposureTimeMode
          ),
          g.camera
        )
      case n: ObservingMode.GmosNorthImaging   =>
        GmosNorthImaging(
          n.variant,
          normalizeImagingFiltersAt(n.filters,
                                    ObservingMode.GmosNorthImaging.ImagingFilter.exposureTimeMode
          ),
          n.ampReadMode,
          n.roi
        )
      case s: ObservingMode.GmosSouthImaging   =>
        GmosSouthImaging(
          s.variant,
          normalizeImagingFiltersAt(s.filters,
                                    ObservingMode.GmosSouthImaging.ImagingFilter.exposureTimeMode
          ),
          s.ampReadMode,
          s.roi
        )
      case i: ObservingMode.Igrins2LongSlit    =>
        Igrins2LongSlit(i.exposureTimeMode)
      case g: ObservingMode.GnirsLongSlit      =>
        // The summary keeps one representative wavelength -- the first in the
        // user-specified order -- with its exposure time mode.
        GnirsSpectroscopy(
          g.filter,
          GnirsFpu.Spectroscopy.Slit(g.fpu),
          g.prism,
          g.grating,
          g.camera,
          g.centralWavelengths.head.centralWavelength,
          g.centralWavelengths.head.exposureTimeMode
        )
      case g: ObservingMode.GnirsIfu           =>
        // The summary keeps one representative wavelength -- the first in the
        // user-specified order -- with its exposure time mode.
        GnirsSpectroscopy(
          g.filter,
          GnirsFpu.Spectroscopy.Ifu(g.fpu),
          g.prism,
          g.grating,
          g.camera,
          g.centralWavelengths.head.centralWavelength,
          g.centralWavelengths.head.exposureTimeMode
        )
      case g: ObservingMode.GhostIfu           =>
        GhostIfu(g.resolutionMode, g.stepCount, g.red, g.blue)
      case s: ObservingMode.ScorpioLongSlit    =>
        ScorpioLongSlit(s.fpu, s.g, s.r, s.i, s.z, s.repeats)
      case s: ObservingMode.ScorpioImaging     =>
        ScorpioImaging(s.stepCount, s.g, s.r, s.i, s.z, s.pattern, s.roundUp)
      case v: ObservingMode.Visitor            =>
        Visitor(
          v.mode,
          v.centralWavelength,
          v.agsDiameter,
          v.scienceFovDiameter,
          v.name,
          v.totalRequestTime
        )
      case k: ObservingMode.KeckExchange       =>
        KeckExchange(k.keckInstrument)
      case s: ObservingMode.SubaruExchange     =>
        SubaruExchange(s.subaruInstrument)
      case d: ObservingMode.DaytimeCalibration =>
        DaytimeCalibration(d.calibrationInstrument)

  // TODO Can we unify this logic with the one in explore/model/src/main/scala/explore/model/display.scala
  // and/or observe/web/client-model/src/main/scala/observe/ui/model/ObsSummary.scala?
  // I believe this is used by the ObsBadge and only the ObsBadge
  given Display[ObservingModeSummary] = Display.byShortName:
    case GmosNorthLongSlit(grating, filter, fpu, centralWavelength, ampReadMode, roi, _, ns) =>
      val cwvStr    = "%.1fnm".format(centralWavelength.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-N Longslit ${grating.shortName} @ $cwvStr $filterStr  ${fpu.shortName} ${ampReadMode.shortName} ${roi.shortName}${NodAndShuffleSummary.suffix(ns)}"
    case GmosSouthLongSlit(grating, filter, fpu, centralWavelength, ampReadMode, roi, _, ns) =>
      val cwvStr    = "%.1fnm".format(centralWavelength.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-S Longslit ${grating.shortName} @ $cwvStr $filterStr  ${fpu.shortName} ${ampReadMode.shortName} ${roi.shortName}${NodAndShuffleSummary.suffix(ns)}"
    case GmosNorthMos(grating, filter, slitWidth, centralWavelength, _, ns)                  =>
      val cwvStr    = "%.1fnm".format(centralWavelength.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-N MOS ${grating.shortName} @ $cwvStr $filterStr  ${slitWidth.shortName}${NodAndShuffleSummary.suffix(ns)}"
    case GmosSouthMos(grating, filter, slitWidth, centralWavelength, _, ns)                  =>
      val cwvStr    = "%.1fnm".format(centralWavelength.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-S MOS ${grating.shortName} @ $cwvStr $filterStr  ${slitWidth.shortName}${NodAndShuffleSummary.suffix(ns)}"
    case GmosNorthIfu(grating, filter, fpu, centralWavelength, _)                            =>
      val cwvStr    = "%.1fnm".format(centralWavelength.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-N IFU ${grating.shortName} @ $cwvStr $filterStr  ${fpu.shortName}"
    case GmosSouthIfu(grating, filter, fpu, centralWavelength, _, ns)                        =>
      val cwvStr    = "%.1fnm".format(centralWavelength.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-S IFU ${grating.shortName} @ $cwvStr $filterStr  ${fpu.shortName}${NodAndShuffleSummary.suffix(ns)}"
    case Flamingos2LongSlit(grating, filter, fpu, _)                                         =>
      s"Flamingos2 Longslit ${grating.shortName} ${filter.shortName} ${fpu.shortName}"
    case Flamingos2Mos(grating, filter, slitWidth, _)                                        =>
      s"Flamingos2 MOS ${grating.shortName} ${filter.shortName} ${slitWidth.shortName}"
    case GmosNorthImaging(variant, filters, ampReadMode, roi)                                =>
      val filterStr = filters.map(_.filter.shortName).toList.mkString(", ")
      s"GMOS-N Imaging ${variant.variantType.name} $filterStr ${ampReadMode.shortName} ${roi.shortName}"
    case GmosSouthImaging(variant, filters, ampReadMode, roi)                                =>
      val filterStr = filters.map(_.filter.shortName).toList.mkString(", ")
      s"GMOS-S Imaging ${variant.variantType.name} $filterStr ${ampReadMode.shortName} ${roi.shortName}"
    case Flamingos2Imaging(variant, filters)                                                 =>
      val filterStr = filters.map(_.filter.shortName).toList.mkString(", ")
      s"Flamingos2 Imaging ${variant.variantType.name} $filterStr"
    case GnirsImaging(variant, filters, camera)                                              =>
      val filterStr = filters.map(_.filter.shortName).toList.mkString(", ")
      s"GNIRS Imaging ${camera.shortName} ${variant.variantType.name} $filterStr"
    case Igrins2LongSlit(_)                                                                  =>
      s"IGRINS-2 Longslit"
    case GnirsSpectroscopy(_, fpu, prism, grating, camera, centralWavelength, _)             =>
      val prismSummary: String      = prism match
        case GnirsPrism.Mirror => ""
        case p                 => s" ${p.shortName}"
      val wavelengthSummary: String =
        f"${centralWavelength.value.toMicrometers.value}%.2fµm"
      val fpuSummary: String        = fpu match
        case GnirsFpu.Spectroscopy.Slit(s) => s"${s.shortName} slit"
        case GnirsFpu.Spectroscopy.Ifu(i)  => i.shortName
      s"GNIRS Spec ${camera.shortName} ${grating.longName} @ $wavelengthSummary$prismSummary $fpuSummary"
    case GhostIfu(resolutionMode, _, _, _)                                                   =>
      s"GHOST IFU ${resolutionMode.shortName}"
    case ScorpioLongSlit(fpu = fpu)                                                          =>
      s"SCORPIO Longslit ${fpu.shortName}"
    case _: ScorpioImaging                                                                   =>
      "SCORPIO Imaging"
    case Visitor(VisitorObservingModeType.VisitorNorth, _, _, _, Some(name), _)              =>
      s"Gemini North Visitor: ${name.value}"
    case Visitor(VisitorObservingModeType.VisitorSouth, _, _, _, Some(name), _)              =>
      s"Gemini South Visitor: ${name.value}"
    case Visitor(mode, _, _, _, _, _)                                                        =>
      mode.shortName
    case KeckExchange(keckInstrument)                                                        =>
      s"Keck Exchange: ${keckInstrument.longName}"
    case SubaruExchange(subaruInstrument)                                                    =>
      s"Subaru Exchange: ${subaruInstrument.longName}"
    case DaytimeCalibration(instrument)                                                      =>
      s"${instrument.shortName}"

  object GmosNorthImaging:
    given Order[GmosNorthImaging] =
      Order.by(x => (x.variant.variantType, x.filters.map(_.filter), x.ampReadMode, x.roi))

  object GmosSouthImaging:
    given Order[GmosSouthImaging] =
      Order.by(x => (x.variant.variantType, x.filters.map(_.filter), x.ampReadMode, x.roi))

  object Flamingos2Imaging:
    given Order[Flamingos2Imaging] =
      Order.by(x => x.filters.map(_.filter))

  object GnirsImaging:
    given Order[GnirsImaging] =
      Order.by(x => (x.camera, x.filters.map(_.filter)))

  object ScorpioImaging:
    private given Order[ExposureTimeMode] = Order.derived

    // The pattern has no Order: its segments stand for it, leaving out the generators.
    given Order[ScorpioImaging] =
      Order.by(x =>
        (x.stepCount,
         x.g,
         x.r,
         x.i,
         x.z,
         x.roundUp,
         x.pattern.segments.toList.map(s => (s.purpose, s.count))
        )
      )

  object Visitor:
    given Order[Visitor] =
      Order.by(x =>
        (x.mode,
         x.centralWavelength.value,
         x.agsDiameter.toMicroarcseconds,
         x.scienceFovDiameter.toMicroarcseconds,
         x.name,
         x.totalRequestTime
        )
      )
