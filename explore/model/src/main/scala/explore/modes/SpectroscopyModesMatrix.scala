// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.modes

import cats.Eq
import cats.Order
import cats.data.NonEmptyList
import cats.derived.*
import cats.implicits.*
import coulomb.conversion.ValueConversion
import eu.timepit.refined.*
import eu.timepit.refined.auto.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.numeric.*
import eu.timepit.refined.types.numeric.*
import eu.timepit.refined.types.string.*
import explore.model.SupportedInstruments
import explore.model.display
import explore.model.syntax.all.*
import io.circe.Decoder
import io.circe.DecodingFailure
import io.circe.refined.*
import lucuma.core.enums.*
import lucuma.core.math.Angle
import lucuma.core.math.BoundedInterval
import lucuma.core.math.BoundedInterval.*
import lucuma.core.math.Declination
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDelta
import lucuma.core.model.GmosIfuAnalysis
import lucuma.core.model.ImageQuality
import lucuma.core.model.SourceProfile
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.binning.DefaultGmosNorthDetector
import lucuma.core.model.sequence.gmos.binning.DefaultGmosSouthDetector
import lucuma.core.model.sequence.gmos.longslit.DefaultRoi
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.util.Enumerated
import lucuma.core.util.NewType
import lucuma.itc.AltairParameters
import lucuma.odb.json.angle.decoder.given
import lucuma.odb.json.wavelength.decoder.given
import lucuma.refined.*
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.model.ObservingMode
import monocle.Getter
import monocle.Lens
import monocle.macros.GenLens
import spire.math.Rational

trait ModeCommonWavelengths {
  val λmin: ModeWavelength
  val λmax: ModeWavelength
  val λdelta: WavelengthDelta

  def wavelengthInterval(λ: Wavelength): Option[BoundedInterval[Wavelength]] =
    val λr      = λdelta
    // Coverage of allowed wavelength
    // Can be simplified once coulomb-refined is available
    val λminV   = λmin.value
    val λmaxV   = λmax.value
    val range   = λr.centeredAt(λ)
    // if we are below min clip but shift the range
    // same if we are above max
    // At any event we clip at min/max
    val shifted =
      if (range.lower < λminV)
        λr.startingAt(λminV)
      else if (range.upper > λmaxV)
        λr.endingAt(λmaxV)
      else
        range
    shifted.intersect(BoundedInterval.unsafeClosed(λminV, λmaxV))
}

object SlitLength extends NewType[ModeSlitSize]
type SlitLength = SlitLength.Type

object SlitWidth extends NewType[ModeSlitSize]
type SlitWidth = SlitWidth.Type

case class SpectroscopyModeRow(
  id:               Option[Int], // we number the modes for the UI
  instrumentConfig: ItcInstrumentConfig,
  config:           NonEmptyString,
  focalPlane:       FocalPlane,
  capability:       Option[SpectroscopyCapability],
  ao:               ModeAO,
  λmin:             ModeWavelength,
  λmax:             ModeWavelength,
  λoptimal:         ModeWavelength,
  λdelta:           WavelengthDelta,
  resolution:       PosInt,
  slitLength:       SlitLength,
  slitWidth:        SlitWidth,
  altair:           Option[AltairMode],
  missingGuideStar: Boolean = false
) extends ModeCommonWavelengths
    with ModeRow derives Eq {
  val instrumentLabel: String =
    display.withAltairSuffix(instrumentConfig.instrumentLabel, altair)

  def withAltairParameters(
    parameters: Map[AltairMode, AltairParameters]
  ): SpectroscopyModeRow =
    AltairModeRows
      .instrumentConfigWith(instrumentConfig, altair, parameters)
      .fold(copy(missingGuideStar = true)): i =>
        copy(instrumentConfig = i, missingGuideStar = false)

  inline def hasFilter: Boolean = instrumentConfig.hasFilter

  private def isSingleSlit: Boolean =
    focalPlane === FocalPlane.SingleSlit

  private def isSupportedIfu: Boolean =
    focalPlane === FocalPlane.IFU &&
      (instrumentConfig.instrument === Instrument.Ghost ||
        instrumentConfig.instrument === Instrument.Gnirs ||
        instrumentConfig.instrument === Instrument.GmosNorth ||
        instrumentConfig.instrument === Instrument.GmosSouth)

  private def isGmosMos: Boolean =
    focalPlane === FocalPlane.MultipleSlit &&
      (instrumentConfig.instrument === Instrument.GmosNorth ||
        instrumentConfig.instrument === Instrument.GmosSouth)

  private def isFlamingos2Mos: Boolean =
    focalPlane === FocalPlane.MultipleSlit &&
      instrumentConfig.instrument === Instrument.Flamingos2

  private def isMaroonX: Boolean =
    instrumentConfig.instrument === Instrument.MaroonX

  val enabled: Boolean =
    !missingGuideStar &&
      (isSingleSlit || isSupportedIfu || isGmosMos || isFlamingos2Mos || isMaroonX) &&
      SupportedInstruments.contains_(instrumentConfig.instrument) &&
      instrumentConfig.canBeAccepted

  // This `should` always return a `some`, but if the row is wonky for some reason...
  def intervalCenter(cw: Wavelength): Option[CentralWavelength] =
    range(cw)
      .map: interval =>
        interval.lower.pm.value.value + (interval.upper.pm.value.value - interval.lower.pm.value.value) / 2
      .flatMap(pms => Wavelength.fromIntPicometers(pms))
      .map(CentralWavelength(_))

  // Range of wavelengths for this row. It takes the min/max and adjust it for the requested
  // wavelength
  def range(cw: Wavelength): Option[BoundedInterval[Wavelength]] =
    wavelengthInterval(cw)

  def withModeOverridesFor(
    wavelength:   Option[Wavelength],
    profiles:     Option[NonEmptyList[SourceProfile]],
    imageQuality: ImageQuality.Preset
  ): Option[SpectroscopyModeRow] =
    (wavelength, profiles)
      .flatMapN { (w, p) =>
        withModeOverridesFor(w, p, imageQuality)
      }
      .orElse(this.some)

  private def withModeOverridesFor(
    wavelength:   Wavelength,
    profiles:     NonEmptyList[SourceProfile],
    imageQuality: ImageQuality.Preset
  ): Option[SpectroscopyModeRow] =
    intervalCenter(wavelength).flatMap: cw =>
      val newConfig: Option[ItcInstrumentConfig] =
        instrumentConfig.instrument match
          case Instrument.GmosNorth | Instrument.GmosSouth =>
            // In case we have no particular overrides, set ccd with binning calculated
            // from the target
            instrumentConfig match
              case i @ ItcInstrumentConfig
                    .GmosNorthSpectroscopy(grating = grating,
                                           fpu = Some(fpu),
                                           modeOverrides = None
                    ) =>
                i.copy(modeOverrides =
                  InstrumentOverrides
                    .GmosSpectroscopy(
                      cw,
                      GmosCcdMode.Default.Longslit
                        .gmosNorth(profiles, fpu, grating, imageQuality.toImageQuality),
                      DefaultRoi,
                      // The IFU carries the sampling the ITC integrates over (long slit leaves it
                      // empty). The IFU default binning/roi already match the observation's, so
                      // supplying the default analysis lets a reverted IFU config match this row.
                      Option.when(fpu.fpuType === GmosFpuType.Ifu)(GmosIfuAnalysis.Default)
                    )
                    .some
                ).some
              case i @ ItcInstrumentConfig
                    .GmosSouthSpectroscopy(
                      grating = grating,
                      fpu = Some(fpu),
                      modeOverrides = None
                    ) =>
                i.copy(modeOverrides =
                  InstrumentOverrides
                    .GmosSpectroscopy(
                      cw,
                      GmosCcdMode.Default.Longslit
                        .gmosSouth(profiles, fpu, grating, imageQuality.toImageQuality),
                      DefaultRoi,
                      // The IFU carries the sampling the ITC integrates over (long slit leaves it
                      // empty). The IFU default binning/roi already match the observation's, so
                      // supplying the default analysis lets a reverted IFU config match this row.
                      Option.when(fpu.fpuType === GmosFpuType.Ifu)(GmosIfuAnalysis.Default)
                    )
                    .some
                ).some
              // MOS rows use the custom mask's slit width.
              case i @ ItcInstrumentConfig.GmosNorthSpectroscopy(
                    grating = grating,
                    fpu = None,
                    modeOverrides = None,
                    customSlitWidth = Some(slitWidth)
                  ) =>
                i.copy(modeOverrides =
                  InstrumentOverrides
                    .GmosSpectroscopy(
                      cw,
                      GmosCcdMode.Default.Mos(
                        profiles,
                        slitWidth.width,
                        imageQuality.toImageQuality,
                        grating.dispersion,
                        grating.referenceResolution,
                        grating.blazeWavelength,
                        DefaultGmosNorthDetector.pixelSize
                      ),
                      DefaultRoi
                    )
                    .some
                ).some
              case i @ ItcInstrumentConfig.GmosSouthSpectroscopy(
                    grating = grating,
                    fpu = None,
                    modeOverrides = None,
                    customSlitWidth = Some(slitWidth)
                  ) =>
                i.copy(modeOverrides =
                  InstrumentOverrides
                    .GmosSpectroscopy(
                      cw,
                      GmosCcdMode.Default.Mos(
                        profiles,
                        slitWidth.width,
                        imageQuality.toImageQuality,
                        grating.dispersion,
                        grating.referenceResolution,
                        grating.blazeWavelength,
                        DefaultGmosSouthDetector.pixelSize
                      ),
                      DefaultRoi
                    )
                    .some
                ).some
              case i =>
                i.some
          case Instrument.Gnirs                            =>
            instrumentConfig match
              case i: ItcInstrumentConfig.GnirsSpectroscopy =>
                // GNIRS XD coverage spans essentially the full band, so the clipped
                // interval center is a near-constant value regardless of the requested
                // wavelength. Use the user's requested wavelength directly instead,
                // expressed in the H band, which is how a cross-dispersed setting is
                // specified. The user remains free to set any central wavelength
                // afterwards in the advanced configuration.
                val wavelength2Use =
                  if i.filter === GnirsFilter.CrossDispersed then
                    CentralWavelength(GnirsCrossDispersed.toHBandWavelength(wavelength))
                  else cw
                i.copy(modeOverrides =
                  InstrumentOverrides
                    .GnirsSpectroscopy(wavelength2Use, coadds = 1.refined)
                    .some
                ).some
              case i                                        =>
                i.some
          case _                                           => none

      newConfig.map: i =>
        copy(instrumentConfig = i)
}

object SpectroscopyModeRow {

  given ValueConversion[NonNegBigDecimal, BigDecimal] = _.value

  val instrumentConfig: Lens[SpectroscopyModeRow, ItcInstrumentConfig] =
    GenLens[SpectroscopyModeRow](_.instrumentConfig)

  val altair: Lens[SpectroscopyModeRow, Option[AltairMode]] =
    GenLens[SpectroscopyModeRow](_.altair)

  val instrument: Getter[SpectroscopyModeRow, Instrument] =
    instrumentConfig.andThen(ItcInstrumentConfig.instrument)

  val config: Lens[SpectroscopyModeRow, NonEmptyString] =
    GenLens[SpectroscopyModeRow](_.config)

  val instrumentAndConfig: Getter[SpectroscopyModeRow, (Instrument, NonEmptyString)] =
    instrument.zip(config.asGetter)

  val slitWidth: Lens[SpectroscopyModeRow, SlitWidth] =
    GenLens[SpectroscopyModeRow](_.slitWidth)

  val slitLength: Lens[SpectroscopyModeRow, SlitLength] =
    GenLens[SpectroscopyModeRow](_.slitLength)

  val grating: Getter[SpectroscopyModeRow, ItcInstrumentConfig#Grating] =
    instrumentConfig.andThen(ItcInstrumentConfig.grating)

  val fpu: Lens[SpectroscopyModeRow, FocalPlane] =
    GenLens[SpectroscopyModeRow](_.focalPlane)

  val filter: Getter[SpectroscopyModeRow, ItcInstrumentConfig#Filter] =
    instrumentConfig.andThen(ItcInstrumentConfig.filter)

  val resolution: Getter[SpectroscopyModeRow, PosInt] =
    Getter(_.resolution)

  private val placeholderEtm = ItcInstrumentConfig.PlaceholderEtm

  // decoders for instruments are used locally as they are not lawful
  // MOS options carry a custom slit width instead of a builtin FPU; exactly one of the
  // two is present.
  private given Decoder[ItcInstrumentConfig.GmosNorthSpectroscopy] = c =>
    for {
      grating         <- c.downField("grating").as[GmosNorthGrating]
      fpu             <- c.downField("fpu").as[Option[GmosNorthFpu]]
      filter          <- c.downField("filter").as[Option[GmosNorthFilter]]
      customSlitWidth <- c.downField("customSlitWidth").as[Option[GmosCustomSlitWidth]]
    } yield ItcInstrumentConfig
      .GmosNorthSpectroscopy(grating, fpu, filter, placeholderEtm, none, customSlitWidth)

  private given Decoder[ItcInstrumentConfig.GmosSouthSpectroscopy] = c =>
    for {
      grating         <- c.downField("grating").as[GmosSouthGrating]
      fpu             <- c.downField("fpu").as[Option[GmosSouthFpu]]
      filter          <- c.downField("filter").as[Option[GmosSouthFilter]]
      customSlitWidth <- c.downField("customSlitWidth").as[Option[GmosCustomSlitWidth]]
    } yield ItcInstrumentConfig
      .GmosSouthSpectroscopy(grating, fpu, filter, placeholderEtm, none, customSlitWidth)

  private given Decoder[ItcInstrumentConfig.Flamingos2Spectroscopy] = c =>
    for {
      disperser       <- c.downField("disperser").as[Flamingos2Disperser]
      filter          <- c.downField("filter").as[Flamingos2Filter]
      fpu             <- c.downField("fpu").as[Option[Flamingos2Fpu]]
      customSlitWidth <- c.downField("customSlitWidth").as[Option[Flamingos2CustomSlitWidth]]
    } yield ItcInstrumentConfig.Flamingos2Spectroscopy(
      disperser,
      filter,
      fpu,
      none,
      placeholderEtm,
      customSlitWidth
    )

  private given Decoder[ItcInstrumentConfig.GhostIfu] = c =>
    for {
      resolutionMode <- c.downField("resolutionMode").as[GhostResolutionMode]
      binning        <- c.downField("binning").as[GhostBinning]
    } yield
      val red  = ItcInstrumentConfig.GhostIfu.GhostDetector.Red(binning)
      val blue = ItcInstrumentConfig.GhostIfu.GhostDetector.Blue(binning)
      ItcInstrumentConfig.GhostIfu(resolutionMode, 1.refined, placeholderEtm.at, red, blue)

  private given Decoder[ItcInstrumentConfig.GnirsSpectroscopy] = c =>
    for {
      grating <- c.downField("grating").as[GnirsGrating]
      fpuSlit <- c.downField("fpuSlit").as[Option[GnirsFpuSlit]]
      fpuIfu  <- c.downField("fpuIfu").as[Option[GnirsFpuIfu]]
      fpu     <- fpuSlit
                   .map(GnirsFpu.Spectroscopy.Slit(_))
                   .orElse(fpuIfu.map(GnirsFpu.Spectroscopy.Ifu(_)))
                   .toRight(DecodingFailure("GNIRS option has neither fpuSlit nor fpuIfu", c.history))
      filter  <- c.downField("filter").as[GnirsFilter]
      prism   <- c.downField("prism").as[GnirsPrism]
      camera  <- c.downField("camera").as[GnirsCamera]
    } yield ItcInstrumentConfig.GnirsSpectroscopy(
      grating,
      fpu,
      filter,
      prism,
      camera,
      placeholderEtm,
      none,
      none
    )

  private case class ScorpioOption(fpu: ScorpioFpu) derives Decoder

  given Decoder[SpectroscopyModeRow] = c =>
    for {
      name           <- c.downField("name").as[NonEmptyString]
      instrument     <- c.downField("instrument").as[Instrument]
      site           <- c.downField("site").as[Site]
      disperserLabel <- c.downField("disperserLabel").as[NonEmptyString]
      fpuLabel       <- c.downField("fpuLabel").as[NonEmptyString]
      filterLabel    <- c.downField("filterLabel").as[Option[NonEmptyString]]
      focalPlane     <- c.downField("focalPlane").as[FocalPlane]
      capability     <- c.downField("capability").as[Option[SpectroscopyCapability]]
      ao             <- c.downField("adaptiveOptics").as[Boolean]
      λmin           <- c.downField("wavelengthMin").as[Wavelength]
      λmax           <- c.downField("wavelengthMax").as[Wavelength]
      λoptimal       <- c.downField("wavelengthOptimal").as[Wavelength]
      λcoverage      <- c.downField("wavelengthCoverage").as[Wavelength] // It is wavelength in the odb
      resolution     <- c.downField("resolution").as[PosInt]
      slitWidth      <- c.downField("slitWidth").as[Angle]
      slitLength     <- c.downField("slitLength").as[Angle]
      gmosNorth      <- c.downField("gmosNorth").as[Option[ItcInstrumentConfig.GmosNorthSpectroscopy]]
      gmosSouth      <- c.downField("gmosSouth").as[Option[ItcInstrumentConfig.GmosSouthSpectroscopy]]
      flamingos2     <- c.downField("flamingos2").as[Option[ItcInstrumentConfig.Flamingos2Spectroscopy]]
      ghost          <- c.downField("ghost").as[Option[ItcInstrumentConfig.GhostIfu]]
      gnirs          <- c.downField("gnirs").as[Option[ItcInstrumentConfig.GnirsSpectroscopy]]
      scorpio        <- c.downField("scorpio").as[Option[ScorpioOption]]
    } yield gmosNorth
      .orElse(gmosSouth)
      .orElse(flamingos2)
      .orElse(ghost)
      .orElse(gnirs)
      .orElse:
        scorpio.map: s =>
          ItcInstrumentConfig.ScorpioSpectroscopy(s.fpu,
                                                  disperserLabel,
                                                  filterLabel,
                                                  placeholderEtm
          )
      .orElse:
        Option.when(instrument === Instrument.Igrins2):
          ItcInstrumentConfig.Igrins2Spectroscopy(placeholderEtm)
      .orElse:
        Option.when(instrument === Instrument.MaroonX):
          ItcInstrumentConfig.GenericSpectroscopy(
            instrument,
            disperserLabel,
            fpuLabel,
            filterLabel,
            site,
            placeholderEtm
          )
      .map: i =>
        // TODO Maybe a mistake on the phase0 matrix.
        val effectiveSlitLength: Angle =
          if i.instrument === Instrument.MaroonX then slitWidth else slitLength
        SpectroscopyModeRow(
          none,
          i,
          name,
          focalPlane,
          capability,
          ModeAO(ao),
          ModeWavelength(λmin),
          ModeWavelength(λmax),
          ModeWavelength(λoptimal),
          WavelengthDelta(λcoverage.pm),
          resolution,
          SlitLength(ModeSlitSize(effectiveSlitLength)),
          SlitWidth(ModeSlitSize(slitWidth)),
          none
        )
      .getOrElse:
        sys.error:
          s"No instrument specific configuration found for spectroscopy mode row: ${c.focus}"
}

case class SpectroscopyModesMatrix(matrix: List[SpectroscopyModeRow]) derives Eq {
  val ScoreBump   = Rational(1, 2)
  val FilterLimit = Wavelength.fromIntNanometers(650)

  // The instruments that can appear in this matrix, for the UI's instrument filter.
  lazy val instruments: Set[Instrument] =
    matrix.map(_.instrumentConfig.instrument).toSet

  // Retrieves a row by grating and filter from an observing mode.
  def getRowByInstrumentConfig(observingMode: ObservingMode): Option[SpectroscopyModeRow] =
    observingMode match
      case ObservingMode.GmosNorthLongSlit(grating = grating, filter = filter, fpu = fpu)         =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.GmosNorthSpectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = rFpu
                ) =>
              rGrating === grating && rFilter === filter && rFpu === fpu.some
            case _ => false
      case ObservingMode.GmosSouthLongSlit(grating = grating, filter = filter, fpu = fpu)         =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.GmosSouthSpectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = rFpu
                ) =>
              rGrating === grating && rFilter === filter && rFpu === fpu.some
            case _ => false
      case ObservingMode.GmosNorthIfu(grating = grating, filter = filter, fpu = fpu)              =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.GmosNorthSpectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = rFpu
                ) =>
              rGrating === grating && rFilter === filter && rFpu === fpu.fpu.some
            case _ => false
      case ObservingMode.GmosSouthIfu(grating = grating, filter = filter, fpu = fpu)              =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.GmosSouthSpectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = rFpu
                ) =>
              rGrating === grating && rFilter === filter && rFpu === fpu.fpu.some
            case _ => false
      case ObservingMode.Flamingos2LongSlit(disperser = disperser, filter = filter, fpu = fpu)    =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.Flamingos2Spectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = rFpu
                ) =>
              rGrating === disperser && rFilter === filter && rFpu === fpu.some
            case _ => false
      case ObservingMode.Flamingos2Mos(disperser = disperser, filter = filter, customMask = mask) =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.Flamingos2Spectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = None,
                  customSlitWidth = Some(rSlitWidth)
                ) =>
              rGrating === disperser && rFilter === filter && rSlitWidth === mask.slitWidth
            case _ => false
      case ObservingMode.GmosNorthMos(grating = grating, filter = filter, customMask = mask)      =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.GmosNorthSpectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = None,
                  customSlitWidth = Some(rSlitWidth)
                ) =>
              rGrating === grating && rFilter === filter && rSlitWidth === mask.slitWidth
            case _ => false
      case ObservingMode.GmosSouthMos(grating = grating, filter = filter, customMask = mask)      =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.GmosSouthSpectroscopy(
                  grating = rGrating,
                  filter = rFilter,
                  fpu = None,
                  customSlitWidth = Some(rSlitWidth)
                ) =>
              rGrating === grating && rFilter === filter && rSlitWidth === mask.slitWidth
            case _ => false
      case _: ObservingMode.Igrins2LongSlit                                                       =>
        matrix.find: row =>
          row.instrumentConfig match
            case _: ItcInstrumentConfig.Igrins2Spectroscopy => true
            case _                                          => false
      case ObservingMode.ScorpioLongSlit(fpu = fpu)                                               =>
        matrix.find: row =>
          row.instrumentConfig match
            case ItcInstrumentConfig.ScorpioSpectroscopy(fpu = rFpu) => rFpu === fpu
            case _                                                   => false
      case _                                                                                      => none

  def filtered(
    focalPlane:  Option[FocalPlane] = None,
    capability:  Option[SpectroscopyCapability] = None,
    iq:          Option[ImageQuality.Preset] = None,
    wavelength:  Option[Wavelength] = None,
    resolution:  Option[PosInt] = None,
    range:       Option[WavelengthDelta] = None,
    slitLength:  Option[SlitLength] = None,
    declination: Option[Declination] = None,
    instrument:  Option[Instrument] = None
  ): List[SpectroscopyModeRow] = {
    // Long slit and IFU both have observing modes; nod & shuffle does not yet.
    // TODO: Remove when NS is supported.
    def isSupportedGmosFpu(r: SpectroscopyModeRow): Boolean =
      def supported(t: GmosFpuType): Boolean =
        t === GmosFpuType.LongSlit || t === GmosFpuType.Ifu

      r.instrumentConfig match
        // MOS rows have no builtin FPU (custom mask); keep them so they display,
        // while still filtering out built-in NS masks.
        case g: ItcInstrumentConfig.GmosNorthSpectroscopy =>
          g.fpu.fold(true)(f => supported(f.fpuType))
        case g: ItcInstrumentConfig.GmosSouthSpectroscopy =>
          g.fpu.fold(true)(f => supported(f.fpuType))
        case _                                            =>
          true

    // Criteria to filter the modes
    val filter: SpectroscopyModeRow => Boolean = r =>
      // contains the  range in picometers
      val rowRangePM: Option[Int] =
        wavelength.flatMap(r.range(_).map(w => w.upper.pm.value - w.lower.pm.value))

      focalPlane.forall(f => r.focalPlane === f) &&
      isSupportedGmosFpu(r) &&
      r.capability === capability &&
      iq.forall(i => r.ao =!= ModeAO.AO || (i <= ImageQuality.Preset.PointThree)) &&
      wavelength.forall(w => w >= r.λmin.value && w <= r.λmax.value) &&
      resolution.forall(_ <= r.resolution) &&
      (range, rowRangePM).mapN(_.pm.value <= _).forall(identity) &&
      slitLength.forall(_ <= r.slitLength) &&
      declination.forall(r.instrumentConfig.site.inPreferredDeclination) &&
      instrument.forall(_ === r.instrumentConfig.instrument)

    // Calculates a score for each mode for sorting purposes. It is down in Rational space, we may change it to double as we don't really need high precission for this
    val score: SpectroscopyModeRow => Rational = { r =>
      // Difference in wavelength
      val deltaWave: BigDecimal       =
        wavelength
          .map(w => r.λoptimal.value.diff(w).abs.toNanometers.value)
          .getOrElse(BigDecimal(0))
      // Difference in slit width
      val deltaSlitWidth: Rational    =
        iq.map(i =>
          (Rational(r.slitWidth.value.value.toMicroarcseconds, 1000000) -
            i.toImageQuality.toArcSeconds).abs
        ).getOrElse(Rational.zero)
      // Difference in resolution
      val deltaRes: BigDecimal        =
        resolution.foldMap(re => (re.value - r.resolution.value).abs)
      // give a bumpp to non-AO modes (but don't discard them)
      val aoScore: Rational           =
        if (iq.forall(i => r.ao =!= ModeAO.AO || (i <= ImageQuality.Preset.PointThree))) ScoreBump
        else Rational.zero
      // If wavelength > 0.65mu, then prefer settings with a filter to avoid 2nd order contamination
      val filterScore: Rational       =
        (wavelength, FilterLimit)
          .mapN { (w, l) =>
            if (w >= l && r.hasFilter) ScoreBump else Rational.zero
          }
          .getOrElse(Rational.zero)
      // Wavelength match
      val wavelengthScore: BigDecimal = wavelength
        .map(w => w.toNanometers.value.value / (w.toNanometers.value.value + deltaWave))
        .getOrElse(BigDecimal(0))
      // Resolution match
      val resolutionScore: Rational   = resolution
        .map(r => Rational(r.value / (r.value + deltaRes)))
        .getOrElse(Rational.zero)
      // Slit width match to the seeing (the IFU always matches)
      val slitWidthScore              =
        if (r.focalPlane === FocalPlane.IFU)
          Rational.one
        else
          iq.map(i =>
            Rational(
              i.toImageQuality.toArcSeconds / (i.toImageQuality.toArcSeconds + deltaSlitWidth)
            )
          ).getOrElse(Rational.zero)
      aoScore + wavelengthScore + filterScore + resolutionScore + slitWidthScore
    }

    // Best score first. Sorting descending directly (rather than reversing an ascending sort)
    // keeps equally scored rows in matrix order, so a row's Altair copies follow it.
    matrix
      .filter(filter)
      .fproduct(score)
      .sortBy(-_._2)
      .map(_._1)
  }
}

object SpectroscopyModesMatrix {
  val empty: SpectroscopyModesMatrix = SpectroscopyModesMatrix(Nil)
}
