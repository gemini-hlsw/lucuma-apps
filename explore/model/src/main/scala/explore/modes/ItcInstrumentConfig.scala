// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.modes

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.implicits.*
import eu.timepit.refined.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.*
import lucuma.core.enums.*
import lucuma.core.math.Angle
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.ImageQuality
import lucuma.core.model.SourceProfile
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.binning
import lucuma.core.model.sequence.gmos.binning.DefaultGmosNorthDetector
import lucuma.core.model.sequence.gmos.binning.DefaultGmosSouthDetector
import lucuma.core.model.sequence.gmos.longslit.DefaultAmpCount
import lucuma.core.model.sequence.gmos.longslit.DefaultAmpGain
import lucuma.core.model.sequence.gmos.longslit.DefaultAmpReadMode
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.NewType
import lucuma.core.util.TimeSpan
import lucuma.itc.AltairParameters
import lucuma.refined.*
import lucuma.schemas.model.CentralWavelength
import monocle.Focus
import monocle.Getter
import monocle.Lens

sealed trait ItcInstrumentConfig derives Eq:
  def instrument: Instrument

  def instrumentLabel: String = instrument.longName

  type Grating
  val grating: Grating
  def gratingDisplay: Display[Grating]
  def gratingStr: String = gratingDisplay.shortName(grating)
  def filterStr: String

  type FPU
  val fpu: FPU

  type Filter
  val filter: Filter

  val site: Site

  def hasFilter: Boolean

  val mode: ScienceMode

  type Override
  def modeOverrides: Option[Override] = None

  // Used by the modes tables to replace the exposure time mode in the ITC config when the user changes it in the UI.
  // GHOST NOTE: For GHOST, this will set both ETMs (one for each arm) to the same value.
  def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig

  // The wavelength at which S/N will be measured. Usually comes from the ExposureTimeMode,
  // but GHOST has to be different
  def signalToNoiseAt: Wavelength

  // Inidactes if this variant requires an ITC result.
  def needsItc: Boolean = true

  // Whether the requirements etm is compatible with this mode.
  def acceptsEtm(etm: Option[ExposureTimeMode]): Boolean = true

  def canBeAccepted: Boolean = true

  // Altair parameters come from a guide star: the observation's in the ITC tiles, or the one AGS
  // finds for the Altair rows of the modes tables.
  def withAltair(altair: Option[AltairParameters]): ItcInstrumentConfig = this

  def altairMode: Option[AltairMode] = None

  // The modes tables have no explicit read mode, so a configuration only equals its table row
  // without one.
  def withoutExplicitReadMode: ItcInstrumentConfig = this

  // GMOS imaging only: resets the ccd mode to the one the ODB defaults to for these targets, so
  // ITC results match those of an observation created from this configuration.
  def withDefaultCcdMode(
    profiles:     NonEmptyList[SourceProfile],
    imageQuality: ImageQuality
  ): ItcInstrumentConfig = this

  def withCcdMode(ccdMode: Option[GmosCcdMode]): ItcInstrumentConfig = this

  // Equal up to the Altair guide star: the observation's star and the one the modes table finds
  // for its rows may differ slightly, but they describe the same mode.
  // Likewise for the GMOS imaging ccd mode, which the modes table derives from the targets and
  // image quality, so it changes with them.
  def sameModeAs(other: ItcInstrumentConfig): Boolean =
    withAltair(none).withCcdMode(none) === other.withAltair(none).withCcdMode(none) &&
      altairMode === other.altairMode

object ItcInstrumentConfig:

  /**
   * The read mode to give the ITC, the same the ODB gives it for its own calculation so that both
   * report the same S/N: in time and count mode the explicit one or else the one `auto` picks for
   * the exposure time. In signal to noise mode the ITC selects the read mode itself and `ignored`
   * only fills the input.
   */
  private def itcReadMode[R](
    exposureTimeMode: ExposureTimeMode,
    explicitReadMode: Option[R],
    ignored:          R
  )(auto: TimeSpan => R): R =
    ExposureTimeMode.timeAndCount
      .getOption(exposureTimeMode)
      .fold(ignored)(timeAndCount => explicitReadMode.getOrElse(auto(timeAndCount.time)))

  /**
   * The default GMOS imaging ccd mode, as calculated by the ODB: the spatial binning (capped at 2)
   * of each target, minimized over the asterism and used for both axes.
   */
  def defaultGmosImagingCcdMode(
    profiles:     NonEmptyList[SourceProfile],
    imageQuality: ImageQuality,
    pixelScale:   Angle
  ): GmosCcdMode                                             =
    val bin: GmosYBinning =
      profiles
        .map(binning.spatialBinning(_, imageQuality, pixelScale))
        .minimumBy(_.count.value)
    GmosCcdMode(GmosXBinning(bin.value), bin, DefaultAmpCount, DefaultAmpGain, DefaultAmpReadMode)
  def altairModeOf(parameters: AltairParameters): AltairMode =
    parameters match
      case AltairParameters.Ngs(_, _, _) => AltairMode.Ngs
      case AltairParameters.Lgs(_, _)    => AltairMode.Lgs
      case AltairParameters.LgsP1        => AltairMode.LgsP1

  // GMOS suporta a total wavelength range of 360-1030 nm
  // https://www.gemini.edu/instrumentation/gmos
  // the center is 360 + (1030 - 360) / 2 = 695
  val GmosFallbackCW: CentralWavelength =
    CentralWavelength(Wavelength.fromIntNanometers(695).get)

  // Used when decoding the spectroscopy and imaging modes tables since there is not yet an ETM
  val PlaceholderEtm: ExposureTimeMode =
    ExposureTimeMode.SignalToNoiseMode(SignalToNoise.Max, Wavelength.Min)

  // Likewise for coadds: the modes table carries no exposure time mode, and the
  // placeholder above is signal-to-noise, which does not support coadds.
  val PlaceholderCoadds: PosInt = 1.refined

  case class GmosNorthSpectroscopy(
    grating:                    GmosNorthGrating,
    fpu:                        Option[GmosNorthFpu],
    filter:                     Option[GmosNorthFilter],
    exposureTimeMode:           ExposureTimeMode,
    override val modeOverrides: Option[InstrumentOverrides.GmosSpectroscopy],
    customSlitWidth:            Option[GmosCustomSlitWidth] = None // for MOS
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = GmosNorthGrating
    type Filter   = Option[GmosNorthFilter]
    type FPU      = Option[GmosNorthFpu]
    type Override = InstrumentOverrides.GmosSpectroscopy

    val gratingDisplay: Display[Grating] = Display.byShortName(_.shortName)
    val filterStr: String                = filter.fold("none")(_.shortName)
    val instrument                       = Instrument.GmosNorth
    val site                             = Site.GN
    val hasFilter                        = filter.isDefined
    val mode                             = ScienceMode.Spectroscopy

    // An IFU row is labeled with its aperture, since two of them differ only by which
    // pseudo-slits are in the light path. Long slit and MOS keep the plain instrument name.
    override def instrumentLabel: String =
      fpu
        .filter(_.fpuType === GmosFpuType.Ifu)
        .fold(instrument.longName): f =>
          s"${instrument.longName} ${f.shortName}"

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class GmosSouthSpectroscopy(
    grating:                    GmosSouthGrating,
    fpu:                        Option[GmosSouthFpu],
    filter:                     Option[GmosSouthFilter],
    exposureTimeMode:           ExposureTimeMode,
    override val modeOverrides: Option[InstrumentOverrides.GmosSpectroscopy],
    customSlitWidth:            Option[GmosCustomSlitWidth] = None // for MOS
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = GmosSouthGrating
    type Filter   = Option[GmosSouthFilter]
    type FPU      = Option[GmosSouthFpu]
    type Override = InstrumentOverrides.GmosSpectroscopy
    val gratingDisplay: Display[Grating] = Display.byShortName(_.shortName)
    val filterStr: String                = filter.fold("none")(_.shortName)
    val instrument                       = Instrument.GmosSouth
    val site                             = Site.GS
    val hasFilter                        = filter.isDefined
    val mode                             = ScienceMode.Spectroscopy

    // An IFU row is labeled with its aperture, since two of them differ only by which
    // pseudo-slits are in the light path.  Long slit and MOS keep the plain instrument name.
    override def instrumentLabel: String =
      fpu
        .filter(_.fpuType === GmosFpuType.Ifu)
        .fold(instrument.longName): f =>
          s"${instrument.longName} ${f.shortName}"

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class GmosNorthImaging(
    filter:           GmosNorthFilter,
    exposureTimeMode: ExposureTimeMode,
    ccdMode:          Option[GmosCcdMode] = None
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = Unit
    type Filter   = GmosNorthFilter
    type FPU      = Unit
    type Override = Unit

    val gratingDisplay: Display[Grating] = Display.byShortName(_ => "")
    val filterStr: String                = filter.shortName
    val instrument                       = Instrument.GmosNorth
    val site                             = Site.GN
    val hasFilter                        = true
    val mode                             = ScienceMode.Imaging
    val grating: Grating                 = ()
    val fpu: FPU                         = ()

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    override def withDefaultCcdMode(
      profiles:     NonEmptyList[SourceProfile],
      imageQuality: ImageQuality
    ): ItcInstrumentConfig =
      copy(ccdMode =
        defaultGmosImagingCcdMode(profiles, imageQuality, DefaultGmosNorthDetector.pixelSize).some
      )

    override def withCcdMode(ccdMode: Option[GmosCcdMode]): ItcInstrumentConfig =
      copy(ccdMode = ccdMode)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class GmosSouthImaging(
    filter:           GmosSouthFilter,
    exposureTimeMode: ExposureTimeMode,
    ccdMode:          Option[GmosCcdMode] = None
  ) extends ItcInstrumentConfig derives Eq {

    type Grating  = Unit
    type Filter   = GmosSouthFilter
    type FPU      = Unit
    type Override = Unit
    val gratingDisplay: Display[Grating] = Display.byShortName(_ => "")
    val filterStr: String                = filter.shortName
    val instrument                       = Instrument.GmosSouth
    val site                             = Site.GS
    val hasFilter                        = true
    val mode                             = ScienceMode.Imaging
    val grating: Grating                 = ()
    val fpu: FPU                         = ()

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    override def withDefaultCcdMode(
      profiles:     NonEmptyList[SourceProfile],
      imageQuality: ImageQuality
    ): ItcInstrumentConfig =
      copy(ccdMode =
        defaultGmosImagingCcdMode(profiles, imageQuality, DefaultGmosSouthDetector.pixelSize).some
      )

    override def withCcdMode(ccdMode: Option[GmosCcdMode]): ItcInstrumentConfig =
      copy(ccdMode = ccdMode)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class Flamingos2Spectroscopy(
    grating:          Flamingos2Disperser,
    filter:           Flamingos2Filter,
    fpu:              Option[Flamingos2Fpu],
    explicitReadMode: Option[Flamingos2ReadMode],
    exposureTimeMode: ExposureTimeMode,
    customSlitWidth:  Option[Flamingos2CustomSlitWidth] = None // for MOS
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = Flamingos2Disperser
    type Filter   = Flamingos2Filter
    type FPU      = Option[Flamingos2Fpu]
    type Override = Unit
    val gratingDisplay: Display[Grating] = Display.byShortName(_.shortName)
    val filterStr: String                = filter.shortName
    val instrument                       = Instrument.Flamingos2
    val site                             = Site.GS
    val hasFilter                        = true
    val mode                             = ScienceMode.Spectroscopy

    def readMode: Flamingos2ReadMode =
      itcReadMode(exposureTimeMode, explicitReadMode, Flamingos2ReadMode.Bright)(
        Flamingos2ReadMode.auto(ScienceMode.Spectroscopy, _)
      )

    override def withoutExplicitReadMode: ItcInstrumentConfig =
      copy(explicitReadMode = none)

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class Flamingos2Imaging(
    filter:           Flamingos2Filter,
    exposureTimeMode: ExposureTimeMode,
    explicitReadMode: Option[Flamingos2ReadMode] = None
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = Unit
    type Filter   = Flamingos2Filter
    type FPU      = Unit
    type Override = Unit

    val gratingDisplay: Display[Grating] = Display.byShortName(_ => "")
    val filterStr: String                = filter.shortName
    val instrument                       = Instrument.Flamingos2
    val site                             = Site.GS
    val hasFilter                        = true
    val mode                             = ScienceMode.Imaging
    val grating: Grating                 = ()
    val fpu: FPU                         = ()

    def readMode: Flamingos2ReadMode =
      itcReadMode(exposureTimeMode, explicitReadMode, Flamingos2ReadMode.Bright)(
        Flamingos2ReadMode.auto(ScienceMode.Imaging, _)
      )

    override def withoutExplicitReadMode: ItcInstrumentConfig =
      copy(explicitReadMode = none)

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class GhostIfu(
    resolutionMode:  GhostResolutionMode,
    stepCount:       PosInt,
    signalToNoiseAt: Wavelength,
    redDetector:     GhostIfu.GhostDetector.Red,
    blueDetector:    GhostIfu.GhostDetector.Blue
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = Unit
    type Filter   = Unit
    type FPU      = Unit
    type Override = Unit

    val modeStr = resolutionMode match
      case GhostResolutionMode.High     => "HR"
      case GhostResolutionMode.Standard => "SR"

    val grating                          = ()
    val filter                           = ()
    val fpu: Unit                        = ()
    val gratingDisplay: Display[Grating] = Display.byShortName(_ => "Echelle")
    val filterStr: String                = "none"
    val instrument                       = Instrument.Ghost
    // This is for the modes table, and binning is always the same for both detectors there.
    override def instrumentLabel: String =
      s"${instrument.longName} $modeStr IFU"
    val site                             = Site.GS
    val hasFilter                        = false
    val mode                             = ScienceMode.Spectroscopy

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      val tAndC = ExposureTimeMode.timeAndCount.getOption(etm)
      GhostIfu.signalToNoiseAt.replace(etm.at)(
        GhostIfu.blueTimeAndCount.replace(tAndC)(
          GhostIfu.redTimeAndCount.replace(tAndC)(this)
        )
      )
  }

  object GhostIfu:
    val resolutionMode: Lens[GhostIfu, GhostResolutionMode] =
      Focus[GhostIfu](_.resolutionMode)

    val signalToNoiseAt: Lens[GhostIfu, Wavelength] =
      Focus[GhostIfu](_.signalToNoiseAt)
    case class GhostDetector(
      timeAndCount: Option[ExposureTimeMode.TimeAndCountMode],
      readMode:     GhostReadMode,
      binning:      GhostBinning
    ) derives Eq

    object GhostDetector:
      val timeAndCount: Lens[GhostDetector, Option[ExposureTimeMode.TimeAndCountMode]] =
        Focus[GhostDetector](_.timeAndCount)

      object Red extends NewType[GhostDetector]:
        def apply(
          timeAndCount: Option[ExposureTimeMode.TimeAndCountMode],
          readMode:     GhostReadMode,
          binning:      GhostBinning
        ): Red                                =
          Red(GhostDetector(timeAndCount, readMode, binning))
        // constructor used by spectroscopy modes matrix decoder
        def apply(binning: GhostBinning): Red =
          Red(GhostDetector(none, GhostReadMode.DefaultRed, binning))
      type Red = Red.Type

      object Blue extends NewType[GhostDetector]:
        def apply(
          timeAndCount: Option[ExposureTimeMode.TimeAndCountMode],
          readMode:     GhostReadMode,
          binning:      GhostBinning
        ): Blue                                =
          Blue(GhostDetector(timeAndCount, readMode, binning))
        // constructor used by spectroscopy modes matrix decoder
        def apply(binning: GhostBinning): Blue =
          Blue(GhostDetector(none, GhostReadMode.DefaultBlue, binning))
      type Blue = Blue.Type

    val redDetector: Lens[GhostIfu, GhostDetector.Red] =
      Focus[GhostIfu](_.redDetector)

    val blueDetector: Lens[GhostIfu, GhostDetector.Blue] =
      Focus[GhostIfu](_.blueDetector)

    val redTimeAndCount: Lens[GhostIfu, Option[ExposureTimeMode.TimeAndCountMode]] =
      redDetector.andThen(GhostDetector.Red.Value).andThen(GhostDetector.timeAndCount)

    val blueTimeAndCount: Lens[GhostIfu, Option[ExposureTimeMode.TimeAndCountMode]] =
      blueDetector.andThen(GhostDetector.Blue.Value).andThen(GhostDetector.timeAndCount)

  // Igrins2 is a static instrument with no configurable grating, filter, or FPU.
  case class Igrins2Spectroscopy(exposureTimeMode: ExposureTimeMode) extends ItcInstrumentConfig
      derives Eq {
    type Grating  = NonEmptyString
    type Filter   = Option[NonEmptyString]
    type FPU      = NonEmptyString
    type Override = Unit
    val grating: NonEmptyString          = "HK".refined
    val filter: Option[NonEmptyString]   = none
    val fpu: NonEmptyString              = "0.33\"".refined
    val gratingDisplay: Display[Grating] = Display.byShortName(_.value)
    val filterStr: String                = "none"
    val instrument                       = Instrument.Igrins2
    val site                             = Site.GN
    val hasFilter                        = true
    val mode                             = ScienceMode.Spectroscopy

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class GpiSpectroscopy(
    grating:          GpiDisperser,
    filter:           GpiFilter,
    exposureTimeMode: ExposureTimeMode
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = GpiDisperser
    type Filter   = GpiFilter
    type FPU      = Unit
    type Override = Unit
    val gratingDisplay: Display[Grating] = Display.byShortName(_.shortName)
    val filterStr: String                = filter.shortName
    val fpu                              = ()
    val instrument                       = Instrument.Gpi
    val site                             = Site.GN
    val hasFilter                        = true
    val mode                             = ScienceMode.Spectroscopy

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  extension (camera: GnirsCamera)
    private def focalLengthLabel: String = camera.pixelScale match
      case GnirsPixelScale.PixelScale_0_05 => "LC"
      case GnirsPixelScale.PixelScale_0_15 => "SC"

  case class GnirsSpectroscopy(
    grating:                    GnirsGrating,
    fpu:                        GnirsFpu,
    filter:                     GnirsFilter,
    prism:                      GnirsPrism,
    camera:                     GnirsCamera,
    exposureTimeMode:           ExposureTimeMode,
    override val modeOverrides: Option[InstrumentOverrides.GnirsSpectroscopy],
    altair:                     Option[AltairParameters]
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = GnirsGrating
    type Filter   = GnirsFilter
    type FPU      = GnirsFpu
    type Override = InstrumentOverrides.GnirsSpectroscopy
    val gratingDisplay: Display[Grating] = Display.byShortName(_.shortName)
    val filterStr: String                = filter.shortName
    val instrument                       = Instrument.Gnirs
    val site                             = Site.GN
    val hasFilter                        = true
    val mode                             = ScienceMode.Spectroscopy

    def readMode: GnirsReadMode =
      itcReadMode(exposureTimeMode,
                  modeOverrides.flatMap(_.explicitReadMode),
                  GnirsReadMode.Bright
      )(
        GnirsReadMode.auto(ScienceMode.Spectroscopy, _)
      )

    override def withoutExplicitReadMode: ItcInstrumentConfig =
      copy(modeOverrides = modeOverrides.map(_.copy(explicitReadMode = none)))

    // IFU rows are labeled with the IFU resolution ("LR IFU" / "HR IFU"); slit
    // rows with the camera ("SC" / "LC").
    private val ifuOrCameraStr: String = fpu match
      case GnirsFpu.Spectroscopy.Ifu(ifu) =>
        ifu match
          case GnirsFpuIfu.LowResolution  => "LR IFU"
          case GnirsFpuIfu.HighResolution => "HR IFU"
      case _                              =>
        camera.focalLengthLabel

    override def instrumentLabel: String =
      s"${instrument.longName} $ifuOrCameraStr"

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    override def withAltair(altair: Option[AltairParameters]): ItcInstrumentConfig =
      copy(altair = altair)

    override def altairMode: Option[AltairMode] = altair.map(ItcInstrumentConfig.altairModeOf)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  case class GnirsImaging(
    filter:           GnirsFilter,
    camera:           GnirsCamera,
    exposureTimeMode: ExposureTimeMode,
    coadds:           PosInt,
    altair:           Option[AltairParameters],
    explicitReadMode: Option[GnirsReadMode] = None
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = Unit
    type Filter   = GnirsFilter
    type FPU      = Unit
    type Override = Unit

    val gratingDisplay: Display[Grating] = Display.byShortName(_ => "")
    val filterStr: String                = filter.shortName
    val instrument                       = Instrument.Gnirs
    val site                             = Site.GN
    val hasFilter                        = true
    val mode                             = ScienceMode.Imaging
    val grating: Grating                 = ()
    val fpu: FPU                         = ()

    override def instrumentLabel: String =
      s"${instrument.longName} ${camera.focalLengthLabel}"

    def readMode: GnirsReadMode =
      itcReadMode(exposureTimeMode, explicitReadMode, GnirsReadMode.Bright)(
        GnirsReadMode.auto(ScienceMode.Imaging, _)
      )

    override def withoutExplicitReadMode: ItcInstrumentConfig =
      copy(explicitReadMode = none)

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    override def withAltair(altair: Option[AltairParameters]): ItcInstrumentConfig =
      copy(altair = altair)

    override def altairMode: Option[AltairMode] = altair.map(ItcInstrumentConfig.altairModeOf)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at
  }

  // Used for imaging instruments (Alopeke, Zorro)
  case class GenericImaging(
    i:           Instrument,
    filterLabel: NonEmptyString, // not an enum just a label
    site:        Site,
    capability:  Option[ImagingCapability]
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = Unit
    type Filter   = NonEmptyString
    type FPU      = Unit
    type Override = Unit

    val gratingDisplay: Display[Grating] = Display.byShortName(_ => "")
    val filterStr: String                = filterLabel.value
    val filter: Filter                   = filterLabel
    val grating: Grating                 = ()
    val fpu: FPU                         = ()
    val instrument                       = i
    val hasFilter                        = true
    val mode                             = ScienceMode.Imaging

    override def instrumentLabel: String =
      capability.fold(instrument.longName): c =>
        val caps = c.label.split(' ').map(_.capitalize).mkString(" ")
        s"${instrument.longName} - $caps"

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig = this

    val signalToNoiseAt: Wavelength = Wavelength.Min

    override def needsItc: Boolean = false

    override def acceptsEtm(etm: Option[ExposureTimeMode]): Boolean =
      etm.exists:
        case _: ExposureTimeMode.TimeAndCountMode => true
        case _                                    => false
  }

  // SCORPIO has no ITC yet. The ODB copies the requirements exposure time mode into every
  // channel, and only accepts time and count.
  case class ScorpioSpectroscopy(
    fpu:              ScorpioFpu,
    disperserLabel:   NonEmptyString,
    filterLabel:      Option[NonEmptyString],
    exposureTimeMode: ExposureTimeMode
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = NonEmptyString
    type Filter   = Option[NonEmptyString]
    type FPU      = ScorpioFpu
    type Override = Unit
    val gratingDisplay: Display[Grating] = Display.byShortName(_.value)
    val filterStr: String                = filterLabel.fold("none")(_.value)
    val grating: Grating                 = disperserLabel
    val filter: Filter                   = filterLabel
    val instrument                       = Instrument.Scorpio
    val site                             = Site.GS
    val hasFilter                        = filterLabel.isDefined
    val mode                             = ScienceMode.Spectroscopy

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at

    override def needsItc: Boolean = false

    override def acceptsEtm(etm: Option[ExposureTimeMode]): Boolean =
      etm.exists:
        case _: ExposureTimeMode.TimeAndCountMode => true
        case _                                    => false
  }

  // Used for spectroscopy instruments (MaroonX)
  case class GenericSpectroscopy(
    i:                Instrument,
    disperserLabel:   NonEmptyString,
    fpuLabel:         NonEmptyString,
    filterLabel:      Option[NonEmptyString],
    site:             Site,
    exposureTimeMode: ExposureTimeMode
  ) extends ItcInstrumentConfig derives Eq {
    type Grating  = NonEmptyString
    type Filter   = Option[NonEmptyString]
    type FPU      = NonEmptyString
    type Override = Unit
    val gratingDisplay: Display[Grating] = Display.byShortName(_.value.capitalize)
    val filterStr: String                = filterLabel.fold("none")(_.value)
    val grating: Grating                 = disperserLabel
    val filter: Filter                   = filterLabel
    val fpu: FPU                         = fpuLabel
    val instrument                       = i
    val hasFilter                        = filterLabel.isDefined
    val mode                             = ScienceMode.Spectroscopy

    def setSingleExposureTimeMode(etm: ExposureTimeMode): ItcInstrumentConfig =
      copy(exposureTimeMode = etm)

    val signalToNoiseAt: Wavelength = exposureTimeMode.at

    override def needsItc: Boolean = false

    override def acceptsEtm(etm: Option[ExposureTimeMode]): Boolean =
      etm.exists:
        case _: ExposureTimeMode.TimeAndCountMode => true
        case _                                    => false
  }

  val instrument: Getter[ItcInstrumentConfig, Instrument] =
    Getter[ItcInstrumentConfig, Instrument](_.instrument)

  def grating: Getter[ItcInstrumentConfig, ItcInstrumentConfig#Grating] =
    Getter[ItcInstrumentConfig, ItcInstrumentConfig#Grating](_.grating)

  def filter: Getter[ItcInstrumentConfig, ItcInstrumentConfig#Filter] =
    Getter[ItcInstrumentConfig, ItcInstrumentConfig#Filter](_.filter)
