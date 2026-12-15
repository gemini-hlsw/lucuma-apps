// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import eu.timepit.refined.cats.*
import explore.model.enums.ConfigurationMode
import explore.model.enums.WavelengthUnits
import explore.modes.ItcInstrumentConfig
import lucuma.catalog.BlindOffsetRejection
import lucuma.core.enums.*
import lucuma.core.math.BoundedInterval
import lucuma.core.math.BoundedInterval.*
import lucuma.core.math.BrightnessValue
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDelta
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ElevationRange
import lucuma.core.model.ImageQuality
import lucuma.core.model.Semester
import lucuma.core.model.SpectralDefinition
import lucuma.core.model.TelluricType
import lucuma.core.model.UnnormalizedSED
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.syntax.display.*
import lucuma.core.util.Display
import lucuma.core.validation.InputValidSplitEpi
import lucuma.itc.GraphType
import lucuma.schemas.model.BasicConfiguration
import lucuma.ui.display.given

import java.text.DecimalFormat

trait DisplayImplicits:
  given Display[ArcType] =
    Display.byShortName:
      case ArcType.Empty   => "Empty"
      case ArcType.Full    => "Full"
      case ArcType.Partial => "Partial"

  given Display[AttachmentType] =
    Display.by(_.shortName, _.longName)

  given Display[Site] =
    Display.byShortName(_.shortName)

  given Display[BlindOffsetRejection] =
    Display.byShortName:
      case BlindOffsetRejection.TooBright           => "too bright"
      case BlindOffsetRejection.TooFaint            => "too faint"
      case BlindOffsetRejection.NoMagnitudeEstimate => "no magnitude estimate"

  given Display[TelluricType] =
    Display.byShortName:
      case TelluricType.NoTelluric => "None"
      case other                   => other.tag

  given Display[TacGroup] =
    Display.byShortName(_.label)

  given Display[TacCategory] =
    Display.byShortName(_.label)

  given Display[TooActivation] =
    Display.byShortName(_.label)

  given Display[SchedulingMode] = Display.byShortName:
    case SchedulingMode.Unconstrained   => "Unconstrained"
    case SchedulingMode.NoSplitting     => "No Splitting"
    case SchedulingMode.Uninterruptible => "Uninterruptible"

  given Display[ConsiderForBand3] = Display.byShortName:
    case ConsiderForBand3.Unset         => "Not Selected"
    case ConsiderForBand3.Consider      => "Yes"
    case ConsiderForBand3.DoNotConsider => "No"

  given Display[Band] =
    Display.by(_.shortName, _.longName)

  given Display[ImagingCapability] =
    Display.byShortName:
      case ImagingCapability.Speckle   => "Speckle"
      case ImagingCapability.WideField => "Wide Field"

  given Display[SpectroscopyCapability] =
    Display.byShortName:
      case SpectroscopyCapability.NodAndShuffle => "Nod & Shuffle"
      case SpectroscopyCapability.Polarimetry   => "Polarimetry"
      case SpectroscopyCapability.Coronagraphy  => "Coronagraphy"

  given Display[FocalPlane] = Display.byShortName:
    case FocalPlane.SingleSlit   => "Single Slit"
    case FocalPlane.MultipleSlit => "Multiple Slits"
    case FocalPlane.IFU          => "IFU"

  given Display[ScienceMode] = Display.byShortName:
    case ScienceMode.Imaging      => "Imaging"
    case ScienceMode.Spectroscopy => "Spectroscopy"

  given Display[ConfigurationMode] = Display.byShortName:
    case ConfigurationMode.Spectroscopy => "Spectroscopy"
    case ConfigurationMode.Imaging      => "Imaging"
    case ConfigurationMode.Visitor      => "Visitor"
    case ConfigurationMode.Keck         => "Keck"
    case ConfigurationMode.Subaru       => "Subaru"

  given Display[WavelengthUnits] = Display.byShortName(_.symbol)

  given Display[ConstraintSet] = Display.byShortName: cs =>
    val wv = if (cs.waterVapor === WaterVapor.Wet) "" else s" ${cs.waterVapor.label}"
    val er = cs.elevationRange match {
      case ElevationRange.ByAirMass(min, max)
          if min === ElevationRange.ByAirMass.DefaultMin && max === ElevationRange.ByAirMass.DefaultMax =>
        ""
      case ElevationRange.ByAirMass(min, max) if min === ElevationRange.ByAirMass.DefaultMin     =>
        f" AM<${max.value}%.1f"
      case ElevationRange.ByAirMass(min, max) if max === ElevationRange.ByAirMass.DefaultMax     =>
        f" ${min.value}%.1f<AM"
      case ElevationRange.ByAirMass(min, max)                                                    =>
        f" ${min.value}%.1f<AM<${max.value}%.1f"
      case ElevationRange.ByHourAngle(min, max) if min === ElevationRange.ByHourAngle.DefaultMin =>
        f" HA<${max.value}%.1f"
      case ElevationRange.ByHourAngle(min, max) if max === ElevationRange.ByHourAngle.DefaultMax =>
        f" ${min.value}%.1f<HA"
      case ElevationRange.ByHourAngle(min, max)                                                  =>
        f" ${min.value}%.1f<HA<${max.value}%.1f"
    }

    s"${cs.imageQuality.toImageQuality.label} ${cs.cloudExtinction.toCloudExtinction.label} ${cs.skyBackground.label}$wv$er"

  given Display[BrightnessValue] = Display.byShortName: x =>
    val f = new DecimalFormat("#.###")
    // We don't want scientific notation to kick in for magnitude units.
    // We assume it's magnitudes when x.abs >= 0.00001, since other units are usually
    // expressed in the order of e-18 or e-19.
    // We could make the format depend on the units, but that may be confusing for users
    // in case they want to type the value and then change the units.
    // Very large values (> 10000) are also forced into scientific notation.
    if (x.value.value.abs >= 0.00001 && x.value.value.abs <= 10000)
      f.format(x.value).replace("-0", "0")
    else
      InputValidSplitEpi.bigDecimalWithScientificNotation.reverseGet(x.value.value)

  given Display[StellarLibrarySpectrum] = Display.byShortName(_.sedSpectrum)

  import UnnormalizedSED.*
  given Display[UnnormalizedSED] = Display.byShortName:
    case StellarLibrary(librarySpectrum)          => librarySpectrum.shortName
    case CoolStarModel(temperature)               => s"Cool Star (${temperature.temperature.value} °K)"
    case Galaxy(galaxySpectrum)                   => galaxySpectrum.shortName
    case Planet(planetSpectrum)                   => planetSpectrum.shortName
    case Quasar(quasarSpectrum)                   => quasarSpectrum.shortName
    case HIIRegion(hiiRegionSpectrum)             => hiiRegionSpectrum.shortName
    case PlanetaryNebula(planetaryNebulaSpectrum) => planetaryNebulaSpectrum.shortName
    case PowerLaw(index)                          => s"Power Law ($index)"
    case BlackBody(temperature)                   => s"Black Body (${temperature.value} °K)"
    case UserDefined(_)                           => "User Defined"
    case UserDefinedAttachment(aid)               => s"User Defined (Attachment $aid)"

  given displaySpectralDefinition[T]: Display[SpectralDefinition[T]] = Display.byShortName:
    case SpectralDefinition.BandNormalized(Some(band), _) => band.shortName
    case SpectralDefinition.BandNormalized(_, _)          => "No SED"
    case SpectralDefinition.EmissionLines(_, _)           => "Emission Lines"

  given Display[GmosBinning] = Display.by(_.shortName, _.longName)

  given Display[GmosXBinning] = Display.by(_.shortName, _.longName)

  given Display[GmosYBinning] = Display.by(_.shortName, _.longName)

  given Display[GmosNorthGrating] = Display.byShortName(_.longName)

  given Display[GmosSouthGrating] = Display.byShortName(_.longName)

  given Display[GmosNorthFilter] = Display.by(_.shortName, _.longName)

  given Display[GmosSouthFilter] = Display.by(_.shortName, _.longName)

  given Display[GmosCustomSlitWidth] = Display.by(_.shortName, _.longName)

  given Display[GmosMosAcquisitionType] = Display.byShortName(_.tag)

  given Display[GmosNorthFpu] = Display.byShortName(_.longName)

  given Display[GmosSouthFpu] = Display.byShortName(_.longName)

  given Display[GmosAmpReadMode] =
    Display.by(_.shortName, _.longName)

  given Display[GmosAmpGain] = Display.by(_.shortName, _.longName)

  export lucuma.ui.display.given_Display_GmosRoi

  given Display[CalibrationSetType] = Display.byShortName(_.name)

  given Display[GcalContinuum] = Display.by(_.shortName, _.longName)

  given Display[GcalArc] = Display.by(_.shortName, _.longName)

  given Display[GcalFilter] = Display.by(_.shortName, _.longName)

  given Display[GcalShutter] = Display.by(_.shortName, _.longName)

  given Display[GcalDiffuser] = Display.by(_.shortName, _.longName)

  given Display[DaytimeCalibrationSets.ReadMode] =
    Display.by(r => s"${r.readMode.longName}, ${r.gain.shortName}",
               r => s"${r.readMode.longName}, ${r.gain.longName} Gain"
    )

  given Display[DaytimeCalibrationSets.Binning] =
    Display.byShortName(b => s"${b.x.shortName} x ${b.y.shortName}")

  given Display[FilterType] = Display.byShortName:
    case FilterType.BroadBand     => "Broad Band"
    case FilterType.NarrowBand    => "Narrow Band"
    case FilterType.Combination   => "Combination"
    case FilterType.Spectroscopic => "Spectroscopic"
    case FilterType.Engineering   => "Engineering"

  given Display[Flamingos2Disperser] = Display.by(_.shortName, _.longName)

  given Display[Flamingos2Filter] = Display.by(_.shortName, _.longName)

  given Display[Flamingos2Fpu] = Display.by(_.shortName, _.longName)

  given Display[Flamingos2CustomSlitWidth] = Display.by(_.shortName, _.longName)

  given Display[Flamingos2ReadMode] = Display.by(_.shortName.capitalize, _.longName)

  given Display[Flamingos2Decker] = Display.by(_.shortName, _.longName)

  given Display[Flamingos2Reads] = Display.by(_.reads.toString, _.longName)

  given Display[MultipleFiltersMode] = Display.byShortName:
    case MultipleFiltersMode.Grouped     => "Grouped"
    case MultipleFiltersMode.Interleaved => "Interleaved"

  given Display[SequenceType] = Display.byShortName:
    case SequenceType.Acquisition => "Acquisition"
    case SequenceType.Science     => "Science"

  given Display[ScienceSubtype] = Display.byShortName:
    case ScienceSubtype.Classical          => "Classical"
    case ScienceSubtype.DirectorsTime      => "Director's Time"
    case ScienceSubtype.FastTurnaround     => "Fast Turnaround"
    case ScienceSubtype.LargeProgram       => "Large Program"
    case ScienceSubtype.PoorWeather        => "Poor Weather"
    case ScienceSubtype.Queue              => "Queue"
    case ScienceSubtype.DemoScience        => "Demo Science"
    case ScienceSubtype.SystemVerification => "System Verification"

  given Display[SubaruCallForProposalsType] = Display.byShortName(_.tag.capitalize)

  private def formatWavelength(units: WavelengthUnits, q: Wavelength) =
    units match
      case WavelengthUnits.Angstroms   =>
        val v = q.toAngstroms.value.value.setScale(0, BigDecimal.RoundingMode.DOWN)
        "%.0f".format(v)
      case WavelengthUnits.Nanometers  =>
        val v = q.toNanometers.value.value.setScale(1, BigDecimal.RoundingMode.DOWN)
        "%.1f".format(v)
      case WavelengthUnits.Micrometers =>
        val v = q.toMicrometers.value.value.setScale(3, BigDecimal.RoundingMode.DOWN)
        "%.3f".format(v)

  def wavelengthDisplay(units: WavelengthUnits): Display[Wavelength] =
    Display.byShortName(formatWavelength(units, _))

  def wavelengthIntervalDisplay(units: WavelengthUnits): Display[BoundedInterval[Wavelength]] =
    Display.byShortName: interval =>
      List(interval.lower, interval.upper)
        .map(formatWavelength(units, _))
        .mkString(" - ")

  def wavelengthDeltaDisplay(units: WavelengthUnits): Display[WavelengthDelta] =
    Display.byShortName: delta =>
      units match
        case WavelengthUnits.Angstroms   =>
          val v = delta.toAngstroms.value.value.setScale(0, BigDecimal.RoundingMode.DOWN)
          "%.0f".format(v)
        case WavelengthUnits.Nanometers  =>
          val v = delta.toNanometers.value.value.setScale(1, BigDecimal.RoundingMode.DOWN)
          "%.1f".format(v)
        case WavelengthUnits.Micrometers =>
          val v = delta.toMicrometers.value.value.setScale(3, BigDecimal.RoundingMode.DOWN)
          "%.3f".format(v)

  given Display[CatalogName] = Display.byShortName:
    case CatalogName.Simbad   => "SIMBAD"
    case CatalogName.Gaia     => "GAIA"
    case CatalogName.Import   => "IMPORT"
    case CatalogName.Telluric => "TELLURIC"

  given Display[Semester] = Display.by(_.formatShort, _.format)

  given Display[RoleType] = Display.byShortName:
    case RoleType.Pi    => "Principal Investigator"
    case RoleType.NGO   => "NGO"
    case RoleType.Staff => "Staff"
    case RoleType.Admin => "Administrator"

  given Display[GraphType] = Display.byShortName:
    case GraphType.SignalGraph      => "Signal"
    case GraphType.SignalPixelGraph => "Pixel"
    case GraphType.S2NGraph         => "S/N"

  given Display[FixedGridShape] = Display.byShortName:
    case FixedGridShape.TwoByTwo       => "2×2"
    case FixedGridShape.TwoByTwoCenter => "2×2 + center"
    case FixedGridShape.ThreeByThree   => "3×3"

  given Display[ScienceBand] = Display.byShortName:
    case ScienceBand.Band1 => "Band-1"
    case ScienceBand.Band2 => "Band-2"
    case ScienceBand.Band3 => "Band-3"
    case ScienceBand.Band4 => "Band-4"

  given Display[EducationalStatus] = Display.byShortName:
    case EducationalStatus.PhD              => "PhD"
    case EducationalStatus.GradStudent      => "Grad Student"
    case EducationalStatus.UndergradStudent => "Undergrad Student"
    case EducationalStatus.Other            => "Other"

  given Display[Gender] = Display.byShortName:
    case Gender.Male         => "Male"
    case Gender.Female       => "Female"
    case Gender.Other        => "Other"
    case Gender.NotSpecified => "Not Specified"

  given Display[ProgramUserRole] = Display.by(
    {
      case ProgramUserRole.Pi               => "PI"
      case ProgramUserRole.Coi              => "CoI (full-access)"
      case ProgramUserRole.CoiRO            => "CoI (read-only)"
      case ProgramUserRole.SupportPrimary   => "Principal Support"
      case ProgramUserRole.SupportSecondary => "Additional Support"
      case ProgramUserRole.External         => "Data Only"
    },
    {
      case ProgramUserRole.Pi               => "Principal Investigator"
      case ProgramUserRole.Coi              => "Full-Access Co-Investigator"
      case ProgramUserRole.CoiRO            => "Read-Only Co-Investigator"
      case ProgramUserRole.SupportPrimary   => "Principal Support"
      case ProgramUserRole.SupportSecondary => "Additional Support"
      case ProgramUserRole.External         => "Data Only User"
    }
  )

  // The long name matches the prefix used by the instrument column of the modes tables.
  given Display[Instrument] = Display.byShortName(_.longName)

  given Display[ItcInstrumentConfig] = Display.byShortName:
    case ItcInstrumentConfig.GmosNorthSpectroscopy(grating = grating, fpu = fpu) =>
      s"GMOS-N ${grating.shortName} ${fpu.fold("Custom Mask")(_.shortName)}"
    case ItcInstrumentConfig.GmosSouthSpectroscopy(grating = grating, fpu = fpu) =>
      s"GMOS-S ${grating.shortName} ${fpu.fold("Custom Mask")(_.shortName)}"
    case _                                                                       =>
      s"Unsupported configuration"

  // TODO This code seems to be duplicated between observe an explore, we should unify.
  // See observe/web/client-model/src/main/scala/observe/ui/model/ObsSummary.scala
  given Display[BasicConfiguration] = Display.byShortName:
    case BasicConfiguration.GmosNorthLongSlit(grating, filter, fpu, cwl)           =>
      val cwvStr    = "%.0fnm".format(cwl.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-N ${grating.shortName} @ $cwvStr $filterStr ${fpu.shortName}"
    case BasicConfiguration.GmosSouthLongSlit(grating, filter, fpu, cwl)           =>
      val cwvStr    = "%.0fnm".format(cwl.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-S ${grating.shortName} @ $cwvStr $filterStr ${fpu.shortName}"
    case BasicConfiguration.GmosNorthIfu(grating, filter, fpu, cwl)                =>
      val cwvStr    = "%.0fnm".format(cwl.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-N ${grating.shortName} @ $cwvStr $filterStr ${fpu.shortName}"
    case BasicConfiguration.GmosSouthIfu(grating, filter, fpu, cwl)                =>
      val cwvStr    = "%.0fnm".format(cwl.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-S ${grating.shortName} @ $cwvStr $filterStr ${fpu.shortName}"
    case BasicConfiguration.GmosNorthMos(grating, filter, slitWidth, cwl)          =>
      val cwvStr    = "%.0fnm".format(cwl.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-N MOS ${grating.shortName} @ $cwvStr $filterStr ${slitWidth.shortName}"
    case BasicConfiguration.GmosSouthMos(grating, filter, slitWidth, cwl)          =>
      val cwvStr    = "%.0fnm".format(cwl.value.toNanometers)
      val filterStr = filter.fold("None")(_.shortName)
      s"GMOS-S MOS ${grating.shortName} @ $cwvStr $filterStr ${slitWidth.shortName}"
    case BasicConfiguration.GmosNorthImaging(filters)                              =>
      val filterStr = filters.map(_.shortName).toList.mkString(", ")
      s"GMOS-N Imaging $filterStr"
    case BasicConfiguration.GmosSouthImaging(filters)                              =>
      val filterStr = filters.map(_.shortName).toList.mkString(", ")
      s"GMOS-S Imaging $filterStr"
    case BasicConfiguration.Flamingos2LongSlit(disperser, _, fpu)                  =>
      s"Flamingos2 ${disperser.shortName} ${fpu.shortName}"
    case BasicConfiguration.Flamingos2Mos(disperser, _, slitWidth)                 =>
      s"Flamingos2 MOS ${disperser.shortName} ${slitWidth.shortName}"
    case BasicConfiguration.Flamingos2Imaging(filters)                             =>
      val filterStr = filters.map(_.shortName).toList.mkString(", ")
      s"Flamingos2 Imaging $filterStr"
    case BasicConfiguration.GnirsImaging(filters, camera)                          =>
      // GNIRS <CAM> <FILTER LIST>-band imaging <IF Altair AO:mode>
      // For example:
      // GNIRS SB J/H/K-band imaging
      // GNIRS LB K-band imaging AO:LGS+P1
      val filterStr = filters.map(_.shortName).toList.mkString(", ")
      s"GNIRS Imaging ${camera.shortName} $filterStr"
    case BasicConfiguration.Igrins2LongSlit                                        =>
      s"IGRINS-2"
    case BasicConfiguration.GhostIfu(resolutionMode = rm)                          =>
      s"GHOST IFU ${rm.shortName}"
    case BasicConfiguration.ScorpioLongSlit(fpu)                                   =>
      s"SCORPIO ${fpu.shortName}"
    case BasicConfiguration.ScorpioImaging                                         =>
      "SCORPIO Imaging"
    case BasicConfiguration.GnirsSpectroscopy(_, fpu, prism, grating, camera, cwl) =>
      // GNIRS <CAM> <GRATING> @ <WAVELENGTH> <PRISM IF NOT MIRROR> <FPU> <IF Altair AO:mode>
      // For example:
      // GNIRS SB 32 l/mm @ 2.23um 1" slit
      // GNIRS SB 32 l/mm @ 2.23um SXD 0.30" slit
      // GNIRS LB 111 l/mm @ 1.67um LR-IFU AO:NGS
      // GNIRS LB 111 l/mm @ 1.67um SXD 0.15" slit AO:LGS
      val prismSummary: String      = prism match
        case GnirsPrism.Mirror => ""
        case p                 => s" ${p.shortName}"
      val wavelengthSummary: String = f"${cwl.value.toMicrometers.value}%.2fµm"
      val fpuSummary: String        = fpu match
        case GnirsFpu.Spectroscopy.Slit(s) => s"${s.shortName} slit"
        case GnirsFpu.Spectroscopy.Ifu(i)  => i.shortName
      s"GNIRS ${camera.shortName} ${grating.longName} @ $wavelengthSummary$prismSummary $fpuSummary"
    case BasicConfiguration.Visitor(mode, _, _, _)                                 =>
      mode.shortName
    case BasicConfiguration.KeckExchange(keckInstrument, _)                        =>
      s"Keck Exchange: ${keckInstrument.longName}"
    case BasicConfiguration.SubaruExchange(subaruInstrument, _)                    =>
      s"Subaru Exchange: ${subaruInstrument.longName}"
    case BasicConfiguration.DaytimeCalibration(calibrationInstrument)              =>
      s"Daytime Calibration (${calibrationInstrument.shortName})"

  // The guider selector entry; summaries use the shorter `altairSummaryLabel` instead.
  def altairModeLabel(mode: AltairMode): String = s"Altair ${mode.shortName}"

  def altairSummaryLabel(mode: AltairMode): String = s"AO:${mode.shortName}"

  // Altair is not part of the observing mode, so it is appended to the mode's summary.
  def withAltairSuffix(summary: String, altairMode: Option[AltairMode]): String =
    (summary :: altairMode.map(altairSummaryLabel).toList).mkString(" ")

  def configurationSummary(
    configuration: BasicConfiguration,
    altairMode:    Option[AltairMode]
  ): String =
    withAltairSuffix(configuration.shortName, altairMode)

  given Display[WavelengthOrder] = Display.byShortName:
    case WavelengthOrder.Increasing => "Increasing"
    case WavelengthOrder.Decreasing => "Decreasing"

  given Display[GroupStatus] = Display.byShortName:
    case GroupStatus.Empty         => "Empty"
    case GroupStatus.Pending       => "Not started"
    case GroupStatus.Ongoing       => "In progress"
    case GroupStatus.Complete      => "Complete"
    case GroupStatus.Unschedulable => "Can't complete"

object display extends DisplayImplicits
