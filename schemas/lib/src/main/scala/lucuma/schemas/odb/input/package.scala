// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb.input

import cats.Functor
import cats.effect.Clock
import cats.syntax.all.*
import clue.data.Input
import clue.data.syntax.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosBigDecimal
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.ArcType
import lucuma.core.enums.Band
import lucuma.core.enums.GmosNorthFpu
import lucuma.core.enums.GmosSouthFpu
import lucuma.core.enums.Instrument
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.*
import lucuma.core.math.BrightnessUnits.*
import lucuma.core.math.dimensional.*
import lucuma.core.model.*
import lucuma.core.model.ExposureTimeMode.*
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigAlongSlit
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.flamingos2.Flamingos2AcquisitionMode
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask
import lucuma.core.model.sequence.ghost.GhostDetector
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.model.sequence.gmos.GmosGratingConfig
import lucuma.core.model.sequence.gnirs.GnirsAcquisitionMirrorMode
import lucuma.core.model.sequence.gnirs.GnirsAcquisitionMode
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsFocus
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.util.*
import lucuma.itc.ItcGhostDetector
import lucuma.odb.data.AltairConfiguration
import lucuma.schemas.ObservationDB.Enums.GroupConstraintViolationCode
import lucuma.schemas.ObservationDB.Enums.PartnerLinkType
import lucuma.schemas.ObservationDB.Enums.PosAngleConstraintMode
import lucuma.schemas.ObservationDB.Enums.TelluricTag
import lucuma.schemas.ObservationDB.Scalars.AttachmentId
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.BasicConfiguration
import lucuma.schemas.model.DaytimeCalibrationSet
import lucuma.schemas.model.DaytimeCalibrationSetup
import lucuma.schemas.model.GmosNodAndShuffleOption
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.model.TelescopeConfigGenerator

import scala.annotation.targetName
import scala.collection.immutable.SortedMap

def clientTimeNow[F[_]: Clock: Functor]: F[Input[Timestamp]] =
  Timestamp.timestampNow[F].map(_.assign)

extension (id: Observation.Id)
  def toWhereObservation: WhereObservation         =
    WhereObservation(id = WhereOrderObservationId(EQ = id.assign).assign)
  def toObservationEditInput: ObservationEditInput =
    ObservationEditInput(observationId = id.assign)

extension (ids: List[Observation.Id])
  @targetName("ObservationId_toWhereObservation")
  def toWhereObservation: WhereObservation =
    WhereObservation(id = WhereOrderObservationId(IN = ids.assign).assign)

extension (id: Program.Id)
  def toWhereProgram: WhereProgram                 =
    WhereProgram(id = WhereOrderProgramId(EQ = id.assign).assign)
  def toProgramEditInput: ProgramEditInput         =
    ProgramEditInput(programId = id.assign)
  @targetName("ProgramId_toWhereObservation")
  def toWhereObservation: WhereObservation         =
    WhereObservation(program = toWhereProgram.assign)
  @targetName("ProgramId_toObservationEditInput")
  def toObservationEditInput: ObservationEditInput =
    ObservationEditInput(programId = id.assign)
  @targetName("ProgramId_ToWhereTarget")
  def toWhereTarget: WhereTarget                   =
    WhereTarget(program = toWhereProgram.assign)
  def toTargetEditInput: TargetEditInput           =
    TargetEditInput(programId = id.assign)
  def toGroupEditInput: GroupEditInput             =
    GroupEditInput(programId = id.assign)

extension (id: ProgramNote.Id)
  def toWhereProgramNote: WhereProgramNote =
    WhereProgramNote(id = WhereOrderProgramNoteId(EQ = id.assign).assign)

extension (id: ProgramUser.Id)
  def toWhereProgramUser: WhereProgramUser  =
    WhereProgramUser(id = WhereOrderProgramUserId(EQ = id.assign).assign)
  def toDeleteInput: DeleteProgramUserInput =
    DeleteProgramUserInput(programUserId = id)

extension (id: Target.Id)
  def toWhereTarget: WhereTarget =
    WhereTarget(id = WhereOrderTargetId(EQ = id.assign).assign)

extension (ids: List[Target.Id])
  def toWhereTargets: WhereTarget =
    WhereTarget(OR = ids.map(_.toWhereTarget).assign)

extension (id: ConfigurationRequest.Id)
  def toWhereConfigurationRequest: WhereConfigurationRequest =
    WhereConfigurationRequest(id = WhereOrderConfigurationRequestId(EQ = id.assign).assign)

extension (ids: List[ConfigurationRequest.Id])
  def toWhereConfigurationRequest: WhereConfigurationRequest =
    WhereConfigurationRequest(id = WhereOrderConfigurationRequestId(IN = ids.assign).assign)

extension (a: Angle)
  def toInput: AngleInput =
    AngleInput.Microarcseconds(a.toMicroarcseconds)

extension (w: Wavelength)
  def toInput: WavelengthInput =
    WavelengthInput.Picometers(w.toPicometers.value)

extension (info: CatalogInfo)
  def toInput: CatalogInfoInput =
    CatalogInfoInput(info.catalog.assign, info.id.assign, info.objectType.orIgnore)

extension (ra: RightAscension)
  def toInput: RightAscensionInput =
    RightAscensionInput.Microseconds(ra.toHourAngle.toMicroseconds)

extension (dec: Declination)
  def toInput: DeclinationInput =
    DeclinationInput.Microarcseconds(dec.toAngle.toMicroarcseconds)

extension (pm: ProperMotion)
  def toInput: ProperMotionInput =
    ProperMotionInput(
      ra = ProperMotionComponentInput.MicroarcsecondsPerYear(pm.ra.μasy.value),
      dec = ProperMotionComponentInput.MicroarcsecondsPerYear(pm.dec.μasy.value)
    )

extension (rv: RadialVelocity)
  def toInput: RadialVelocityInput =
    RadialVelocityInput.MetersPerSecond(rv.rv.value)

extension (p: Parallax)
  def toInput: ParallaxInput =
    ParallaxInput.Microarcseconds(p.μas.value.value)

extension (u: UnnormalizedSED)
  def toInput: UnnormalizedSedInput =
    u match
      case UnnormalizedSED.StellarLibrary(librarySpectrum)          =>
        UnnormalizedSedInput.StellarLibrary(librarySpectrum)
      case UnnormalizedSED.CoolStarModel(temperature)               =>
        UnnormalizedSedInput.CoolStar(temperature)
      case UnnormalizedSED.Galaxy(galaxySpectrum)                   =>
        UnnormalizedSedInput.Galaxy(galaxySpectrum)
      case UnnormalizedSED.Planet(planetSpectrum)                   =>
        UnnormalizedSedInput.Planet(planetSpectrum)
      case UnnormalizedSED.Quasar(quasarSpectrum)                   =>
        UnnormalizedSedInput.Quasar(quasarSpectrum)
      case UnnormalizedSED.HIIRegion(hiiRegionSpectrum)             =>
        UnnormalizedSedInput.HiiRegion(hiiRegionSpectrum)
      case UnnormalizedSED.PlanetaryNebula(planetaryNebulaSpectrum) =>
        UnnormalizedSedInput.PlanetaryNebula(planetaryNebulaSpectrum)
      case UnnormalizedSED.PowerLaw(index)                          =>
        UnnormalizedSedInput.PowerLaw(index)
      case UnnormalizedSED.BlackBody(temperature)                   =>
        UnnormalizedSedInput.BlackBodyTempK(temperature.value)
      case UnnormalizedSED.UserDefined(fluxDensities)               =>
        UnnormalizedSedInput.FluxDensities:
          fluxDensities.toSortedMap.toList
            .map:
              case (wavelength, value) => (wavelength, PosBigDecimal.from(value).toOption)
            .collect:
              case (wavelength, Some(value)) => FluxDensity(wavelength.toInput, value.value)
      case UnnormalizedSED.UserDefinedAttachment(attachmentId)      =>
        UnnormalizedSedInput.FluxDensitiesAttachment(attachmentId)

extension (bs: SortedMap[Band, BrightnessMeasure[Integrated]])
  @targetName("IntegratedBrightnessMap_toInput")
  def toInput: List[BandBrightnessIntegratedInput] =
    bs.toList.map { case (band, measure) =>
      BandBrightnessIntegratedInput(
        band = band,
        value = measure.value.value.value.assign,
        units = Measure.unitsTagged.get(measure).assign,
        error = measure.error.map(_.value.value).orIgnore
      )
    }

extension (bs: SortedMap[Band, BrightnessMeasure[Surface]])
  @targetName("SurfaceBrightnessMap_toInput")
  def toInput: List[BandBrightnessSurfaceInput] =
    bs.toList.map { case (band, measure) =>
      BandBrightnessSurfaceInput(
        band = band,
        value = measure.value.value.value.assign,
        units = Measure.unitsTagged.get(measure).assign,
        error = measure.error.map(_.value.value).orIgnore
      )
    }

extension (b: SpectralDefinition.BandNormalized[Integrated])
  def toInput: BandNormalizedIntegratedInput =
    BandNormalizedIntegratedInput(
      sed = b.sed.map(_.toInput).orUnassign,
      brightnesses = b.brightnesses.toInput.assign
    )

extension (b: SpectralDefinition.BandNormalized[Surface])
  def toInput: BandNormalizedSurfaceInput =
    BandNormalizedSurfaceInput(
      sed = b.sed.map(_.toInput).orUnassign,
      brightnesses = b.brightnesses.toInput.assign
    )

extension (lines: SortedMap[Wavelength, EmissionLine[Integrated]])
  @targetName("IntegratedEmissionLineMap_toInput")
  def toInput: List[EmissionLineIntegratedInput] =
    lines.toList.map { case (wavelength, line) =>
      EmissionLineIntegratedInput(
        wavelength = wavelength.toInput,
        lineWidth = PosBigDecimal.unsafeFrom(line.lineWidth.value.value.value).assign,
        lineFlux = LineFluxIntegratedInput(
          PosBigDecimal.unsafeFrom(line.lineFlux.value.value.value),
          Measure.unitsTagged.get(line.lineFlux)
        ).assign
      )
    }

extension (lines: SortedMap[Wavelength, EmissionLine[Surface]])
  @targetName("SurfaceEmissionLineMap_toInput")
  def toInput: List[EmissionLineSurfaceInput] =
    lines.toList.map { case (wavelength, line) =>
      EmissionLineSurfaceInput(
        wavelength = wavelength.toInput,
        lineWidth = PosBigDecimal.unsafeFrom(line.lineWidth.value.value.value).assign,
        lineFlux = LineFluxSurfaceInput(
          PosBigDecimal.unsafeFrom(line.lineFlux.value.value.value),
          Measure.unitsTagged.get(line.lineFlux)
        ).assign
      )
    }

extension (fdc: FluxDensityContinuumMeasure[Integrated])
  def toInput: FluxDensityContinuumIntegratedInput = FluxDensityContinuumIntegratedInput(
    value = fdc.value.value.value,
    units = Measure.unitsTagged.get(fdc)
  )

extension (fdc: FluxDensityContinuumMeasure[Surface])
  def toInput: FluxDensityContinuumSurfaceInput = FluxDensityContinuumSurfaceInput(
    value = fdc.value.value.value,
    units = Measure.unitsTagged.get(fdc)
  )

extension (e: SpectralDefinition.EmissionLines[Integrated])
  def toInput: EmissionLinesIntegratedInput =
    EmissionLinesIntegratedInput(
      lines = e.lines.toInput.assign,
      fluxDensityContinuum = e.fluxDensityContinuum.toInput.assign
    )

extension (e: SpectralDefinition.EmissionLines[Surface])
  def toInput: EmissionLinesSurfaceInput =
    EmissionLinesSurfaceInput(
      lines = e.lines.toInput.assign,
      fluxDensityContinuum = e.fluxDensityContinuum.toInput.assign
    )

extension (s: SpectralDefinition[Integrated])
  def toInput: SpectralDefinitionIntegratedInput =
    s match
      case b @ SpectralDefinition.BandNormalized(_, _) =>
        SpectralDefinitionIntegratedInput.BandNormalized(b.toInput)
      case e @ SpectralDefinition.EmissionLines(_, _)  =>
        SpectralDefinitionIntegratedInput.EmissionLines(e.toInput)

extension (s: SpectralDefinition[Surface])
  def toInput: SpectralDefinitionSurfaceInput =
    s match
      case b @ SpectralDefinition.BandNormalized(_, _) =>
        SpectralDefinitionSurfaceInput.BandNormalized(b.toInput)
      case e @ SpectralDefinition.EmissionLines(_, _)  =>
        SpectralDefinitionSurfaceInput.EmissionLines(e.toInput)

extension (s: SourceProfile)
  def toInput: SourceProfileInput =
    s match
      case SourceProfile.Point(definition)          =>
        SourceProfileInput.Point(definition.toInput)
      case SourceProfile.Uniform(definition)        =>
        SourceProfileInput.Uniform(definition.toInput)
      case SourceProfile.Gaussian(fwhm, definition) =>
        SourceProfileInput.Gaussian(GaussianInput(fwhm.toInput.assign, definition.toInput.assign))

extension (p: PosAngleConstraint)
  def toInput: PosAngleConstraintInput =
    p match
      case PosAngleConstraint.Fixed(angle)               =>
        PosAngleConstraintInput(
          mode = PosAngleConstraintMode.Fixed.assign,
          angle = angle.toInput.assign
        )
      case PosAngleConstraint.AllowFlip(angle)           =>
        PosAngleConstraintInput(
          mode = PosAngleConstraintMode.AllowFlip.assign,
          angle = angle.toInput.assign
        )
      case PosAngleConstraint.ParallacticOverride(angle) =>
        PosAngleConstraintInput(
          mode = PosAngleConstraintMode.ParallacticOverride.assign,
          angle = angle.toInput.assign
        )
      case PosAngleConstraint.AverageParallactic         =>
        PosAngleConstraintInput(
          mode = PosAngleConstraintMode.AverageParallactic.assign
        )
      case PosAngleConstraint.Unbounded                  =>
        PosAngleConstraintInput(mode = PosAngleConstraintMode.Unbounded.assign)

extension (a: AltairConfiguration)
  def toInput: AltairInput =
    AltairInput(
      mode = a.mode,
      fieldLens = a.explicitFieldLens.orUnassign,
      cassRotator = a.cassRotator.assign,
      ndFilter = a.ndFilter.assign
    )

extension (ts: TimeSpan) def toInput: TimeSpanInput = TimeSpanInput.Microseconds(ts.toMicroseconds)

extension (a: GroupConstraints.And)
  /** Every field, so that the ODB replaces all of an AND group's constraints. */
  def toInput: AndGroupConstraintsInput =
    AndGroupConstraintsInput(
      ordered = a.ordered.assign,
      minimumInterval = a.minimumInterval.map(_.toInput).orUnassign,
      maximumInterval = a.maximumInterval.map(_.toInput).orUnassign,
      strictIntervals = a.strictIntervals.assign,
      sameNight = a.sameNight.assign,
      minimumObservationsPerNight = a.minimumObservationsPerNight.orUnassign,
      maximumObservationsPerNight = a.maximumObservationsPerNight.orUnassign
    )

extension (c: GroupConstraints)
  /**
   * Every field of the constraints' kind. Given for a group of the other kind, it converts the
   * group.
   */
  def toInput: GroupConstraintsInput =
    c.fold(
      a => GroupConstraintsInput.And(a.toInput),
      o => GroupConstraintsInput.Or(OrGroupConstraintsInput(o.minimumRequired))
    )

extension (e: Either[Group.Id, Observation.Id])
  def toInput: GroupElementInput =
    e.fold(GroupElementInput.GroupId(_), GroupElementInput.ObservationId(_))

extension (n: ObservingNight)
  def toInput: ObservingNightInput = ObservingNightInput(n.site, n.toLocalDate)

extension (w: GroupConstraintViolation.Waivable)
  /** The violation's kind, and the element or night where it happened. */
  def toInput: GroupConstraintViolationInput =
    import GroupConstraintViolation.Waivable.*
    def atElement(code: GroupConstraintViolationCode, e: Either[Group.Id, Observation.Id]) =
      GroupConstraintViolationInput(code, element = e.toInput.assign)
    def onNight(code: GroupConstraintViolationCode, n: ObservingNight)                     =
      GroupConstraintViolationInput(code, night = n.toInput.assign)
    w match
      case Order(e)                       => atElement(GroupConstraintViolationCode.Order, e)
      case MinimumInterval(e)             => atElement(GroupConstraintViolationCode.MinimumInterval, e)
      case MaximumInterval(e)             => atElement(GroupConstraintViolationCode.MaximumInterval, e)
      case RejectedElement(e)             => atElement(GroupConstraintViolationCode.RejectedElement, e)
      case SameNight(n)                   => onNight(GroupConstraintViolationCode.SameNight, n)
      case ObservationsPerNightMinimum(n) =>
        onNight(GroupConstraintViolationCode.ObservationsPerNightMinimum, n)
      case ObservationsPerNightMaximum(n) =>
        onNight(GroupConstraintViolationCode.ObservationsPerNightMaximum, n)

extension (etm: ExposureTimeMode)
  def toInput: ExposureTimeModeInput = etm match
    case TimeAndCountMode(time, count, at) =>
      ExposureTimeModeInput.TimeAndCount(
        TimeAndCountExposureTimeModeInput(
          count = count,
          time = time.toInput,
          at = at.toInput
        )
      )
    case SignalToNoiseMode(value, at)      =>
      ExposureTimeModeInput.SignalToNoise(
        SignalToNoiseExposureTimeModeInput(value = value, at = at.toInput)
      )

extension (pl: PartnerLink)
  def toInput: PartnerLinkInput =
    pl match
      case PartnerLink.HasGeminiPartner(p)   =>
        PartnerLinkInput(geminiPartner = p.assign)
      case PartnerLink.HasExchangePartner(p) =>
        PartnerLinkInput(exchangePartner = p.assign)
      case PartnerLink.HasNonPartner         =>
        PartnerLinkInput(linkType = PartnerLinkType.HasNonPartner.assign)
      case PartnerLink.HasUnspecifiedPartner =>
        PartnerLinkInput(linkType = PartnerLinkType.HasUnspecifiedPartner.assign)

extension [A](arc: Arc[A])
  def arcType: ArcType = arc match
    case Arc.Empty()       => ArcType.Empty
    case Arc.Full()        => ArcType.Full
    case Arc.Partial(_, _) => ArcType.Partial

extension (raArc: Arc[RightAscension])
  def toInput: RightAscensionArcInput = RightAscensionArcInput(
    `type` = raArc.arcType,
    start = Arc.start.getOption(raArc).map(_.toInput).orUnassign,
    end = Arc.end.getOption(raArc).map(_.toInput).orUnassign
  )

extension (decArc: Arc[Declination])
  def toInput: DeclinationArcInput = DeclinationArcInput(
    `type` = decArc.arcType,
    start = Arc.start.getOption(decArc).map(_.toInput).orUnassign,
    end = Arc.end.getOption(decArc).map(_.toInput).orUnassign
  )

extension (region: Region)
  def toInput: RegionInput = RegionInput(
    rightAscensionArc = region.raArc.toInput.assign,
    declinationArc = region.decArc.toInput.assign
  )

extension (sidereal: Target.Sidereal)
  def toInput: SiderealInput = SiderealInput(
    ra = sidereal.tracking.baseCoordinates.ra.toInput.assign,
    dec = sidereal.tracking.baseCoordinates.dec.toInput.assign,
    epoch = Epoch.fromString.reverseGet(sidereal.tracking.epoch).assign,
    properMotion = sidereal.tracking.properMotion.map(_.toInput).orIgnore,
    radialVelocity = sidereal.tracking.radialVelocity.map(_.toInput).orIgnore,
    parallax = sidereal.tracking.parallax.map(_.toInput).orIgnore,
    catalogInfo = sidereal.catalogInfo.map(_.toInput).orIgnore
  )

  def toTargetPropertiesInput: TargetPropertiesInput =
    TargetPropertiesInput(
      name = sidereal.name.assign,
      sidereal = toInput.assign,
      sourceProfile = sidereal.sourceProfile.toInput.assign
    )

  def toCreateTargetInput(programId: Program.Id): CreateTargetInput =
    CreateTargetInput(
      programId = programId.assign,
      SET = toTargetPropertiesInput
    )

extension (nonsidereal: Target.Nonsidereal)
  def toInput: NonsiderealInput = NonsiderealInput(
    keyType = nonsidereal.ephemerisKey.keyType.assign,
    // will trigger an API error if des is empty (which it shouldn't be), but better than crashing here
    des = NonEmptyString.from(nonsidereal.ephemerisKey.des).toOption.orIgnore
  )

  def toTargetPropertiesInput: TargetPropertiesInput =
    TargetPropertiesInput(
      name = nonsidereal.name.assign,
      nonsidereal = toInput.assign,
      sourceProfile = nonsidereal.sourceProfile.toInput.assign
    )

  def toCreateTargetInput(programId: Program.Id): CreateTargetInput =
    CreateTargetInput(
      programId = programId.assign,
      SET = toTargetPropertiesInput
    )

extension (too: Target.Opportunity)
  def toInput: OpportunityInput =
    OpportunityInput(
      region = too.region.toInput.assign
    )

  def toTargetPropertiesInput: TargetPropertiesInput =
    TargetPropertiesInput(
      name = too.name.assign,
      opportunity = toInput.assign,
      sourceProfile = too.sourceProfile.toInput.assign
    )

  def toCreateTargetInput(programId: Program.Id): CreateTargetInput =
    CreateTargetInput(
      programId = programId.assign,
      SET = toTargetPropertiesInput
    )

extension (t: Target)
  def toCreateTargetInput(programId: Program.Id): CreateTargetInput =
    t match
      case s: Target.Sidereal    => s.toCreateTargetInput(programId)
      case n: Target.Nonsidereal => n.toCreateTargetInput(programId)
      case o: Target.Opportunity => o.toCreateTargetInput(programId)

  def toTargetPropertiesInput: TargetPropertiesInput =
    t match
      case s: Target.Sidereal    => s.toTargetPropertiesInput
      case n: Target.Nonsidereal => n.toTargetPropertiesInput
      case o: Target.Opportunity => o.toTargetPropertiesInput

extension (d: WavelengthDither)
  def toInput: WavelengthDitherInput =
    WavelengthDitherInput.Picometers(d.toPicometers.value)

extension [A](o: Offset.Component[A])
  def toInput: OffsetComponentInput =
    OffsetComponentInput.Microarcseconds(o.toAngle.toMicroarcseconds)

extension (o: Offset) def toInput: OffsetInput = OffsetInput(o.p.toInput, o.q.toInput)

extension (ns: GmosNodAndShuffleOption)
  def toInput: GmosNodAndShuffleConfigInput = GmosNodAndShuffleConfigInput(
    explicitTelescopeConfigA = ns.explicitTelescopeConfigA.map(_.toInput).orUnassign,
    explicitTelescopeConfigB = ns.explicitTelescopeConfigB.map(_.toInput).orUnassign,
    explicitUseElectronicOffsetting = ns.explicitUseElectronicOffsetting.orUnassign,
    explicitShuffleOffset = ns.explicitShuffleOffset.orUnassign,
    explicitTimePerPosition = ns.explicitTimePerPosition.map(_.toInput).orUnassign,
    explicitShuffleCycles = ns.explicitShuffleCycles.orUnassign
  )

extension (a: ObservingMode.GmosNorthLongSlit.Acquisition)
  def toInput: GmosNorthLongSlitAcquisitionInput = GmosNorthLongSlitAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    explicitRoi = a.explicitRoi.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign
  )

extension (o: ObservingMode.GmosNorthLongSlit)
  def toInput: GmosNorthLongSlitInput = GmosNorthLongSlitInput(
    grating = o.grating.assign,
    filter = o.filter.orUnassign,
    fpu = o.fpu.assign,
    centralWavelength = o.centralWavelength.value.toInput.assign,
    explicitXBin = o.explicitXBin.map(_.value).orUnassign,
    explicitYBin = o.explicitYBin.map(_.value).orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign,
    explicitWavelengthDithers = o.explicitWavelengthDithers.map(_.toList.map(_.toInput)).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toInput).orUnassign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    acquisition = o.acquisition.toInput.assign,
    nodAndShuffle = o.nodAndShuffle.map(_.toInput).orUnassign
  )

extension (a: ObservingMode.GmosSouthLongSlit.Acquisition)
  def toInput: GmosSouthLongSlitAcquisitionInput = GmosSouthLongSlitAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    explicitRoi = a.explicitRoi.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign
  )

extension (o: ObservingMode.GmosSouthLongSlit)
  def toInput: GmosSouthLongSlitInput = GmosSouthLongSlitInput(
    grating = o.grating.assign,
    filter = o.filter.orUnassign,
    fpu = o.fpu.assign,
    centralWavelength = o.centralWavelength.value.toInput.assign,
    explicitXBin = o.explicitXBin.map(_.value).orUnassign,
    explicitYBin = o.explicitYBin.map(_.value).orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign,
    explicitWavelengthDithers = o.explicitWavelengthDithers.map(_.toList.map(_.toInput)).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toInput).orUnassign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    acquisition = o.acquisition.toInput.assign,
    nodAndShuffle = o.nodAndShuffle.map(_.toInput).orUnassign
  )

extension (m: ObservingMode.GmosCustomMask)
  def toInput: GmosCustomMaskInput = GmosCustomMaskInput(
    attachmentId = m.attachmentId.orUnassign,
    slitWidth = m.slitWidth.assign
  )

extension (a: ObservingMode.GmosNorthMos.Acquisition)
  def toInput: GmosNorthMosAcquisitionInput = GmosNorthMosAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign
  )

extension (o: ObservingMode.GmosNorthMos)
  def toInput: GmosNorthMosInput = GmosNorthMosInput(
    grating = o.grating.assign,
    filter = o.filter.orUnassign,
    customMask = o.customMask.toInput.assign,
    centralWavelength = o.centralWavelength.value.toInput.assign,
    acquisitionType = o.acquisitionType.assign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    explicitXBin = o.explicitXBin.map(_.value).orUnassign,
    explicitYBin = o.explicitYBin.map(_.value).orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign,
    explicitWavelengthDithers = o.explicitWavelengthDithers.map(_.toList.map(_.toInput)).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toList.map(_.toInput)).orUnassign,
    nodAndShuffle = o.nodAndShuffle.map(_.toInput).orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (a: GmosIfuAnalysis)
  def toInput: GmosIfuAnalysisInput = a match
    case GmosIfuAnalysis.Sum(radius)    =>
      GmosIfuAnalysisInput.SumRadius(radius.toInput)
    case GmosIfuAnalysis.Single(offset) =>
      GmosIfuAnalysisInput.SingleOffset(offset.toInput)

extension (a: ObservingMode.GmosNorthIfu.Acquisition)
  def toInput: GmosNorthIfuAcquisitionInput = GmosNorthIfuAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    explicitRoi = a.explicitRoi.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign
  )

extension (o: ObservingMode.GmosNorthIfu)
  def toInput: GmosNorthIfuInput = GmosNorthIfuInput(
    grating = o.grating.assign,
    filter = o.filter.orUnassign,
    fpu = o.fpu.assign,
    centralWavelength = o.centralWavelength.value.toInput.assign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    explicitIfuAnalysis = o.explicitIfuAnalysis.map(_.toInput).orUnassign,
    explicitXBin = o.explicitXBin.map(_.value).orUnassign,
    explicitYBin = o.explicitYBin.map(_.value).orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign,
    explicitWavelengthDithers = o.explicitWavelengthDithers.map(_.toList.map(_.toInput)).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toList.map(_.toInput)).orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (a: ObservingMode.GmosSouthIfu.Acquisition)
  def toInput: GmosSouthIfuAcquisitionInput = GmosSouthIfuAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    explicitRoi = a.explicitRoi.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign
  )

extension (o: ObservingMode.GmosSouthIfu)
  def toInput: GmosSouthIfuInput = GmosSouthIfuInput(
    grating = o.grating.assign,
    filter = o.filter.orUnassign,
    fpu = o.fpu.assign,
    centralWavelength = o.centralWavelength.value.toInput.assign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    explicitIfuAnalysis = o.explicitIfuAnalysis.map(_.toInput).orUnassign,
    explicitXBin = o.explicitXBin.map(_.value).orUnassign,
    explicitYBin = o.explicitYBin.map(_.value).orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign,
    explicitWavelengthDithers = o.explicitWavelengthDithers.map(_.toList.map(_.toInput)).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toList.map(_.toInput)).orUnassign,
    nodAndShuffle = o.nodAndShuffle.map(_.toInput).orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (a: ObservingMode.GmosSouthMos.Acquisition)
  def toInput: GmosSouthMosAcquisitionInput = GmosSouthMosAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign
  )

extension (o: ObservingMode.GmosSouthMos)
  def toInput: GmosSouthMosInput = GmosSouthMosInput(
    grating = o.grating.assign,
    filter = o.filter.orUnassign,
    customMask = o.customMask.toInput.assign,
    centralWavelength = o.centralWavelength.value.toInput.assign,
    acquisitionType = o.acquisitionType.assign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    explicitXBin = o.explicitXBin.map(_.value).orUnassign,
    explicitYBin = o.explicitYBin.map(_.value).orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign,
    explicitWavelengthDithers = o.explicitWavelengthDithers.map(_.toList.map(_.toInput)).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toList.map(_.toInput)).orUnassign,
    nodAndShuffle = o.nodAndShuffle.map(_.toInput).orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (imagingFilter: ObservingMode.GmosNorthImaging.ImagingFilter)
  def toInput: GmosNorthImagingFilterInput = GmosNorthImagingFilterInput(
    filter = imagingFilter.filter,
    exposureTimeMode = imagingFilter.exposureTimeMode.toInput.assign
  )

extension (imagingFilter: ObservingMode.GmosSouthImaging.ImagingFilter)
  def toInput: GmosSouthImagingFilterInput = GmosSouthImagingFilterInput(
    filter = imagingFilter.filter,
    exposureTimeMode = imagingFilter.exposureTimeMode.toInput.assign
  )

extension (imagingFilter: ObservingMode.Flamingos2Imaging.ImagingFilter)
  def toInput: Flamingos2ImagingFilterInput = Flamingos2ImagingFilterInput(
    filter = imagingFilter.filter,
    exposureTimeMode = imagingFilter.exposureTimeMode.toInput.assign,
    explicitReadMode = imagingFilter.explicitReadMode.orUnassign,
    explicitReads = imagingFilter.explicitReads.orUnassign
  )

extension (imagingFilter: ObservingMode.GnirsImaging.ImagingFilter)
  def toInput: GnirsImagingFilterInput = GnirsImagingFilterInput(
    filter = imagingFilter.filter,
    exposureTimeMode = imagingFilter.exposureTimeMode.toInput.assign,
    coadds = imagingFilter.coadds.assign,
    explicitReadMode = imagingFilter.explicitReadMode.orUnassign
  )

extension (tcg: TelescopeConfigGenerator)
  def toInput: TelescopeConfigGeneratorInput =
    tcg match
      case TelescopeConfigGenerator.Enumerated(values) =>
        TelescopeConfigGeneratorInput(enumerated =
          EnumeratedTelescopeConfigGeneratorInput(values.toList.map(_.toEnumeratedInput)).assign
        )
      case TelescopeConfigGenerator.FromOffsetGenerator(
            OffsetGenerator.Random(size, center, shape),
            seed,
            count
          ) =>
        TelescopeConfigGeneratorInput(random =
          RandomTelescopeConfigGeneratorInput(
            size.toInput,
            center.toInput.assign,
            seed.orUnassign,
            count.orUnassign,
            shape.assign
          ).assign
        )
      case TelescopeConfigGenerator.FromOffsetGenerator(
            OffsetGenerator.Spiral(size, center),
            seed,
            count
          ) =>
        TelescopeConfigGeneratorInput(spiral =
          SpiralTelescopeConfigGeneratorInput(
            size.toInput,
            center.toInput.assign,
            seed.orUnassign,
            count.orUnassign
          ).assign
        )
      case TelescopeConfigGenerator.FromOffsetGenerator(
            OffsetGenerator.Uniform(cornerA, cornerB),
            _,
            count
          ) =>
        TelescopeConfigGeneratorInput(uniform =
          UniformTelescopeConfigGeneratorInput(
            cornerA.toInput,
            cornerB.toInput,
            count.orUnassign
          ).assign
        )
      case TelescopeConfigGenerator.FromOffsetGenerator(
            OffsetGenerator.FixedGrid(rows, columns, stepP, stepQ, center, addCenter, order),
            _,
            _
          ) =>
        TelescopeConfigGeneratorInput(fixedGrid =
          FixedGridTelescopeConfigGeneratorInput(
            rows = PosInt.unsafeFrom(rows.value),
            columns = PosInt.unsafeFrom(columns.value),
            stepP = stepP.toInput,
            stepQ = stepQ.toInput,
            center = center.toInput.assign,
            addCenter = addCenter.assign,
            order = order.assign
          ).assign
        )
      case _                                           =>
        TelescopeConfigGeneratorInput()

extension (p: ImagingPattern)
  def toInput: ImagingPatternInput =
    ImagingPatternInput(
      generators = p.generators.map(_.fold(TelescopeConfigGeneratorInput())(_.toInput)),
      segments = p.segments.toList.map: s =>
        ImagingSegmentInput(
          generator = NonNegInt.unsafeFrom(s.generatorIdx),
          purpose = s.purpose,
          count = s.count.orUnassign,
          guiding = s.guiding.orUnassign,
          exposuresPerOffset = s.exposuresPerOffset.orUnassign
        )
    )

extension (iv: ImagingVariant.Grouped)
  def toInput: GroupedImagingVariantInput =
    GroupedImagingVariantInput(
      order = iv.order.assign,
      pattern = iv.pattern.toInput.assign,
      roundUp = iv.roundUp.assign,
      exposuresPerOffset = iv.exposuresPerOffset.assign
    )

extension (iv: ImagingVariant.Interleaved)
  def toInput: InterleavedImagingVariantInput =
    InterleavedImagingVariantInput(
      pattern = iv.pattern.toInput.assign,
      roundUp = iv.roundUp.assign,
      exposuresPerOffset = iv.exposuresPerOffset.assign
    )

extension (iv: ImagingVariant.PreImaging)
  def toInput: PreImagingVariantInput = PreImagingVariantInput(
    offset1 = iv.offset1.toInput.assign,
    offset2 = iv.offset2.toInput.assign,
    offset3 = iv.offset3.toInput.assign,
    offset4 = iv.offset4.toInput.assign,
    exposuresPerOffset = iv.exposuresPerOffset.assign
  )

extension (iv: ImagingVariant)
  def toInput: ImagingVariantInput =
    iv match
      case g: ImagingVariant.Grouped     => ImagingVariantInput.Grouped(g.toInput)
      case i: ImagingVariant.Interleaved => ImagingVariantInput.Interleaved(i.toInput)
      case p: ImagingVariant.PreImaging  => ImagingVariantInput.PreImaging(p.toInput)

extension (o: ObservingMode.GmosNorthImaging)
  def toInput: GmosNorthImagingInput = GmosNorthImagingInput(
    variant = o.variant.toInput.assign,
    filters = o.filters.toList.map(_.toInput).assign,
    explicitBin = o.explicitBin.orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign
  )

extension (o: ObservingMode.GmosSouthImaging)
  def toInput: GmosSouthImagingInput = GmosSouthImagingInput(
    variant = o.variant.toInput.assign,
    filters = o.filters.toList.map(_.toInput).assign,
    explicitBin = o.explicitBin.orUnassign,
    explicitAmpReadMode = o.explicitAmpReadMode.orUnassign,
    explicitAmpGain = o.explicitAmpGain.orUnassign,
    explicitRoi = o.explicitRoi.orUnassign
  )

extension (o: ObservingMode.Flamingos2Imaging)
  def toInput: Flamingos2ImagingInput = Flamingos2ImagingInput(
    variant = o.variant.toInput.assign,
    filters = o.filters.toList.map(_.toInput).assign,
    explicitDecker = o.explicitDecker.orUnassign,
    explicitReadoutMode = o.explicitReadoutMode.orUnassign
  )

extension (a: ObservingMode.GnirsImaging.Acquisition)
  def toInput: GnirsImagingAcquisitionInput = GnirsImagingAcquisitionInput(
    explicitAcquisitionType = a.explicitAcquisitionMode.map(_.acquisitionType).orUnassign,
    skyOffset = a.explicitAcquisitionMode
      .flatMap(GnirsAcquisitionMode.skyOffset.getOption)
      .map(_.toInput)
      .orUnassign,
    explicitFilter = a.explicitFilter.orUnassign,
    explicitExposureTimeMode = a.explicitExposureTimeMode.map(_.toInput).orUnassign,
    coadds = a.coadds.assign
  )

extension (o: ObservingMode.GnirsImaging)
  def toInput: GnirsImagingInput = GnirsImagingInput(
    variant = o.variant.toInput.assign,
    filters = o.filters.toList.map(_.toInput).assign,
    camera = o.camera.assign,
    explicitWellDepth = o.explicitWellDepth.orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (t: TelluricType)
  def toInput: TelluricTypeInput = t match
    case TelluricType.Hot                              => TelluricTypeInput(tag = TelluricTag.Hot)
    case TelluricType.A0V                              => TelluricTypeInput(tag = TelluricTag.A0v)
    case TelluricType.Solar                            => TelluricTypeInput(tag = TelluricTag.Solar)
    case TelluricType.NoTelluric                       => TelluricTypeInput(tag = TelluricTag.NoTelluric)
    case TelluricType.ExplicitSpectralTypes(starTypes) =>
      TelluricTypeInput(tag = TelluricTag.ExplicitSpectralTypes,
                        starTypes = starTypes.toList.assign
      )
    case TelluricType.UserDefined(count)               =>
      TelluricTypeInput(tag = TelluricTag.UserDefined, count = count.value.value.assign)

extension (a: ObservingMode.Flamingos2LongSlit.Acquisition)
  def toInput: Flamingos2LongSlitAcquisitionInput = Flamingos2LongSlitAcquisitionInput(
    exposureTimeMode = a.exposureTimeMode.toInput.assign,
    explicitAcquisitionType = a.explicitAcquisitionMode.map(_.acquisitionType).orUnassign,
    skyOffset = a.explicitAcquisitionMode
      .flatMap(Flamingos2AcquisitionMode.skyOffset.getOption)
      .map(_.toInput)
      .orUnassign
  )

extension (o: ObservingMode.Flamingos2LongSlit)
  def toInput: Flamingos2LongSlitInput = Flamingos2LongSlitInput(
    disperser = o.disperser.assign,
    filter = o.filter.assign,
    fpu = o.fpu.assign,
    explicitReadMode = o.explicitReadMode.orUnassign,
    explicitReads = o.explicitReads.orUnassign,
    explicitDecker = o.explicitDecker.orUnassign,
    explicitReadoutMode = o.explicitReadoutMode.orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toInput).orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (m: ObservingMode.Flamingos2CustomMask)
  def toInput: Flamingos2CustomMaskInput = Flamingos2CustomMaskInput(
    attachmentId = m.attachmentId.orUnassign,
    slitWidth = m.slitWidth.assign
  )

extension (a: ObservingMode.Flamingos2Mos.Acquisition)
  def toInput: Flamingos2MosAcquisitionInput = Flamingos2MosAcquisitionInput(
    explicitFilter = a.explicitFilter.orUnassign,
    exposureTimeMode = a.exposureTimeMode.toInput.assign,
    explicitAcquisitionType = a.explicitAcquisitionMode.map(_.acquisitionType).orUnassign,
    skyOffset = a.explicitAcquisitionMode
      .flatMap(Flamingos2AcquisitionMode.skyOffset.getOption)
      .map(_.toInput)
      .orUnassign
  )

extension (o: ObservingMode.Flamingos2Mos)
  def toInput: Flamingos2MosInput = Flamingos2MosInput(
    disperser = o.disperser.assign,
    filter = o.filter.assign,
    customMask = o.customMask.toInput.assign,
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    explicitReadMode = o.explicitReadMode.orUnassign,
    explicitReads = o.explicitReads.orUnassign,
    explicitDecker = o.explicitDecker.orUnassign,
    explicitReadoutMode = o.explicitReadoutMode.orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toInput).orUnassign,
    acquisition = o.acquisition.toInput.assign
  )

extension (o: ObservingMode.Igrins2LongSlit)
  def toInput: Igrins2LongSlitInput = Igrins2LongSlitInput(
    exposureTimeMode = o.exposureTimeMode.toInput.assign,
    svc = o.svc.map(_.toInput).orUnassign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toInput).orUnassign
  )

extension (o: ObservingMode.ScorpioLongSlit)
  def toInput: ScorpioLongSlitInput = ScorpioLongSlitInput(
    fpu = o.fpu.assign,
    g = o.g.toInput.assign,
    r = o.r.toInput.assign,
    i = o.i.toInput.assign,
    z = o.z.toInput.assign,
    explicitTelescopeConfigs = o.explicitTelescopeConfigs.map(_.toInput).orUnassign,
    repeats = o.repeats.assign
  )

extension (o: ObservingMode.ScorpioImaging)
  def toInput: ScorpioImagingInput = ScorpioImagingInput(
    stepCount = o.stepCount.assign,
    g = o.g.toInput.assign,
    r = o.r.toInput.assign,
    i = o.i.toInput.assign,
    z = o.z.toInput.assign,
    pattern = o.pattern.toInput.assign,
    roundUp = o.roundUp.assign
  )

extension (svc: ObservingMode.Igrins2LongSlit.Svc)
  def toInput: Igrins2SvcInput = Igrins2SvcInput(
    explicitExposure = svc.explicitExposure.map(_.toInput).orUnassign,
    explicitTelescopeConfigs = svc.explicitTelescopeConfigs.map(_.toList.map(_.toInput)).orUnassign
  )

extension (a: ObservingMode.GnirsSpectroscopyAcquisition)
  def toInput: GnirsSpectroscopyAcquisitionInput = GnirsSpectroscopyAcquisitionInput(
    explicitAcquisitionType = a.explicitAcquisitionMode.map(_.acquisitionType).orUnassign,
    skyOffset = a.explicitAcquisitionMode
      .flatMap(GnirsAcquisitionMode.skyOffset.getOption)
      .map(_.toInput)
      .orUnassign,
    explicitFilter = a.explicitFilter.orUnassign,
    explicitExposureTimeMode = a.explicitExposureTimeMode.map(_.toInput).orUnassign,
    coadds = a.coadds.assign
  )

extension (a: SlitTelescopeConfigs)
  def toInput: SlitTelescopeConfigsInput =
    a match
      case SlitTelescopeConfigs.AlongSlit(value) =>
        SlitTelescopeConfigsInput.AlongSlit(value.toList.map(_.toInput))
      case SlitTelescopeConfigs.ToSky(value)     =>
        SlitTelescopeConfigsInput.ToSky(value.toList.map(_.toInput))

extension (a: ObservingMode.GnirsLongSlit)
  def toInput: GnirsLongSlitInput = GnirsLongSlitInput(
    grating = a.grating.assign,
    filter = a.filter.assign,
    fpu = a.fpu.assign,
    explicitTelescopeConfigs = a.explicitTelescopeConfigs.map(_.toInput).orUnassign,
    prism = a.prism.assign,
    camera = a.camera.assign,
    centralWavelengths = a.centralWavelengths.toList.map(_.toInput).assign,
    explicitDecker = a.explicitDecker.orUnassign,
    explicitWellDepth = a.explicitWellDepth.orUnassign,
    acquisition = a.acquisition.toInput.assign
  )

extension (a: ObservingMode.GnirsIfu)
  def toInput: GnirsIfuInput = GnirsIfuInput(
    grating = a.grating.assign,
    filter = a.filter.assign,
    fpu = a.fpu.assign,
    telescopeConfigs = a.telescopeConfigs.toList.map(_.toInput).assign,
    prism = a.prism.assign,
    camera = a.camera.assign,
    centralWavelengths = a.centralWavelengths.toList.map(_.toInput).assign,
    explicitDecker = a.explicitDecker.orUnassign,
    explicitWellDepth = a.explicitWellDepth.orUnassign,
    acquisition = a.acquisition.toInput.assign
  )

extension (a: ObservingMode.GnirsCentralWavelengthConfig)
  def toInput: GnirsCentralWavelengthConfigInput = GnirsCentralWavelengthConfigInput(
    centralWavelength = a.centralWavelength.value.toInput,
    exposureTimeMode = a.exposureTimeMode.toInput.assign,
    coadds = a.coadds.assign,
    explicitReadMode = a.explicitReadMode.orUnassign
  )

extension (cws: List[ObservingMode.GnirsCentralWavelengthConfig])
  def toTelluricEtmInput(
    index: Int,
    etm:   Input[ExposureTimeModeInput]
  ): List[GnirsCentralWavelengthConfigInput] =
    cws.zipWithIndex.map: (cw, i) =>
      GnirsCentralWavelengthConfigInput(
        centralWavelength = cw.centralWavelength.value.toInput,
        exposureTimeMode = if i === index then etm else Input.ignore
      )

extension (d: ObservingMode.GhostIfu.GhostDetector)
  def toInput: GhostDetectorConfigInput = GhostDetectorConfigInput(
    exposureTimeMode = d.timeAndCount.toInput.assign,
    explicitBinning = d.explicitBinning.orUnassign,
    explicitReadMode = d.explicitReadMode.orUnassign
  )

extension (d: ItcGhostDetector)
  def toInput: GhostDetectorConfigInput = GhostDetectorConfigInput(
    exposureTimeMode = d.timeAndCount.toInput.assign,
    explicitBinning = d.binning.assign,
    explicitReadMode = d.readMode.assign
  )

extension (o: ObservingMode.GhostIfu)
  def toInput: GhostIfuInput = GhostIfuInput(
    stepCount = o.stepCount.assign,
    resolutionMode = o.resolutionMode.assign,
    red = o.red.toInput.assign,
    blue = o.blue.toInput.assign,
    explicitIfu1Agitator = o.explicitIfu1Agitator.orUnassign,
    explicitIfu2Agitator = o.explicitIfu2Agitator.orUnassign
  )

extension (o: ObservingMode.KeckExchange)
  def toInput: ExchangeInput = ExchangeInput(
    keckInstrument = o.keckInstrument.assign,
    totalRequestTime = o.totalRequestTime.toInput.assign
  )

extension (o: ObservingMode.SubaruExchange)
  def toInput: ExchangeInput      = ExchangeInput(
    subaruInstrument = o.subaruInstrument.assign,
    totalRequestTime = o.totalRequestTime.toInput.assign
  )
extension (b: ObservingMode)
  def toInput: ObservingModeInput = b match
    case o: ObservingMode.GmosNorthLongSlit  =>
      ObservingModeInput.GmosNorthLongSlit(o.toInput)
    case o: ObservingMode.GmosSouthLongSlit  =>
      ObservingModeInput.GmosSouthLongSlit(o.toInput)
    case o: ObservingMode.GmosNorthMos       =>
      ObservingModeInput.GmosNorthMos(o.toInput)
    case o: ObservingMode.GmosSouthMos       =>
      ObservingModeInput.GmosSouthMos(o.toInput)
    case o: ObservingMode.GmosNorthIfu       =>
      ObservingModeInput.GmosNorthIfu(o.toInput)
    case o: ObservingMode.GmosSouthIfu       =>
      ObservingModeInput.GmosSouthIfu(o.toInput)
    case o: ObservingMode.GmosNorthImaging   =>
      ObservingModeInput.GmosNorthImaging(o.toInput)
    case o: ObservingMode.GmosSouthImaging   =>
      ObservingModeInput.GmosSouthImaging(o.toInput)
    case o: ObservingMode.Flamingos2Imaging  =>
      ObservingModeInput.Flamingos2Imaging(o.toInput)
    case o: ObservingMode.Flamingos2LongSlit =>
      ObservingModeInput.Flamingos2LongSlit(o.toInput)
    case o: ObservingMode.Flamingos2Mos      =>
      ObservingModeInput.Flamingos2Mos(o.toInput)
    case o: ObservingMode.GnirsImaging       =>
      ObservingModeInput.GnirsImaging(o.toInput)
    case o: ObservingMode.Igrins2LongSlit    =>
      ObservingModeInput.Igrins2LongSlit(o.toInput)
    case o: ObservingMode.GnirsLongSlit      =>
      ObservingModeInput.GnirsLongSlit(o.toInput)
    case o: ObservingMode.GnirsIfu           =>
      ObservingModeInput.GnirsIfu(o.toInput)
    case o: ObservingMode.GhostIfu           =>
      ObservingModeInput.GhostIfu(o.toInput)
    case o: ObservingMode.ScorpioLongSlit    =>
      ObservingModeInput.ScorpioLongSlit(o.toInput)
    case o: ObservingMode.ScorpioImaging     =>
      ObservingModeInput.ScorpioImaging(o.toInput)
    case v: ObservingMode.Visitor            =>
      ObservingModeInput.Visitor:
        VisitorInput(
          mode = v.mode.assign,
          centralWavelength = v.centralWavelength.value.toInput.assign,
          agsDiameter = v.agsDiameter.toInput.assign,
          scienceFovDiameter = v.scienceFovDiameter.toInput.assign,
          name = v.name.orUnassign,
          totalRequestTime = v.totalRequestTime.map(_.toInput).orUnassign
        )
    case o: ObservingMode.KeckExchange       =>
      ObservingModeInput.Exchange(o.toInput)
    case o: ObservingMode.SubaruExchange     =>
      ObservingModeInput.Exchange(o.toInput)
    case o: ObservingMode.DaytimeCalibration =>
      ObservingModeInput.DaytimeCalibration(o.toInput)

extension (i: BasicConfiguration)
  def toInput: ObservingModeInput = i match
    case BasicConfiguration.GmosNorthLongSlit(
          grating = grating,
          filter = filter,
          fpu = fpu,
          centralWavelength = centralWavelength
        ) =>
      ObservingModeInput.GmosNorthLongSlit:
        GmosNorthLongSlitInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign
        )
    case BasicConfiguration.GmosSouthLongSlit(
          grating = grating,
          filter = filter,
          fpu = fpu,
          centralWavelength = centralWavelength
        ) =>
      ObservingModeInput.GmosSouthLongSlit:
        GmosSouthLongSlitInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign
        )
    // The mask's attachment is left unassigned: it is designed in Phase 2.
    case BasicConfiguration.GmosNorthMos(
          grating = grating,
          filter = filter,
          slitWidth = slitWidth,
          centralWavelength = centralWavelength
        ) =>
      ObservingModeInput.GmosNorthMos:
        GmosNorthMosInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          customMask = GmosCustomMaskInput(slitWidth = slitWidth.assign).assign,
          centralWavelength = centralWavelength.value.toInput.assign
        )
    case BasicConfiguration.GmosSouthMos(
          grating = grating,
          filter = filter,
          slitWidth = slitWidth,
          centralWavelength = centralWavelength
        ) =>
      ObservingModeInput.GmosSouthMos:
        GmosSouthMosInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          customMask = GmosCustomMaskInput(slitWidth = slitWidth.assign).assign,
          centralWavelength = centralWavelength.value.toInput.assign
        )
    case BasicConfiguration.GmosNorthIfu(
          grating = grating,
          filter = filter,
          fpu = fpu,
          centralWavelength = centralWavelength
        ) =>
      ObservingModeInput.GmosNorthIfu:
        GmosNorthIfuInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign
        )
    case BasicConfiguration.GmosSouthIfu(
          grating = grating,
          filter = filter,
          fpu = fpu,
          centralWavelength = centralWavelength
        ) =>
      ObservingModeInput.GmosSouthIfu:
        GmosSouthIfuInput(
          grating = grating.assign,
          filter = filter.orUnassign,
          fpu = fpu.assign,
          centralWavelength = centralWavelength.value.toInput.assign
        )
    case BasicConfiguration.GmosNorthImaging(filters = filters)                                   =>
      ObservingModeInput.GmosNorthImaging:
        GmosNorthImagingInput(
          variant = ImagingVariantInput.Grouped(GroupedImagingVariantInput()).assign,
          filters = filters.toList.map(GmosNorthImagingFilterInput(_)).assign
        )
    case BasicConfiguration.GmosSouthImaging(filters = filters)                                   =>
      ObservingModeInput.GmosSouthImaging:
        GmosSouthImagingInput(
          variant = ImagingVariantInput.Grouped(GroupedImagingVariantInput()).assign,
          filters = filters.toList.map(GmosSouthImagingFilterInput(_)).assign
        )
    case BasicConfiguration.Flamingos2Imaging(filters = filters)                                  =>
      ObservingModeInput.Flamingos2Imaging:
        Flamingos2ImagingInput(
          filters = filters.toList.map(Flamingos2ImagingFilterInput(_)).assign
        )
    case BasicConfiguration.Flamingos2LongSlit(disperser = disperser, filter = filter, fpu = fpu) =>
      ObservingModeInput.Flamingos2LongSlit:
        Flamingos2LongSlitInput(
          disperser = disperser.assign,
          filter = filter.assign,
          fpu = fpu.assign
        )
    // The mask's attachment is left unassigned: it is designed in Phase 2.
    case BasicConfiguration.Flamingos2Mos(disperser = disperser,
                                          filter = filter,
                                          slitWidth = slitWidth
        ) =>
      ObservingModeInput.Flamingos2Mos:
        Flamingos2MosInput(
          disperser = disperser.assign,
          filter = filter.assign,
          customMask = Flamingos2CustomMaskInput(slitWidth = slitWidth.assign).assign
        )
    // TODO: should we consider offset mode and saveSVCImages?
    case BasicConfiguration.Igrins2LongSlit                                                       =>
      ObservingModeInput.Igrins2LongSlit:
        Igrins2LongSlitInput()
    case BasicConfiguration.ScorpioLongSlit(fpu)                                                  =>
      ObservingModeInput.ScorpioLongSlit:
        ScorpioLongSlitInput(fpu = fpu.assign)
    case BasicConfiguration.ScorpioImaging                                                        =>
      ObservingModeInput.ScorpioImaging:
        ScorpioImagingInput()
    case BasicConfiguration.GhostIfu(resolutionMode = res,
                                     stepCount = sc,
                                     red = red,
                                     blue = blue
        ) =>
      ObservingModeInput.GhostIfu:
        GhostIfuInput(
          resolutionMode = res.assign,
          stepCount = sc.assign,
          red = red.toInput.assign,
          blue = blue.toInput.assign
        )
    case BasicConfiguration.GnirsImaging(filters = filters, camera = camera)                      =>
      ObservingModeInput.GnirsImaging:
        GnirsImagingInput(
          filters = filters.toList.map(GnirsImagingFilterInput(_)).assign,
          camera = camera.assign
        )
    case BasicConfiguration.GnirsSpectroscopy(filter,
                                              fpu,
                                              prism,
                                              grating,
                                              camera,
                                              centralWavelength
        ) =>
      // Only the FPU is specified here; telescope configs are defaulted (slit) or seeded
      // from the FPU (IFU) server-side on create.
      val centralWavelengths = List(
        GnirsCentralWavelengthConfigInput(centralWavelength = centralWavelength.value.toInput)
      ).assign
      fpu match
        case GnirsFpu.Spectroscopy.Slit(f) =>
          ObservingModeInput.GnirsLongSlit:
            GnirsLongSlitInput(
              filter = filter.assign,
              fpu = f.assign,
              prism = prism.assign,
              grating = grating.assign,
              camera = camera.assign,
              centralWavelengths = centralWavelengths
            )
        case GnirsFpu.Spectroscopy.Ifu(f)  =>
          ObservingModeInput.GnirsIfu:
            GnirsIfuInput(
              filter = filter.assign,
              fpu = f.assign,
              prism = prism.assign,
              grating = grating.assign,
              camera = camera.assign,
              centralWavelengths = centralWavelengths
            )
    case BasicConfiguration.Visitor(mode, centralWavelength, agsDiameter, scienceFovDiameter)     =>
      ObservingModeInput.Visitor:
        VisitorInput(
          mode = mode.assign,
          centralWavelength = centralWavelength.value.toInput.assign,
          agsDiameter = agsDiameter.toInput.assign,
          scienceFovDiameter = scienceFovDiameter.toInput.assign
        )
    case BasicConfiguration.KeckExchange(keckInstrument, totalRequestTime)                        =>
      ObservingModeInput.Exchange(
        ExchangeInput(
          keckInstrument = keckInstrument.assign,
          totalRequestTime = totalRequestTime.toInput.assign
        )
      )
    case BasicConfiguration.SubaruExchange(subaruInstrument, totalRequestTime)                    =>
      ObservingModeInput.Exchange(
        ExchangeInput(
          subaruInstrument = subaruInstrument.assign,
          totalRequestTime = totalRequestTime.toInput.assign
        )
      )
    case BasicConfiguration.DaytimeCalibration(calibrationInstrument)                             =>
      ObservingModeInput.DaytimeCalibration(
        DaytimeCalibrationInput(instrument = calibrationInstrument.assign)
      )

extension (gcal: StepConfig.Gcal)
  def toCalibrationSetGcalInput: CalibrationSetGcalInput =
    CalibrationSetGcalInput(
      continuum = gcal.lamp.continuum.orUnassign,
      arcs = gcal.lamp.arcs.map(_.toSortedSet.toList).orUnassign,
      filter = gcal.filter,
      diffuser = gcal.diffuser.assign,
      shutter = gcal.shutter
    )

extension (s: DaytimeCalibrationSet)
  // A smart row's count is the lookup's, read back from the ODB; sending it is rejected.
  def toInput: CalibrationSetInput =
    CalibrationSetInput(
      kind = s.kind,
      explicitCount = if s.kind.isSmart then Input.unassign else s.explicitCount.orUnassign,
      gcal = s.gcal.map(_.toCalibrationSetGcalInput).orUnassign,
      gmosNorth = DaytimeCalibrationSetup.gmosNorth
        .getOption(s.setup)
        .map(c => c.config.toInput.copy(fpu = c.config.fpu.map(_.toDaytimeInput).orUnassign))
        .orUnassign,
      gmosSouth = DaytimeCalibrationSetup.gmosSouth
        .getOption(s.setup)
        .map(c => c.config.toInput.copy(fpu = c.config.fpu.map(_.toDaytimeInput).orUnassign))
        .orUnassign,
      flamingos2 = DaytimeCalibrationSetup.flamingos2
        .getOption(s.setup)
        .map(c => c.config.toInput.copy(fpu = c.config.fpu.toDaytimeInput))
        .orUnassign,
      igrins2 = DaytimeCalibrationSetup.igrins2
        .getOption(s.setup)
        .map(_.config.toInput)
        .orUnassign,
      gnirs = DaytimeCalibrationSetup.gnirs
        .getOption(s.setup)
        .map(_.config.toInput)
        .orUnassign,
      ghost = DaytimeCalibrationSetup.ghost
        .getOption(s.setup)
        .map(_.config.toInput)
        .orUnassign
    )

extension (d: ObservingMode.DaytimeCalibration)
  def toInput: DaytimeCalibrationInput =
    DaytimeCalibrationInput(
      instrument = d.calibrationInstrument.assign,
      calibrationSets = d.calibrationSets.map(_.toInput).assign,
      ghost = d.ghostResolutionMode
        .filter(_ => d.calibrationInstrument === Instrument.Ghost)
        .map(r => DaytimeCalibrationGhostInput(resolutionMode = r.assign))
        .orIgnore,
      gnirs = d.gnirsWellDepth
        .filter(_ => d.calibrationInstrument === Instrument.Gnirs)
        .map(w => DaytimeCalibrationGnirsInput(wellDepth = w.assign))
        .orIgnore
    )

extension (er: ElevationRange)
  def toInput: ElevationRangeInput =
    er match
      case ElevationRange.ByAirMass(min, max)   =>
        ElevationRangeInput(airMass =
          // These are actually safe, because min and max in the model are refined [1.0 - 3.0]
          AirMassRangeInput(
            min = PosBigDecimal.unsafeFrom(min.toBigDecimal).assign,
            max = PosBigDecimal.unsafeFrom(max.toBigDecimal).assign
          ).assign
        )
      case ElevationRange.ByHourAngle(min, max) =>
        ElevationRangeInput(hourAngle =
          HourAngleRangeInput(
            minHours = min.toBigDecimal.assign,
            maxHours = max.toBigDecimal.assign
          ).assign
        )

extension (cs: ConstraintSet)
  def toInput: ConstraintSetInput =
    ConstraintSetInput(
      imageQuality = cs.imageQuality.assign,
      cloudExtinction = cs.cloudExtinction.assign,
      skyBackground = cs.skyBackground.assign,
      waterVapor = cs.waterVapor.assign,
      elevationRange = cs.elevationRange.toInput.assign
    )

extension (twea: TimingWindowRepeat)
  def toInput: TimingWindowRepeatInput =
    TimingWindowRepeatInput(
      period = twea.period.toInput,
      times = twea.times.orIgnore
    )

extension (twe: TimingWindowEnd)
  def toInput: TimingWindowEndInput =
    TimingWindowEndInput(
      atUtc = TimingWindowEnd.at.andThen(TimingWindowEnd.At.instant).getOption(twe).orIgnore,
      after = TimingWindowEnd.after
        .andThen(TimingWindowEnd.After.duration)
        .getOption(twe)
        .map(_.toInput)
        .orIgnore,
      repeat = TimingWindowEnd.after
        .andThen(TimingWindowEnd.After.repeat)
        .getOption(twe)
        .flatten
        .map(_.toInput)
        .orIgnore
    )

extension (tw: TimingWindow)
  def toInput: TimingWindowInput =
    TimingWindowInput(
      inclusion = tw.inclusion,
      startUtc = tw.start,
      end = tw.end.map(_.toInput).orIgnore
    )

extension (ccd: GmosCcdMode)
  def toInput: GmosCcdModeInput =
    GmosCcdModeInput(
      xBin = ccd.xBin.value.assign,
      yBin = ccd.yBin.value.assign,
      ampCount = ccd.ampCount.assign,
      ampGain = ccd.ampGain.assign,
      ampReadMode = ccd.ampReadMode.assign
    )

extension (g: GmosGratingConfig.South)
  def toInput: GmosSouthGratingConfigInput =
    GmosSouthGratingConfigInput(
      grating = g.grating,
      order = g.order,
      wavelength = g.wavelength.toInput
    )

extension (g: GmosGratingConfig.North)
  def toInput: GmosNorthGratingConfigInput =
    GmosNorthGratingConfigInput(
      grating = g.grating,
      order = g.order,
      wavelength = g.wavelength.toInput
    )

extension (m: MaskDefinition)
  def toInput: Input[AttachmentId] =
    m match
      case ToBeDefined => Input.unassign
      case Defined(id) => id.assign

// A daytime calibration set leaves the slit width out while its mask exists: the ODB takes it
// from the mask. A deleted mask has no design to take it from, so the stored width is sent.
private def daytimeSlitWidth[W](mask: MaskDefinition, width: W): Input[W] =
  mask match
    case ToBeDefined => width.assign
    case Defined(_)  => Input.ignore

extension (g: GmosFpuMask.Custom)
  def toInput: GmosCustomMaskInput =
    GmosCustomMaskInput(
      attachmentId = g.mask.toInput,
      slitWidth = g.slitWidth.assign
    )

  def toDaytimeInput: GmosCustomMaskInput =
    g.toInput.copy(slitWidth = daytimeSlitWidth(g.mask, g.slitWidth))

extension (f2: Flamingos2FpuMask.Custom)
  def toInput: Flamingos2CustomMaskInput =
    Flamingos2CustomMaskInput(
      attachmentId = f2.mask.toInput,
      slitWidth = f2.slitWidth.assign
    )

  def toDaytimeInput: Flamingos2CustomMaskInput =
    f2.toInput.copy(slitWidth = daytimeSlitWidth(f2.mask, f2.slitWidth))

extension (g: GmosFpuMask[GmosSouthFpu])
  def toInput: GmosSouthFpuInput =
    g.fold(b => GmosSouthFpuInput.Builtin(b.value), c => GmosSouthFpuInput.CustomMask(c.toInput))

  def toDaytimeInput: GmosSouthFpuInput =
    g.fold(
      b => GmosSouthFpuInput.Builtin(b.value),
      c => GmosSouthFpuInput.CustomMask(c.toDaytimeInput)
    )

extension (g: GmosFpuMask[GmosNorthFpu])
  def toInput: GmosNorthFpuInput =
    g.fold(b => GmosNorthFpuInput.Builtin(b.value), c => GmosNorthFpuInput.CustomMask(c.toInput))

  def toDaytimeInput: GmosNorthFpuInput =
    g.fold(
      b => GmosNorthFpuInput.Builtin(b.value),
      c => GmosNorthFpuInput.CustomMask(c.toDaytimeInput)
    )

extension (mask: Flamingos2FpuMask)
  def toInput: Input[Flamingos2FpuMaskInput] =
    if mask.isImaging then Input.unassign
    else
      Flamingos2FpuMaskInput(
        customMask = mask.custom.map(_.toInput).orUnassign,
        builtin = mask.builtinFpu.orUnassign
      ).assign

  def toDaytimeInput: Input[Flamingos2FpuMaskInput] =
    mask.toInput.map(_.copy(customMask = mask.custom.map(_.toDaytimeInput).orUnassign))

extension (gmosSDynamic: gmos.DynamicConfig.GmosSouth)
  def toInput: GmosSouthDynamicInput = GmosSouthDynamicInput(
    gmosSDynamic.exposure.toInput,
    gmosSDynamic.readout.toInput,
    gmosSDynamic.dtax,
    gmosSDynamic.roi,
    gmosSDynamic.gratingConfig.map(_.toInput).orUnassign,
    gmosSDynamic.filter.orUnassign,
    gmosSDynamic.fpu.map(_.toInput).orUnassign
  )

extension (gmosNDynamic: gmos.DynamicConfig.GmosNorth)
  def toInput: GmosNorthDynamicInput = GmosNorthDynamicInput(
    gmosNDynamic.exposure.toInput,
    gmosNDynamic.readout.toInput,
    gmosNDynamic.dtax,
    gmosNDynamic.roi,
    gmosNDynamic.gratingConfig.map(_.toInput).orUnassign,
    gmosNDynamic.filter.orUnassign,
    gmosNDynamic.fpu.map(_.toInput).orUnassign
  )

extension (f2Dynamic: Flamingos2DynamicConfig)
  def toInput: Flamingos2DynamicInput = Flamingos2DynamicInput(
    f2Dynamic.exposure.toInput,
    f2Dynamic.disperser.orUnassign,
    f2Dynamic.filter,
    f2Dynamic.readMode,
    f2Dynamic.lyotWheel,
    f2Dynamic.fpu.toInput,
    f2Dynamic.decker,
    f2Dynamic.readoutMode,
    f2Dynamic.reads,
    f2Dynamic.windowCover.orUnassign
  )

extension (sc: StepConfig)
  def toInput: StepConfigInput = sc match
    case StepConfig.Bias =>
      StepConfigInput.Bias(true)

    case StepConfig.Dark =>
      StepConfigInput.Dark(true)

    case StepConfig.Gcal(lamp, filter, diffuser, shutter) =>
      val gcal = StepConfigGcalInput(
        arcs = lamp.arcs.map(_.toNonEmptyList.toList).orIgnore,
        continuum = lamp.continuum.orIgnore,
        filter = filter,
        diffuser = diffuser,
        shutter = shutter
      )
      StepConfigInput.Gcal(gcal)

    case StepConfig.Science =>
      StepConfigInput.Science(true)

    case StepConfig.SmartGcal(smartGcalType) =>
      val smartGcal = StepConfigSmartGcalInput(smartGcalType = smartGcalType)
      StepConfigInput.SmartGcal(smartGcal)

extension (tc: TelescopeConfig)
  /** A step's position, sending its purpose so that an edited sequence keeps it. */
  def toInput: TelescopeConfigInput =
    TelescopeConfigInput(
      offset = tc.offset.toInput.assign,
      guiding = tc.guiding.assign,
      explicitPurpose = tc.purpose.assign
    )

  /**
   * An enumerated imaging position. Its purpose is that of its list (object or sky offsets), so the
   * ODB rejects an explicit one.
   */
  def toEnumeratedInput: TelescopeConfigInput =
    TelescopeConfigInput(offset = tc.offset.toInput.assign, guiding = tc.guiding.assign)

extension (tc: TelescopeConfigSpec)
  def toInput: TelescopeConfigInput =
    TelescopeConfigInput(
      offset = tc.offset.toInput.assign,
      guiding = tc.guiding.assign,
      explicitPurpose = tc.explicitPurpose.orUnassign
    )

extension (tc: TelescopeConfigAlongSlit)
  def toInput: TelescopeConfigAlongSlitInput =
    TelescopeConfigAlongSlitInput(
      q = tc.offset.toInput,
      guiding = tc.guiding,
      explicitPurpose = tc.explicitPurpose.orUnassign
    )

extension (step: Step[gmos.DynamicConfig.GmosNorth])
  def toInput: GmosNorthStepInput =
    GmosNorthStepInput(
      instrumentConfig = step.instrumentConfig.toInput,
      stepConfig = step.stepConfig.toInput,
      observeClass = step.observeClass,
      telescopeConfig = step.telescopeConfig.toInput.assign,
      breakpoint = step.breakpoint.assign
    )

extension (step: Step[gmos.DynamicConfig.GmosSouth])
  def toInput: GmosSouthStepInput =
    GmosSouthStepInput(
      instrumentConfig = step.instrumentConfig.toInput,
      stepConfig = step.stepConfig.toInput,
      observeClass = step.observeClass,
      telescopeConfig = step.telescopeConfig.toInput.assign,
      breakpoint = step.breakpoint.assign
    )

extension (step: Step[Flamingos2DynamicConfig])
  def toInput: Flamingos2StepInput =
    Flamingos2StepInput(
      instrumentConfig = step.instrumentConfig.toInput,
      stepConfig = step.stepConfig.toInput,
      observeClass = step.observeClass,
      telescopeConfig = step.telescopeConfig.toInput.assign,
      breakpoint = step.breakpoint.assign
    )

extension (atom: Atom[gmos.DynamicConfig.GmosNorth])
  def toInput: GmosNorthAtomInput =
    GmosNorthAtomInput(
      description = atom.description.orUnassign,
      steps = atom.steps.map(_.toInput).toList
    )

extension (atom: Atom[gmos.DynamicConfig.GmosSouth])
  def toInput: GmosSouthAtomInput =
    GmosSouthAtomInput(
      description = atom.description.orUnassign,
      steps = atom.steps.map(_.toInput).toList
    )

extension (atom: Atom[Flamingos2DynamicConfig])
  def toInput: Flamingos2AtomInput =
    Flamingos2AtomInput(
      description = atom.description.orUnassign,
      steps = atom.steps.map(_.toInput).toList
    )

extension (igrins2Dynamic: Igrins2DynamicConfig)
  def toInput: Igrins2DynamicInput = Igrins2DynamicInput(
    igrins2Dynamic.exposure.toInput
  )

extension (step: Step[Igrins2DynamicConfig])
  def toInput: Igrins2StepInput =
    Igrins2StepInput(
      instrumentConfig = step.instrumentConfig.toInput,
      stepConfig = step.stepConfig.toInput,
      observeClass = step.observeClass,
      telescopeConfig = step.telescopeConfig.toInput.assign,
      breakpoint = step.breakpoint.assign
    )

extension (atom: Atom[Igrins2DynamicConfig])
  def toInput: Igrins2AtomInput =
    Igrins2AtomInput(
      description = atom.description.orUnassign,
      steps = atom.steps.map(_.toInput).toList
    )

extension (gnirsAcqMirror: GnirsAcquisitionMirrorMode)
  def toInput: Input[GnirsAcquisitionMirrorOutInput] =
    gnirsAcqMirror match
      case GnirsAcquisitionMirrorMode.In                              =>
        Input.unassign
      case GnirsAcquisitionMirrorMode.Out(prism, grating, wavelength) =>
        GnirsAcquisitionMirrorOutInput(
          prism = prism,
          grating = grating,
          wavelength = wavelength.value.toInput
        ).assign

extension (gnirsDynamic: GnirsDynamicConfig)
  def toInput: GnirsDynamicInput = GnirsDynamicInput(
    exposure = gnirsDynamic.exposure.toInput,
    coadds = gnirsDynamic.coadds,
    filter = gnirsDynamic.filter,
    decker = gnirsDynamic.decker,
    fpuSlit = GnirsFpu.slit.getOption(gnirsDynamic.fpu).orUnassign,
    fpuOther = GnirsFpu.other.getOption(gnirsDynamic.fpu).orUnassign,
    fpuIfu = GnirsFpu.ifu.getOption(gnirsDynamic.fpu).orUnassign,
    acquisitionMirrorOut = gnirsDynamic.acquisitionMirror.toInput,
    camera = gnirsDynamic.camera,
    focusMotorSteps = (gnirsDynamic.focus match
      case GnirsFocus.Best          => none
      case GnirsFocus.Custom(value) => value.value.value.value.some
    ).orUnassign,
    readMode = gnirsDynamic.readMode
  )

extension (step: Step[GnirsDynamicConfig])
  def toInput: GnirsStepInput =
    GnirsStepInput(
      instrumentConfig = step.instrumentConfig.toInput,
      stepConfig = step.stepConfig.toInput,
      observeClass = step.observeClass,
      telescopeConfig = step.telescopeConfig.toInput.assign,
      breakpoint = step.breakpoint.assign
    )

extension (atom: Atom[GnirsDynamicConfig])
  def toInput: GnirsAtomInput =
    GnirsAtomInput(
      description = atom.description.orUnassign,
      steps = atom.steps.map(_.toInput).toList
    )

extension (detector: GhostDetector)
  def toInput: GhostDetectorInput = GhostDetectorInput(
    exposureTime = detector.exposureTime.toInput,
    exposureCount = detector.exposureCount,
    binning = detector.binning,
    readMode = detector.readMode
  )

extension (ghostDynamic: GhostDynamicConfig)
  def toInput: GhostDynamicInput = GhostDynamicInput(
    red = ghostDynamic.red.value.toInput,
    blue = ghostDynamic.blue.value.toInput,
    ifu1FiberAgitator = ghostDynamic.ifu1FiberAgitator,
    ifu2FiberAgitator = ghostDynamic.ifu2FiberAgitator
  )

extension (step: Step[GhostDynamicConfig])
  def toInput: GhostStepInput =
    GhostStepInput(
      instrumentConfig = step.instrumentConfig.toInput,
      stepConfig = step.stepConfig.toInput,
      observeClass = step.observeClass,
      telescopeConfig = step.telescopeConfig.toInput.assign,
      breakpoint = step.breakpoint.assign
    )

extension (atom: Atom[GhostDynamicConfig])
  def toInput: GhostAtomInput =
    GhostAtomInput(
      description = atom.description.orUnassign,
      steps = atom.steps.map(_.toInput).toList
    )
