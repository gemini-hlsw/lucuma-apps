// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.Order.given
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import crystal.Pot
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.givens.given
import explore.model.enums.ObsValidationSeverity
import explore.model.syntax.all.*
import explore.modes.InstrumentOverrides
import explore.modes.ItcInstrumentConfig
import io.circe.ACursor
import io.circe.Decoder
import io.circe.refined.given
import lucuma.ags.GuideStarId
import lucuma.ags.GuideStarName
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.CassRotator
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.ObservationPriority
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.TooActivation
import lucuma.core.math.Coordinates
import lucuma.core.math.Wavelength
import lucuma.core.model.Attachment
import lucuma.core.model.Configuration
import lucuma.core.model.ConstraintSet
import lucuma.core.model.IsUserDefinedTelluric
import lucuma.core.model.ObservationReference
import lucuma.core.model.ObservationValidation
import lucuma.core.model.ObservationWorkflow
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.SourceProfile
import lucuma.core.model.Target
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gmos.binning.DefaultGmosNorthDetector
import lucuma.core.model.sequence.gmos.binning.DefaultGmosSouthDetector
import lucuma.core.model.sequence.gmos.longslit.DefaultAmpCount
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.odb.data.AltairConfiguration
import lucuma.odb.json.configurationrequest.query.given
import lucuma.odb.json.coordinates.query.given
import lucuma.odb.json.time.decoder.given
import lucuma.schemas.decoders.given
import lucuma.schemas.model.BasicConfiguration
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.model.ObservingMode.given
import lucuma.schemas.model.enums.BlindOffsetType
import monocle.Focus
import monocle.Lens
import org.typelevel.cats.time.*

import java.time.Instant
import scala.collection.immutable.SortedSet

final case class Observation(
  id:                      Observation.Id,
  reference:               Option[ObservationReference],
  title:                   String,
  subtitle:                Option[NonEmptyString],
  scienceTargetIds:        SortedSet[Target.Id],
  selectedGuideStar:       Option[GuideStarId],
  constraints:             ConstraintSet,
  schedulingConstraints:   SchedulingConstraints,
  tooActivation:           TooActivation,
  attachmentIds:           SortedSet[Attachment.Id],
  scienceRequirements:     ScienceRequirements,
  basicConfigSummary:      Option[BasicConfiguration],
  observingMode:           Pot[Option[ObservingMode]],
  observationTime:         Option[Instant],
  observationDuration:     Option[TimeSpan],
  posAngleConstraint:      PosAngleConstraint,
  centralWavelength:       Option[CentralWavelength],
  observerNotes:           Option[NonEmptyString],
  calibrationRole:         Option[CalibrationRole],
  isUserDefinedTelluric:   IsUserDefinedTelluric,
  scienceBand:             Option[ScienceBand],
  priority:                ObservationPriority,
  configuration:           Option[Configuration],
  configurationRequestIds: SortedSet[ConfigurationRequest.Id],
  workflow:                CalculatedValue[ObservationWorkflow],
  groupId:                 Option[Group.Id],
  groupIndex:              NonNegShort,
  execution:               Execution,
  explicitBase:            Option[Coordinates],
  blindOffset:             BlindOffset,
  cassRotator:             CassRotator,
  explicitGuideProbe:      Option[GuideProbe],
  altair:                  Option[AltairConfiguration],
  qa:                      ObservationQa
) derives Eq:
  // Altair carries its own rotator setting, which wins over the observation's.
  def effectiveCassRotator: CassRotator =
    altair.fold(cassRotator)(_.cassRotator)

  /**
   * The lightweight view of the observing mode. Derived from the full mode whenever the detail
   * query has hydrated it, so that an edit in the configuration panel is reflected immediately;
   * `basicConfigSummary`, which the bulk query fills in on first paint, covers the window before
   * that. It is deliberately not settable: it is a projection of the mode, and letting the two
   * drift is what left the Aladin overlay drawing a stale aperture.
   */
  def basicConfiguration: Option[BasicConfiguration] =
    observingMode.toOption.flatten
      .map(_.toBasicConfiguration)
      .orElse(basicConfigSummary)

  lazy val configurationSummary: Option[String] =
    basicConfiguration.map(display.configurationSummary(_, altair.map(_.mode)))

  // The observation reference when it has one, the id otherwise.
  lazy val displayLabel: String = reference.fold(id.show)(_.label)

  lazy val referenceWithId: String = reference.fold(id.show)(r => s"${r.label} (${id.show})")

  val site: Option[Site] = basicConfiguration.flatMap(_.siteFor)

  lazy val observingModeSummary: Option[ObservingModeSummary] =
    observingMode.toOption.flatten.map(ObservingModeSummary.fromObservingMode)

  lazy val observingModeSummaryLabel: Option[String] =
    observingModeSummary.map(summary =>
      display.withAltairSuffix(Display[ObservingModeSummary].shortName(summary), altair.map(_.mode))
    )

  lazy val hasBlindOffset: Boolean =
    blindOffset.useBlindOffset && blindOffset.blindOffsetTargetId.nonEmpty

  lazy val hasSkyPosition: Boolean =
    observingMode.toOption.flatten match
      case Some(ObservingMode.GhostIfu(skyPosition = Some(_))) => true
      case _                                                   => false

  val hasMaterializedSequence: Boolean = execution.hasMaterializedSequence

  // The MOS mask attachment bound to the observing mode, if any.
  lazy val maskAttachmentId: Option[Attachment.Id] =
    observingMode.toOption.flatten.flatMap:
      case ObservingMode.GmosNorthMos(customMask = m)  => m.attachmentId
      case ObservingMode.GmosSouthMos(customMask = m)  => m.attachmentId
      case ObservingMode.Flamingos2Mos(customMask = m) => m.attachmentId
      case _                                           => none

  private def profiles(targets: TargetList): Option[NonEmptyList[SourceProfile]] =
    NonEmptyList.fromList:
      scienceTargetIds.toList.map(targets.get).flattenOption.map(_.target.sourceProfile)

  private def applyGmosCcdModesOverrides(
    explicitXBin:        Option[GmosXBinning],
    explicitYBin:        Option[GmosYBinning],
    explicitAmpReadMode: Option[GmosAmpReadMode],
    explicitAmpGain:     Option[GmosAmpGain]
  ): GmosCcdMode => GmosCcdMode =
    List(
      explicitXBin.foldMap(GmosCcdMode.xBin.replace),
      explicitYBin.foldMap(GmosCcdMode.yBin.replace),
      explicitAmpReadMode.foldMap(GmosCcdMode.ampReadMode.replace),
      explicitAmpGain.foldMap(GmosCcdMode.ampGain.replace)
    ).reduce(_ >>> _)

  private def gmosCcdMode(
    xBin:        GmosXBinning,
    yBin:        GmosYBinning,
    ampGain:     GmosAmpGain,
    ampReadMode: GmosAmpReadMode
  ): GmosCcdMode =
    GmosCcdMode(xBin, yBin, DefaultAmpCount, ampGain, ampReadMode)

  // Computes mode parameters locally, for quick invocation of ITC.
  def toModeOverride(targets: TargetList): Option[InstrumentOverrides.GmosSpectroscopy] =
    observingMode.toOption.flatten.flatMap:
      case ObservingMode.GmosNorthLongSlit(
            grating = grating,
            fpu = fpu,
            centralWavelength = centralWavelength,
            explicitXBin = explicitXBin,
            explicitYBin = explicitYBin,
            explicitAmpReadMode = explicitAmpReadMode,
            explicitAmpGain = explicitAmpGain,
            defaultRoi = defaultRoi,
            explicitRoi = explicitRoi
          ) =>
        profiles(targets).map: ps =>
          val defaultMode: GmosCcdMode =
            GmosCcdMode.Default.Longslit.gmosNorth(
              ps,
              fpu,
              grating,
              constraints.imageQuality.toImageQuality
            )

          val mode: GmosCcdMode =
            applyGmosCcdModesOverrides(
              explicitXBin,
              explicitYBin,
              explicitAmpReadMode,
              explicitAmpGain
            )(defaultMode)

          InstrumentOverrides.GmosSpectroscopy(
            centralWavelength,
            mode,
            explicitRoi.getOrElse(defaultRoi)
          )
      case ObservingMode.GmosSouthLongSlit(
            grating = grating,
            fpu = fpu,
            centralWavelength = centralWavelength,
            explicitXBin = explicitXBin,
            explicitYBin = explicitYBin,
            explicitAmpReadMode = explicitAmpReadMode,
            explicitAmpGain = explicitAmpGain,
            defaultRoi = defaultRoi,
            explicitRoi = explicitRoi
          ) =>
        profiles(targets).map: ps =>
          val defaultMode: GmosCcdMode =
            GmosCcdMode.Default.Longslit.gmosSouth(
              ps,
              fpu,
              grating,
              constraints.imageQuality.toImageQuality
            )

          val mode: GmosCcdMode = applyGmosCcdModesOverrides(
            explicitXBin,
            explicitYBin,
            explicitAmpReadMode,
            explicitAmpGain
          )(defaultMode)

          InstrumentOverrides.GmosSpectroscopy(
            centralWavelength,
            mode,
            explicitRoi.getOrElse(defaultRoi)
          )
      case n: ObservingMode.GmosNorthMos =>
        profiles(targets).map: ps =>
          val defaultMode: GmosCcdMode =
            GmosCcdMode.Default.Mos(
              ps,
              n.customMask.slitWidth.width,
              constraints.imageQuality.toImageQuality,
              n.grating.dispersion,
              n.grating.referenceResolution,
              n.grating.blazeWavelength,
              DefaultGmosNorthDetector.pixelSize
            )

          // Under nod & shuffle the default Y binning is the one the mask was designed for, which
          // only the ODB knows.
          val mode: GmosCcdMode =
            if n.nodAndShuffle.isDefined then gmosCcdMode(n.xBin, n.yBin, n.ampGain, n.ampReadMode)
            else
              applyGmosCcdModesOverrides(
                n.explicitXBin,
                n.explicitYBin,
                n.explicitAmpReadMode,
                n.explicitAmpGain
              )(defaultMode)

          InstrumentOverrides.GmosSpectroscopy(n.centralWavelength, mode, n.roi)
      case s: ObservingMode.GmosSouthMos =>
        profiles(targets).map: ps =>
          val defaultMode: GmosCcdMode =
            GmosCcdMode.Default.Mos(
              ps,
              s.customMask.slitWidth.width,
              constraints.imageQuality.toImageQuality,
              s.grating.dispersion,
              s.grating.referenceResolution,
              s.grating.blazeWavelength,
              DefaultGmosSouthDetector.pixelSize
            )

          // Under nod & shuffle the default Y binning is the one the mask was designed for, which
          // only the ODB knows.
          val mode: GmosCcdMode =
            if s.nodAndShuffle.isDefined then gmosCcdMode(s.xBin, s.yBin, s.ampGain, s.ampReadMode)
            else
              applyGmosCcdModesOverrides(
                s.explicitXBin,
                s.explicitYBin,
                s.explicitAmpReadMode,
                s.explicitAmpGain
              )(defaultMode)

          InstrumentOverrides.GmosSpectroscopy(s.centralWavelength, mode, s.roi, none)
      case n: ObservingMode.GmosNorthIfu =>
        InstrumentOverrides
          .GmosSpectroscopy(
            n.centralWavelength,
            gmosCcdMode(n.xBin, n.yBin, n.ampGain, n.ampReadMode),
            n.roi,
            n.ifuAnalysis.some
          )
          .some
      case s: ObservingMode.GmosSouthIfu =>
        InstrumentOverrides
          .GmosSpectroscopy(
            s.centralWavelength,
            gmosCcdMode(s.xBin, s.yBin, s.ampGain, s.ampReadMode),
            s.roi,
            s.ifuAnalysis.some
          )
          .some
      case _                             => none

  // Imaging modes can return multiple configs due to multiple filters, and GNIRS
  // spectroscopy due to multiple central wavelengths.
  // And exchange modes return an empty list.
  def toInstrumentConfig(targets: TargetList): List[ItcInstrumentConfig] =
    import ObservingMode.*
    val modeOverride: Option[InstrumentOverrides.GmosSpectroscopy] = toModeOverride(targets)

    observingMode.toOption.flatten
      .foldMap:
        case n: GmosNorthLongSlit                =>
          modeOverride.foldMap: o =>
            List(
              ItcInstrumentConfig
                .GmosNorthSpectroscopy(n.grating, n.fpu.some, n.filter, n.exposureTimeMode, o.some)
            )
        case s: GmosSouthLongSlit                =>
          modeOverride.foldMap: o =>
            List(
              ItcInstrumentConfig
                .GmosSouthSpectroscopy(s.grating, s.fpu.some, s.filter, s.exposureTimeMode, o.some)
            )
        case n: GmosNorthMos                     =>
          modeOverride.foldMap: o =>
            List(
              ItcInstrumentConfig.GmosNorthSpectroscopy(
                grating = n.grating,
                fpu = none,
                filter = n.filter,
                exposureTimeMode = n.exposureTimeMode,
                modeOverrides = o.some,
                customSlitWidth = n.customMask.slitWidth.some
              )
            )
        case s: GmosSouthMos                     =>
          modeOverride.foldMap: o =>
            List(
              ItcInstrumentConfig.GmosSouthSpectroscopy(
                grating = s.grating,
                fpu = none,
                filter = s.filter,
                exposureTimeMode = s.exposureTimeMode,
                modeOverrides = o.some,
                customSlitWidth = s.customMask.slitWidth.some
              )
            )
        case m: GmosNorthIfu                     =>
          modeOverride.foldMap: o =>
            List(
              ItcInstrumentConfig.GmosNorthSpectroscopy(
                grating = m.grating,
                fpu = m.fpu.fpu.some,
                filter = m.filter,
                exposureTimeMode = m.exposureTimeMode,
                modeOverrides = o.some
              )
            )
        case m: GmosSouthIfu                     =>
          modeOverride.foldMap: o =>
            List(
              ItcInstrumentConfig.GmosSouthSpectroscopy(
                grating = m.grating,
                fpu = m.fpu.fpu.some,
                filter = m.filter,
                exposureTimeMode = m.exposureTimeMode,
                modeOverrides = o.some
              )
            )
        case n: GmosNorthImaging                 =>
          val ccdMode =
            gmosCcdMode(GmosXBinning(n.bin), GmosYBinning(n.bin), n.ampGain, n.ampReadMode)
          n.filters.toList
            .map(f =>
              ItcInstrumentConfig.GmosNorthImaging(f.filter, f.exposureTimeMode, ccdMode.some)
            )
        case n: GmosSouthImaging                 =>
          val ccdMode =
            gmosCcdMode(GmosXBinning(n.bin), GmosYBinning(n.bin), n.ampGain, n.ampReadMode)
          n.filters.toList
            .map(f =>
              ItcInstrumentConfig.GmosSouthImaging(f.filter, f.exposureTimeMode, ccdMode.some)
            )
        case f: ObservingMode.Flamingos2LongSlit =>
          List(
            ItcInstrumentConfig
              .Flamingos2Spectroscopy(
                f.disperser,
                f.filter,
                f.fpu.some,
                f.explicitReadMode,
                f.exposureTimeMode
              )
          )
        case f: ObservingMode.Flamingos2Mos      =>
          List(
            ItcInstrumentConfig
              .Flamingos2Spectroscopy(f.disperser,
                                      f.filter,
                                      none,
                                      f.explicitReadMode,
                                      f.exposureTimeMode,
                                      f.customMask.slitWidth.some
              )
          )
        case f: ObservingMode.Flamingos2Imaging  =>
          f.filters.toList
            .map: f =>
              ItcInstrumentConfig.Flamingos2Imaging(f.filter,
                                                    f.exposureTimeMode,
                                                    f.explicitReadMode
              )
        case g: ObservingMode.GnirsImaging       =>
          g.filters.toList
            .map(f =>
              ItcInstrumentConfig.GnirsImaging(
                f.filter,
                g.camera,
                f.exposureTimeMode,
                f.coadds,
                none,
                f.explicitReadMode
              )
            )
        case i: ObservingMode.Igrins2LongSlit    =>
          List(
            ItcInstrumentConfig.Igrins2Spectroscopy(i.exposureTimeMode)
          )
        case g: ObservingMode.GnirsLongSlit      =>
          // Each central wavelength is a separate configuration with its own ITC
          // calculation, as each imaging filter is.
          g.centralWavelengths.toList
            .map: w =>
              ItcInstrumentConfig
                .GnirsSpectroscopy(
                  g.grating,
                  GnirsFpu.Spectroscopy.Slit(g.fpu),
                  g.filter,
                  g.prism,
                  g.camera,
                  w.exposureTimeMode,
                  InstrumentOverrides
                    .GnirsSpectroscopy(w.centralWavelength, w.coadds, w.explicitReadMode)
                    .some,
                  none
                )
        case g: ObservingMode.GnirsIfu           =>
          // Each central wavelength is a separate configuration with its own ITC
          // calculation, as each imaging filter is.
          g.centralWavelengths.toList
            .map: w =>
              ItcInstrumentConfig
                .GnirsSpectroscopy(
                  g.grating,
                  GnirsFpu.Spectroscopy.Ifu(g.fpu),
                  g.filter,
                  g.prism,
                  g.camera,
                  w.exposureTimeMode,
                  InstrumentOverrides
                    .GnirsSpectroscopy(w.centralWavelength, w.coadds, w.explicitReadMode)
                    .some,
                  none
                )
        case g: ObservingMode.GhostIfu           =>
          val red  = ItcInstrumentConfig.GhostIfu.GhostDetector.Red(
            g.red.timeAndCount.some,
            g.red.readMode,
            g.red.binning
          )
          val blue = ItcInstrumentConfig.GhostIfu.GhostDetector.Blue(
            g.blue.timeAndCount.some,
            g.blue.readMode,
            g.blue.binning
          )
          List(
            ItcInstrumentConfig.GhostIfu(
              g.resolutionMode,
              g.stepCount,
              g.signalToNoiseAt,
              red,
              blue
            )
          )
        case _: ObservingMode.ScorpioLongSlit    => List.empty
        case _: ObservingMode.ScorpioImaging     => List.empty
        case _: ObservingMode.Visitor            => List.empty
        case _: ObservingMode.KeckExchange       => List.empty
        case _: ObservingMode.SubaruExchange     => List.empty
        case _: ObservingMode.DaytimeCalibration => List.empty

  lazy val constraintsSummary: String =
    s"${constraints.imageQuality.toImageQuality.label} ${constraints.cloudExtinction.toCloudExtinction.label}" +
      s" ${constraints.skyBackground.label} ${constraints.waterVapor.label}"

  lazy val disabledStates =
    Enumerated[
      ObservationWorkflowState
    ].all.toSet -- workflow.value.validTransitions.toSet - workflow.value.state

  val isInactive = workflow.value.state === ObservationWorkflowState.Inactive

  inline def isCalibration: Boolean        = calibrationRole.isDefined
  // Whether this can own an observation calibration group, ie: science or a specphot standard.
  lazy val isObsCalibrationParent: Boolean =
    calibrationRole.forall(_ === CalibrationRole.SpectroPhotometric)
  // Daytime calibrations are created and edited by staff, not by the ODB.
  lazy val isOdbCalibration: Boolean       = calibrationRole.exists(_.autoGenerated)
  // A user-defined telluric is edited like a science observation.
  lazy val isLockedCalibration: Boolean    = isOdbCalibration && !isUserDefinedTelluric.value
  lazy val isSuspended                     = workflow.value.state === ObservationWorkflowState.Suspended
  // Started but not completed. A suspended observation is still ongoing as far as
  // editing goes: the ODB applies the same restrictions to both.
  lazy val isOngoing                       =
    workflow.value.state === ObservationWorkflowState.Ongoing || isSuspended
  lazy val isCompleted                     = workflow.value.state === ObservationWorkflowState.Completed
  lazy val isExecuted: Boolean             = isOngoing || isCompleted
  lazy val isUnobservedTelluric: Boolean   =
    calibrationRole.contains(CalibrationRole.Telluric) && !isExecuted

  /**
   * Whether the groups containing this observation still want it, as the ODB gives it in
   * `Observation.groupStanding`: the standing of its group, or viable and ready outside any group.
   * The ODB calculates the standings of a group tree from the top down, so a group's standing
   * already accounts for every group enclosing it. That's always the observation's own group, even
   * an observation calibration group, whose progress can decide its members' standing. Taking it
   * from the cached group keeps it current, since the ODB reports a recalculated standing only for
   * the group. `None` when the group, or its standing, isn't loaded.
   */
  def groupStanding(groups: GroupList): Option[CalculatedValue[GroupStanding]] =
    groupId.fold(GroupStanding.Viable.asReady.some)(id => groups.get(id).flatMap(_.standing))

  inline def newConfigurationRequestApplies(config: Configuration): Boolean =
    (hasNotRequestedCode || hasDeniedValidationCode) &&
      configuration.fold(false)(config.subsumes)

  inline def hasValidationErrors: Boolean =
    !workflow.value.validationErrors.isEmpty

  inline def hasValidationCode(code: ObservationValidationCode): Boolean =
    workflow.value.validationErrors.exists(_.code === code)

  // The severity of one of this observation's validations, given the warnings its program has
  // dismissed. Dismissal is recorded per code at the program level, so an observation can carry
  // a mix of dismissed and non-dismissed warnings.
  def severityOf(
    code:              ObservationValidationCode,
    dismissedWarnings: DismissedWarnings
  ): ObsValidationSeverity =
    ObsValidationSeverity.of(code, dismissedWarnings)

  // The single, most severe, severity for the whole observation, if it has any validations.
  def validationSeverity(
    dismissedWarnings: DismissedWarnings
  ): Option[ObsValidationSeverity] =
    workflow.value.validationErrors.map(ov => severityOf(ov.code, dismissedWarnings)).maximumOption

  // If an observation has a ConfigurationRequest* error, it is the only error they will have
  inline def hasPendingRequestCode: Boolean =
    hasValidationCode(ObservationValidationCode.ConfigurationRequestPending)

  inline def hasNotRequestedCode: Boolean =
    hasValidationCode(ObservationValidationCode.ConfigurationRequestNotRequested)

  inline def hasDeniedValidationCode: Boolean =
    hasValidationCode(ObservationValidationCode.ConfigurationRequestDenied)

  // if it has any of the ConfigurationRequest* errors. We filter these out of the validations table.
  inline def hasConfigurationRequestError: Boolean =
    hasPendingRequestCode || hasNotRequestedCode // We will show DENIED

  // update the validation status to pending and add the configuration request id
  inline def updateToPending(crId: ConfigurationRequest.Id): Observation =
    Observation.validationErrors
      .replace(List(ObservationValidation.configurationRequestPending))
      .andThen(Observation.configurationRequestIds.modify(_ + crId))(
        this
      )

  def updateToPendingIfConfigurationApplies(request: ConfigurationRequest): Observation =
    if (newConfigurationRequestApplies(request.configuration)) updateToPending(request.id)
    else this

  private def scienceTargets(allTargets: TargetList): List[Target] =
    scienceTargetIds.toList.map(id => allTargets.get(id).map(_.target)).flattenOption

  // The targets needed to find a tracking for the asterism. If there are any
  // ToOs, a None is returned because the asterism can't be tracked.
  def scienceTargetsForTracking(allTargets: TargetList): Option[NonEmptyList[Target]] =
    scienceTargets(allTargets)
      .traverse:
        case Target.Opportunity(_, _, _) => none
        case t                           => t.some
      .flatMap(NonEmptyList.fromList)

  // Does the asterism hold an opportunity target? This is about the asterism only; whether the
  // observation is a Target of Opportunity is its declared `tooActivation`.
  def hasTargetOfOpportunity(allTargets: TargetList): Boolean =
    scienceTargets(allTargets).exists(Target.opportunity.getOption(_).isDefined)

  // Designated by the user to run without a guide star.
  def isUnguided: Boolean =
    explicitGuideProbe.exists(_.isUnguided)

  def needsAGS(allTargets: TargetList): Boolean =
    // revert logic, question should we run ags for asterisms with a combination
    // of sidereal and ToOs?
    calibrationRole.forall(_.needsAGS) && !hasTargetOfOpportunity(allTargets) && !isUnguided

object Observation:
  type Id = lucuma.core.model.Observation.Id
  val Id = lucuma.core.model.Observation.Id

  val id                       = Focus[Observation](_.id)
  val reference                = Focus[Observation](_.reference)
  val title                    = Focus[Observation](_.title)
  val subtitle                 = Focus[Observation](_.subtitle)
  val scienceTargetIds         = Focus[Observation](_.scienceTargetIds)
  val selectedGuideStar        = Focus[Observation](_.selectedGuideStar)
  val constraints              = Focus[Observation](_.constraints)
  val centralWavelength        = Focus[Observation](_.centralWavelength)
  val schedulingConstraints    = Focus[Observation](_.schedulingConstraints)
  val tooActivation            = Focus[Observation](_.tooActivation)
  // Setting an activation that requires it also makes the observation `Uninterruptible`, as the
  // ODB does. Lowering the activation leaves the scheduling mode alone.
  val tooActivationWithMode    =
    Lens[Observation, TooActivation](_.tooActivation): a =>
      o =>
        val withActivation = o.copy(tooActivation = a)
        if a.requiresUninterruptible then
          schedulingConstraints
            .andThen(SchedulingConstraints.schedulingMode)
            .replace(SchedulingMode.Uninterruptible)(withActivation)
        else withActivation
  val attachmentIds            = Focus[Observation](_.attachmentIds)
  val scienceRequirements      = Focus[Observation](_.scienceRequirements)
  val basicConfigSummary       = Focus[Observation](_.basicConfigSummary)
  val observingMode            = Focus[Observation](_.observingMode)
  val observationTime          = Focus[Observation](_.observationTime)
  val observationDuration      = Focus[Observation](_.observationDuration)
  val posAngleConstraint       = Focus[Observation](_.posAngleConstraint)
  val observerNotes            = Focus[Observation](_.observerNotes)
  val calibrationRole          = Focus[Observation](_.calibrationRole)
  val isUserDefinedTelluric    = Focus[Observation](_.isUserDefinedTelluric)
  val scienceBand              = Focus[Observation](_.scienceBand)
  val priority                 = Focus[Observation](_.priority)
  val configuration            = Focus[Observation](_.configuration)
  val configurationRequestIds  = Focus[Observation](_.configurationRequestIds)
  val workflow                 = Focus[Observation](_.workflow)
  val workflowState            = workflow.andThen(CalculatedValue.value).andThen(ObservationWorkflow.state)
  val workflowValidTransitions =
    workflow.andThen(CalculatedValue.value).andThen(ObservationWorkflow.validTransitions)
  val validationErrors         =
    workflow.andThen(CalculatedValue.value).andThen(ObservationWorkflow.validationErrors)
  val groupId                  = Focus[Observation](_.groupId)
  val groupIndex               = Focus[Observation](_.groupIndex)
  val execution                = Focus[Observation](_.execution)
  val digest                   = execution.andThen(Execution.digest)

  // Unlawful: `get` collapses both Pending and Ready(None) to None, and `set`
  // always writes Ready, discarding any Pending/Error state. Only safe where the
  // Pot is known to be Ready.
  private def unlawfulPotOptionLens[A]: Lens[Pot[Option[A]], Option[A]] =
    Lens[Pot[Option[A]], Option[A]](_.toOption.flatten)(x => _ => Pot.Ready(x))

  // View into the full observing mode as an Option. Used by editors that can
  // only run once the detail query has populated observingMode.
  val observingModeOption: Lens[Observation, Option[ObservingMode]] =
    observingMode.andThen(unlawfulPotOptionLens[ObservingMode])

  val groupInfo: Lens[Observation, (Option[Group.Id], NonNegShort)] =
    (groupId, groupIndex).disjointZip

  val blindOffset: Lens[Observation, BlindOffset]               = Focus[Observation](_.blindOffset)
  val useBlindOffset: Lens[Observation, Boolean]                = blindOffset.andThen(BlindOffset.useBlindOffset)
  val blindOffsetTargetId: Lens[Observation, Option[Target.Id]] =
    blindOffset.andThen(BlindOffset.blindOffsetTargetId)
  val blindOffsetType: Lens[Observation, BlindOffsetType]       =
    blindOffset.andThen(BlindOffset.blindOffsetType)
  val cassRotator: Lens[Observation, CassRotator]               = Focus[Observation](_.cassRotator)
  // The user-supplied override of the Base Position. None means the computed base applies.
  val explicitBase: Lens[Observation, Option[Coordinates]]      = Focus[Observation](_.explicitBase)
  // The user-selected guide probe. None means the default for the mode applies.
  val explicitGuideProbe: Lens[Observation, Option[GuideProbe]] =
    Focus[Observation](_.explicitGuideProbe)
  // None when the observation does not observe behind Altair.
  val altair: Lens[Observation, Option[AltairConfiguration]]    = Focus[Observation](_.altair)
  val qa: Lens[Observation, ObservationQa]                      = Focus[Observation](_.qa)

  val guiding: Lens[Observation, GuidingConfiguration] =
    Lens[Observation, GuidingConfiguration](o =>
      GuidingConfiguration(o.explicitGuideProbe, o.altair)
    )(g => _.copy(explicitGuideProbe = g.explicitGuideProbe, altair = g.altair))

  val calculatedValues
    : Lens[Observation,
           (CalculatedValue[ObservationWorkflow], CalculatedValue[Option[ObservationDigest]])
    ] =
    (workflow, digest).disjointZip

  // unlawful because it also updates the list of valid transitions, but
  // is needed for optimistically setting the state in the ObsBadge
  val unlawfulWorkflowState: Lens[Observation, ObservationWorkflowState] =
    Lens[Observation, ObservationWorkflowState](_.workflow.value.state)(newState =>
      o =>
        val oldState = o.workflow.value.state
        if (oldState === newState) o
        else
          val newAllowed = oldState +: o.workflow.value.validTransitions.filterNot(_ === newState)
          workflowState.replace(newState).andThen(workflowValidTransitions.replace(newAllowed))(o)
    )

  private case class TargetIdWrapper(id: Target.Id) derives Decoder

  /**
   * The guide star selected by hand, from the fields of a `GuideTargetSelection`. A catalog name
   * that is not a `GuideStarName` is read as no selection, so it can't break the observation.
   */
  def guideStarSelection(
    catalogName:       Option[NonEmptyString],
    observationTarget: Option[Option[Target.Id]]
  ): Option[GuideStarId] =
    catalogName.fold(observationTarget.map(GuideStarId.ObservationTarget(_))): name =>
      GuideStarName.from(name.value).toOption.flatMap(GuideStarId.fromCatalogName)

  private case class ObservationGuideTargetSelection(targetId: Option[Target.Id]) derives Decoder

  private val GuideTargetSelectionObjectDecoder: Decoder[Option[GuideStarId]] =
    Decoder.instance: c =>
      for
        catalogName       <- c.get[Option[NonEmptyString]]("catalogName")
        observationTarget <- c.get[Option[ObservationGuideTargetSelection]]("observationTarget")
      yield guideStarSelection(catalogName, observationTarget.map(_.targetId))

  /** A nullable `GuideTargetSelection`; null or missing is automatic selection. */
  val GuideTargetSelectionDecoder: Decoder[Option[GuideStarId]] =
    Decoder.decodeOption(using GuideTargetSelectionObjectDecoder).map(_.flatten)
  private case class AttachmentIdWrapper(id: Attachment.Id) derives Decoder
  private case class ConfigurationRequestIdWrapper(id: ConfigurationRequest.Id) derives Decoder

  // The bulk-summary query returns only BasicConfiguration fields for `observingMode`, which
  // must fail the full decode so the mode stays Pending until it is hydrated.
  private[model] def decodeObservingModes(
    c: ACursor
  ): Decoder.Result[(Option[BasicConfiguration], Pot[Option[ObservingMode]])] =
    val fullMode: Pot[Option[ObservingMode]] =
      c.as[Option[ObservingMode]].fold(_ => Pot.Pending, Pot.Ready(_))
    fullMode.toOption.flatten match
      case Some(mode) => (mode.toBasicConfiguration.some, fullMode).asRight
      case None       => c.as[Option[BasicConfiguration]].map((_, fullMode))

  given Decoder[Observation] = Decoder.instance(c =>
    for {
      id                    <- c.get[Observation.Id]("id")
      reference             <- c.downField("reference")
                                 .downField("label")
                                 .success
                                 .traverse(_.as[Option[ObservationReference]])
      title                 <- c.get[String]("title")
      subtitle              <- c.get[Option[NonEmptyString]]("subtitle")
      targetEnv              = c.downField("targetEnvironment")
      scienceTargetIds      <- targetEnv.get[List[TargetIdWrapper]]("asterism")
      selectedGuideStar     <- targetEnv
                                 .downField("guideTargetSelection")
                                 .as[Option[GuideStarId]](using GuideTargetSelectionDecoder)
      constraints           <- c.get[ConstraintSet]("constraintSet")
      schedulingConstraints <- c.get[SchedulingConstraints]("schedulingConstraints")
      tooActivation         <- c.downField("schedulingConstraints").get[TooActivation]("tooActivation")
      attachmentIds         <- c.get[List[AttachmentIdWrapper]]("attachments")
      scienceRequirements   <- c.get[ScienceRequirements]("scienceRequirements")
      modes                 <- decodeObservingModes(c.downField("observingMode"))
      observationTime       <- c.get[Option[Timestamp]]("observationTime")
      observationDur        <- c.get[Option[TimeSpan]]("observationDuration")
      posAngleConstraint    <- c.get[PosAngleConstraint]("posAngleConstraint")
      observerNotes         <- c.get[Option[NonEmptyString]]("observerNotes")
      calibrationRole       <- c.get[Option[CalibrationRole]]("calibrationRole")
      isUserDefinedTelluric <- c.get[IsUserDefinedTelluric]("isUserDefinedTelluric")
      scienceBand           <- c.get[Option[ScienceBand]]("scienceBand")
      priority              <- c.get[ObservationPriority]("priority")
      configuration         <- c.get[Configuration]("configuration").fold(_ => none.asRight, _.some.asRight)
      crIds                 <- c.get[List[ConfigurationRequestIdWrapper]]("configurationRequests")
      workflow              <- c.get[CalculatedValue[ObservationWorkflow]]("workflow")
      groupId               <- c.get[Option[Group.Id]]("groupId")
      groupIndex            <- c.get[NonNegShort]("groupIndex")
      execution             <- c.get[Execution]("execution")
      explicitBase          <- targetEnv.downField("explicitBase").as[Option[Coordinates]]
      blindOffset           <- targetEnv.as[BlindOffset]
      cassRotator           <- targetEnv.get[CassRotator]("cassRotator")
      explicitGuideProbe    <- targetEnv.get[Option[GuideProbe]]("explicitGuideProbe")
      altair                <- targetEnv.get[Option[AltairConfiguration]]("altair")
      qa                    <- c.get[ObservationQa]("qa")
    } yield Observation(
      id,
      reference.flatten,
      title,
      subtitle,
      SortedSet.from(scienceTargetIds.map(_.id)),
      selectedGuideStar,
      constraints,
      schedulingConstraints,
      tooActivation,
      SortedSet.from(attachmentIds.map(_.id)),
      scienceRequirements,
      modes._1,
      modes._2,
      observationTime.map(_.toInstant),
      observationDur,
      posAngleConstraint,
      ScienceRequirements.spectroscopy
        .getOption(scienceRequirements)
        .flatMap(_.wavelength)
        .map(CentralWavelength(_)),
      observerNotes,
      calibrationRole,
      isUserDefinedTelluric,
      scienceBand,
      priority,
      configuration,
      SortedSet.from(crIds.map(_.id)),
      workflow,
      groupId,
      groupIndex,
      execution,
      explicitBase,
      blindOffset,
      cassRotator,
      explicitGuideProbe,
      altair,
      qa
    )
  )
