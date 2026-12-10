// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.schemas.itc

import cats.Hash
import cats.data.EitherNec
import cats.data.NonEmptyChain
import cats.data.NonEmptyList
import cats.syntax.all.*
import explore.model.Constants
import explore.model.ExposureTimeRules
import explore.model.TargetList
import explore.model.itc.ItcQueryProblem
import explore.model.itc.ItcTarget
import explore.model.itc.ItcTargetProblem
import explore.modes.InstrumentOverrides
import explore.modes.ItcInstrumentConfig
import explore.optics.ModelOptics.*
import lucuma.core.enums.Flamingos2ReadMode
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.math.RadialVelocity
import lucuma.core.math.Wavelength
import lucuma.core.model.*
import lucuma.core.model.GmosIfuAnalysis
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.itc.ItcGhostDetector
import lucuma.itc.client.Flamingos2CustomMask
import lucuma.itc.client.Flamingos2FpuMask
import lucuma.itc.client.GmosCustomMask
import lucuma.itc.client.GmosFpu
import lucuma.itc.client.InstrumentMode
import lucuma.itc.client.TargetInput

import scala.collection.immutable.SortedSet

case class AllItcTargets(
  valid:   List[ItcTarget],
  invalid: List[(ItcTarget, ItcTargetProblem)]
):
  private def validNel: Option[NonEmptyList[ItcTarget]] = NonEmptyList.fromList(valid)

  private def problemsNec: Option[NonEmptyChain[ItcTargetProblem]] =
    NonEmptyChain.fromSeq(invalid.map(_._2))

  // Valid targets as an EitherNec
  def validNelOrProblems: EitherNec[ItcTargetProblem, NonEmptyList[ItcTarget]] =
    validNel.toRight(
      problemsNec.getOrElse(
        NonEmptyChain.one(ItcTargetProblem(None, ItcQueryProblem.GenericError(Constants.NoTargets)))
      )
    )

  // Targets with problems
  def queryProblems: List[(ItcTarget, ItcQueryProblem)] =
    invalid.map((t, p) => (t, p.problem))

trait syntax:

  extension (row: ItcInstrumentConfig)
    // GHOST NOTE: This will need to return anEitherNec[ItcQueryProblem, ItcAsterismGraphResults]]
    // and take the list of targets or their number as a parameter to validate the GHOST mode.
    // (Standard resolution can have one or 2 targets, high resolution can only have one.)
    // Actually, we may need to validate the targets earlier, because the GHOST ItcInstrumentConfig
    // will need to assign targets to CCDs.
    // It will also need to validate that the ETM is Time and Count.
    def toItcClientMode(targetCount: Int): EitherNec[ItcQueryProblem, InstrumentMode] =
      def validateGhostMode(
        ghost:       ItcInstrumentConfig.GhostIfu,
        targetCount: Int
      ): EitherNec[ItcQueryProblem, InstrumentMode] =
        if (ghost.resolutionMode == GhostResolutionMode.Standard && targetCount > 2)
          ItcQueryProblem
            .GenericError:
              s"GHOST standard resolution mode supports up to 2 targets, but $targetCount were provided."
            .leftNec
        else if (ghost.resolutionMode == GhostResolutionMode.High && targetCount > 1)
          ItcQueryProblem
            .GenericError:
              s"GHOST high resolution mode supports only 1 target, but $targetCount were provided."
            .leftNec
        else
          val red  = ghost.redDetector.value
          val blue = ghost.blueDetector.value
          (red.timeAndCount, blue.timeAndCount)
            .mapN: (redTC, blueTC) =>
              // Need to put the signalToNoiseAt into the individual detectors for the IT
              val itcRed: ItcGhostDetector  =
                ItcGhostDetector(redTC.copy(at = ghost.signalToNoiseAt), red.readMode, red.binning)
              val itcBlue: ItcGhostDetector =
                ItcGhostDetector(
                  blueTC.copy(at = ghost.signalToNoiseAt),
                  blue.readMode,
                  blue.binning
                )
              InstrumentMode
                .GhostSpectroscopy(
                  ghost.stepCount,
                  ghost.resolutionMode,
                  redDetector = itcRed,
                  blueDetector = itcBlue
                )
                .rightNec
            .getOrElse(
              ItcQueryProblem
                .GenericError("GHOST only supports Time and Count exposure mode.")
                .leftNec
            )

      // The ITC only uses the read mode in time-and-count mode; in S/N mode it is ignored.
      def gnirsReadModeFor(etm: ExposureTimeMode): GnirsReadMode = etm match
        case ExposureTimeMode.TimeAndCountMode(t, _, _) => GnirsReadMode.forExposureTime(t)
        case _                                          => GnirsReadMode.Bright

      row match
        case ItcInstrumentConfig
              .GmosNorthSpectroscopy(grating, fpu, filter, etm, modeOverrides, customSlitWidth) =>
          val roi: Option[GmosRoi]                 = modeOverrides.map(_.roi)
          val ccd: Option[GmosCcdMode]             = modeOverrides.map(_.ccdMode)
          val ifuAnalysis: Option[GmosIfuAnalysis] = modeOverrides.flatMap(_.ifuAnalysis)
          val itcFpu: Option[GmosFpu.North]        =
            fpu
              .map(builtinFpu => GmosFpu.North(builtinFpu.asRight))
              .orElse(customSlitWidth.map(sw => GmosFpu.North(GmosCustomMask(sw).asLeft)))
          modeOverrides
            .map(_.centralWavelength.value)
            .flatMap: (cw: Wavelength) =>
              itcFpu.map: gmosFpu =>
                InstrumentMode
                  // `ifuAnalysis` is named because a defaulted `port` sits before it.
                  .GmosNorthSpectroscopy(
                    etm,
                    cw,
                    grating,
                    filter,
                    gmosFpu,
                    ccd,
                    roi,
                    ifuAnalysis = ifuAnalysis
                  )
                  .rightNec
            .getOrElse(ItcQueryProblem.MissingWavelength.leftNec)
        case ItcInstrumentConfig
              .GmosSouthSpectroscopy(grating, fpu, filter, etm, modeOverrides, customSlitWidth) =>
          val roi: Option[GmosRoi]                 = modeOverrides.map(_.roi)
          val ccd: Option[GmosCcdMode]             = modeOverrides.map(_.ccdMode)
          val ifuAnalysis: Option[GmosIfuAnalysis] = modeOverrides.flatMap(_.ifuAnalysis)
          val itcFpu: Option[GmosFpu.South]        =
            fpu
              .map(builtinFpu => GmosFpu.South(builtinFpu.asRight))
              .orElse(customSlitWidth.map(sw => GmosFpu.South(GmosCustomMask(sw).asLeft)))
          modeOverrides
            .map(_.centralWavelength.value)
            .flatMap: (cw: Wavelength) =>
              itcFpu.map: gmosFpu =>
                InstrumentMode
                  // `ifuAnalysis` is named because a defaulted `port` sits before it.
                  .GmosSouthSpectroscopy(
                    etm,
                    cw,
                    grating,
                    filter,
                    gmosFpu,
                    ccd,
                    roi,
                    ifuAnalysis = ifuAnalysis
                  )
                  .rightNec
            .getOrElse(ItcQueryProblem.MissingWavelength.leftNec)
        case ItcInstrumentConfig
              .Flamingos2Spectroscopy(disperser, filter, fpu, rm, etm, customSlitWidth) =>
          val itcFpu: Option[Flamingos2FpuMask] =
            fpu
              .map(Flamingos2FpuMask.builtin)
              .orElse(
                customSlitWidth.map(sw => Flamingos2FpuMask.customMask(Flamingos2CustomMask(sw)))
              )
          itcFpu
            .map: mask =>
              InstrumentMode.Flamingos2Spectroscopy(etm, disperser, filter, rm, mask).rightNec
            .getOrElse(ItcQueryProblem.UnsupportedMode.leftNec)
        case ItcInstrumentConfig.GmosNorthImaging(filter, etm, ccd)                =>
          InstrumentMode.GmosNorthImaging(etm, filter, ccd).rightNec
        case ItcInstrumentConfig.GmosSouthImaging(filter, etm, ccd)                =>
          InstrumentMode.GmosSouthImaging(etm, filter, ccd).rightNec
        case ItcInstrumentConfig.Flamingos2Imaging(filter, etm)                    =>
          InstrumentMode.Flamingos2Imaging(etm, filter, Flamingos2ReadMode.Bright).rightNec
        case ItcInstrumentConfig.GnirsImaging(filter, camera, etm, coadds, altair) =>
          InstrumentMode
            .GnirsImaging(
              etm,
              filter,
              camera,
              gnirsReadModeFor(etm),
              GnirsWellDepth.forCamera(camera),
              coadds = coadds,
              altair = altair
            )
            .rightNec
        case ItcInstrumentConfig
              .GnirsSpectroscopy(grating, fpu, filter, prism, camera, etm, modeOverrides, altair) =>
          // ITC supports the spectroscopy FPUs (long slit and IFU); the other FPUs
          // (acquisition mirror, pupil viewer, pinholes) are not calculable.
          modeOverrides
            .map: (overrides: InstrumentOverrides.GnirsSpectroscopy) =>
              GnirsFpu.spectroscopy
                .getOption(fpu)
                .map: spectroscopyFpu =>
                  InstrumentMode
                    .GnirsSpectroscopy(
                      etm,
                      overrides.centralWavelength.value,
                      filter,
                      spectroscopyFpu,
                      prism,
                      grating,
                      camera,
                      gnirsReadModeFor(etm),
                      GnirsWellDepth.forCamera(camera),
                      overrides.coadds,
                      altair = altair
                    )
                    .rightNec
                .getOrElse(ItcQueryProblem.UnsupportedMode.leftNec)
            .getOrElse(ItcQueryProblem.MissingWavelength.leftNec)
        case ItcInstrumentConfig.Igrins2Spectroscopy(etm)                          =>
          InstrumentMode.Igrins2Spectroscopy(etm).rightNec
        case g: ItcInstrumentConfig.GhostIfu                                       =>
          validateGhostMode(g, targetCount)
        case _                                                                     =>
          ItcQueryProblem.UnsupportedMode.leftNec

    // Rows in the modes tables take the requirements time as is, so it may break a rule the
    // instrument's own editor would reject. The ODB still computes a configured time that breaks
    // a rule and flags it, so the ITC graph doesn't check.
    def checkExposureRules(mode: InstrumentMode): EitherNec[ItcQueryProblem, Unit] =
      mode.exposureTimeMode match
        case ExposureTimeMode.TimeAndCountMode(t, _, _) =>
          NonEmptyChain
            .fromSeq(ExposureTimeRules.errors(ExposureTimeRules(row.instrument.some), t))
            .map(_.map(ItcQueryProblem.GenericError(_)))
            .toLeft(())
        case _                                          => ().rightNec

  // We may consider adjusting this to consider small variations of RV identical for the
  // purpose of doing ITC calculations
  private given Hash[RadialVelocity] = Hash.by(_.rv.value)
  private given Hash[SourceProfile]  = Hash.fromUniversalHashCode
  private given Hash[TargetInput]    = Hash.by(x => (x.sourceProfile, x.radialVelocity))
  private given Hash[ItcTarget]      = Hash.by(x => (x.name.value, x.input))

  extension (targetIds: SortedSet[Target.Id])
    // assumes all targets are present
    def toAsterism(allTargets: TargetList): List[Target] =
      targetIds.toList.map(targetId => allTargets.get(targetId).map(_.target)).flattenOption

    def toItcTargets(allTargets: TargetList): EitherNec[ItcTargetProblem, NonEmptyList[ItcTarget]] =
      toAsterism(allTargets).toItcTargets

    def toAllItcTargets(allTargets: TargetList): AllItcTargets =
      toAsterism(allTargets).allItcTargets

  extension (target: Target)
    def itcTargetWithProblem: (ItcTarget, Option[ItcTargetProblem]) =
      // ToOs have source profiles, but no RV, so we'll just use Zero
      val rv  = TargetRV.getOption(target).getOrElse(RadialVelocity.Zero)
      val itc = ItcTarget(target.name, TargetInput(Target.sourceProfile.get(target), rv))
      (itc, itc.itcProblem)

    def itcTarget: EitherNec[ItcTargetProblem, ItcTarget] =
      val (itc, problem) = itcTargetWithProblem
      problem.map(NonEmptyChain.one).toLeft(itc)

  extension (asterism: List[Target])
    def toItcTargets: EitherNec[ItcTargetProblem, NonEmptyList[ItcTarget]] =
      asterism
        .traverse(_.itcTarget)
        .map(_.hashDistinct)
        .flatMap:
          _.toNel
            .toRightNec(ItcTargetProblem(None, ItcQueryProblem.GenericError(Constants.NoTargets)))

    def allItcTargets: AllItcTargets =
      val distinctTargets = asterism.map(_.itcTargetWithProblem._1).distinct

      val valid   = distinctTargets.filter(_.itcProblem.isEmpty)
      val invalid = distinctTargets.flatMap(t => t.itcProblem.tupleLeft(t))
      AllItcTargets(valid, invalid)

object syntax extends syntax
