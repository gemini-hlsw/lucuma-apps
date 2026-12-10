// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model.arb

import cats.data.NonEmptyList
import cats.laws.discipline.arbitrary.*
import cats.syntax.all.*
import eu.timepit.refined.scalacheck.all.given
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.*
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDither
import lucuma.core.math.arb.ArbAngle
import lucuma.core.math.arb.ArbCoordinates
import lucuma.core.math.arb.ArbOffset
import lucuma.core.math.arb.ArbWavelength
import lucuma.core.math.arb.ArbWavelengthDither
import lucuma.core.model.Attachment
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.GmosIfuAnalysis
import lucuma.core.model.SlitTelescopeConfigs
import lucuma.core.model.TelluricType
import lucuma.core.model.arb.ArbExposureTimeMode
import lucuma.core.model.arb.ArbTelluricType
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.arb.ArbSlitTelescopeConfigs
import lucuma.core.model.sequence.arb.ArbStepConfig
import lucuma.core.model.sequence.arb.ArbTelescopeConfigSpec
import lucuma.core.model.sequence.flamingos2.Flamingos2AcquisitionMode
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.arb.ArbFlamingos2AcquisitionMode
import lucuma.core.model.sequence.flamingos2.arb.ArbFlamingos2DynamicConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.ghost.arb.ArbGhostDynamicConfig
import lucuma.core.model.sequence.gmos.DynamicConfig
import lucuma.core.model.sequence.gmos.arb.ArbDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsAcquisitionMode
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsFocusMotorStepsValue
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.model.sequence.gnirs.arb.ArbGnirsAcquisitionMode
import lucuma.core.model.sequence.gnirs.arb.ArbGnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.arb.ArbIgrins2DynamicConfig
import lucuma.core.util.TimeSpan
import lucuma.core.util.arb.ArbEnumerated
import lucuma.core.util.arb.ArbGid
import lucuma.core.util.arb.ArbNewType
import lucuma.core.util.arb.ArbTimeSpan
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.model.DaytimeCalibrationSet
import lucuma.schemas.model.DaytimeCalibrationSetup
import lucuma.schemas.model.GmosNodAndShuffleOption
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.model.TelescopeConfigGenerator
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

import scala.annotation.targetName

trait ArbObservingMode {
  import ArbAngle.given
  import ArbDynamicConfig.given
  import ArbFlamingos2DynamicConfig.given
  import ArbIgrins2DynamicConfig.given
  import ArbGnirsDynamicConfig.given
  import ArbGhostDynamicConfig.given
  import ArbStepConfig.given
  import ArbEnumerated.given

  given Arbitrary[GnirsFpu.Spectroscopy] = Arbitrary(
    Gen.oneOf(
      arbitrary[GnirsFpuSlit].map(GnirsFpu.Spectroscopy.Slit(_)),
      arbitrary[GnirsFpuIfu].map(GnirsFpu.Spectroscopy.Ifu(_))
    )
  )

  given Cogen[GnirsFpu.Spectroscopy] =
    Cogen[Either[GnirsFpuSlit, GnirsFpuIfu]].contramap:
      case GnirsFpu.Spectroscopy.Slit(s) => Left(s)
      case GnirsFpu.Spectroscopy.Ifu(i)  => Right(i)
  import ArbCoordinates.given
  import ArbEnumerated.given
  import ArbExposureTimeMode.given
  import ArbGid.given
  import ArbImagingVariant.given
  import ArbTelescopeConfigGenerator.given
  import ArbFlamingos2AcquisitionMode.given
  import ArbGnirsAcquisitionMode.given
  import ArbOffset.given
  import ArbSlitTelescopeConfigs.given
  import ArbTelescopeConfigSpec.given
  import ArbTelluricType.given
  import ArbTimeSpan.given
  import ArbWavelength.given
  import ArbWavelengthDither.given

  // `stepTime` multiplies these, so unbounded values overflow the TimeSpan.
  private val genTimePerPosition: Gen[TimeSpan] =
    Gen.choose(0L, 3_600_000_000L).map(TimeSpan.unsafeFromMicroseconds)
  private val genShuffleCycles: Gen[PosInt]     = Gen.choose(1, 1000).map(PosInt.unsafeFrom)

  given Arbitrary[GmosNodAndShuffleOption] =
    Arbitrary[GmosNodAndShuffleOption](
      for
        defaultTelescopeConfigA         <- arbitrary[TelescopeConfigSpec]
        explicitTelescopeConfigA        <- arbitrary[Option[TelescopeConfigSpec]]
        defaultTelescopeConfigB         <- arbitrary[TelescopeConfigSpec]
        explicitTelescopeConfigB        <- arbitrary[Option[TelescopeConfigSpec]]
        defaultUseElectronicOffsetting  <- arbitrary[Boolean]
        explicitUseElectronicOffsetting <- arbitrary[Option[Boolean]]
        defaultShuffleOffset            <- arbitrary[PosInt]
        explicitShuffleOffset           <- arbitrary[Option[PosInt]]
        defaultTimePerPosition          <- genTimePerPosition
        explicitTimePerPosition         <- Gen.option(genTimePerPosition)
        timePerPosition                 <- genTimePerPosition
        defaultShuffleCycles            <- genShuffleCycles
        explicitShuffleCycles           <- Gen.option(genShuffleCycles)
      yield GmosNodAndShuffleOption(
        defaultTelescopeConfigA,
        explicitTelescopeConfigA,
        defaultTelescopeConfigB,
        explicitTelescopeConfigB,
        defaultUseElectronicOffsetting,
        explicitUseElectronicOffsetting,
        defaultShuffleOffset,
        explicitShuffleOffset,
        defaultTimePerPosition,
        explicitTimePerPosition,
        timePerPosition,
        defaultShuffleCycles,
        explicitShuffleCycles
      )
    )

  given Cogen[GmosNodAndShuffleOption] =
    Cogen[
      (TelescopeConfigSpec,
       Option[TelescopeConfigSpec],
       TelescopeConfigSpec,
       Option[TelescopeConfigSpec],
       Boolean,
       Option[Boolean],
       PosInt,
       Option[PosInt],
       TimeSpan,
       Option[TimeSpan],
       TimeSpan,
       PosInt,
       Option[PosInt]
      )
    ].contramap(ns =>
      (ns.defaultTelescopeConfigA,
       ns.explicitTelescopeConfigA,
       ns.defaultTelescopeConfigB,
       ns.explicitTelescopeConfigB,
       ns.defaultUseElectronicOffsetting,
       ns.explicitUseElectronicOffsetting,
       ns.defaultShuffleOffset,
       ns.explicitShuffleOffset,
       ns.defaultTimePerPosition,
       ns.explicitTimePerPosition,
       ns.timePerPosition,
       ns.defaultShuffleCycles,
       ns.explicitShuffleCycles
      )
    )

  given given_Arbitrary_GmosNorthLongSlit_Acquisition
    : Arbitrary[ObservingMode.GmosNorthLongSlit.Acquisition] =
    Arbitrary[ObservingMode.GmosNorthLongSlit.Acquisition](
      for
        defaultFilter  <- arbitrary[GmosNorthFilter]
        explicitFilter <- arbitrary[Option[GmosNorthFilter]]
        defaultRoi     <- arbitrary[GmosLongSlitAcquisitionRoi]
        explicitRoi    <- arbitrary[Option[GmosLongSlitAcquisitionRoi]]
        etm            <- arbitrary[ExposureTimeMode]
      yield ObservingMode.GmosNorthLongSlit.Acquisition(
        defaultFilter,
        explicitFilter,
        defaultRoi,
        explicitRoi,
        etm
      )
    )

  given given_Cogen_GmosNorthLongSlit_Acquisition
    : Cogen[ObservingMode.GmosNorthLongSlit.Acquisition] =
    Cogen[
      (GmosNorthFilter,
       Option[GmosNorthFilter],
       GmosLongSlitAcquisitionRoi,
       Option[GmosLongSlitAcquisitionRoi],
       ExposureTimeMode
      )
    ]
      .contramap(a =>
        (a.defaultFilter, a.explicitFilter, a.defaultRoi, a.explicitRoi, a.exposureTimeMode)
      )

  given given_Arbitrary_GmosSouthLongSlit_Acquisition
    : Arbitrary[ObservingMode.GmosSouthLongSlit.Acquisition] =
    Arbitrary[ObservingMode.GmosSouthLongSlit.Acquisition](
      for
        defaultFilter  <- arbitrary[GmosSouthFilter]
        explicitFilter <- arbitrary[Option[GmosSouthFilter]]
        defaultRoi     <- arbitrary[GmosLongSlitAcquisitionRoi]
        explicitRoi    <- arbitrary[Option[GmosLongSlitAcquisitionRoi]]
        etm            <- arbitrary[ExposureTimeMode]
      yield ObservingMode.GmosSouthLongSlit.Acquisition(
        defaultFilter,
        explicitFilter,
        defaultRoi,
        explicitRoi,
        etm
      )
    )

  given given_Cogen_GmosSouthLongSlit_Acquisition
    : Cogen[ObservingMode.GmosSouthLongSlit.Acquisition] =
    Cogen[
      (GmosSouthFilter,
       Option[GmosSouthFilter],
       GmosLongSlitAcquisitionRoi,
       Option[GmosLongSlitAcquisitionRoi],
       ExposureTimeMode
      )
    ]
      .contramap(a =>
        (a.defaultFilter, a.explicitFilter, a.defaultRoi, a.explicitRoi, a.exposureTimeMode)
      )

  given Arbitrary[ObservingMode.GmosNorthLongSlit] =
    Arbitrary[ObservingMode.GmosNorthLongSlit](
      for
        initialGrating            <- arbitrary[GmosNorthGrating]
        grating                   <- arbitrary[GmosNorthGrating]
        initialFilter             <- arbitrary[Option[GmosNorthFilter]]
        filter                    <- arbitrary[Option[GmosNorthFilter]]
        initialFpu                <- arbitrary[GmosNorthFpu]
        fpu                       <- arbitrary[GmosNorthFpu]
        initialCentralWavelength  <- arbitrary[Wavelength]
        centralWavelength         <- arbitrary[Wavelength]
        defaultXBin               <- arbitrary[GmosXBinning]
        explicitXBin              <- arbitrary[Option[GmosXBinning]]
        defaultYBin               <- arbitrary[GmosYBinning]
        explicitYBin              <- arbitrary[Option[GmosYBinning]]
        defaultAmpReadMode        <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode       <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain            <- arbitrary[GmosAmpGain]
        explicitAmpGain           <- arbitrary[Option[GmosAmpGain]]
        defaultRoi                <- arbitrary[GmosRoi]
        explicitRoi               <- arbitrary[Option[GmosRoi]]
        defaultWavelengthDithers  <- arbitrary[NonEmptyList[WavelengthDither]]
        explicitWavelengthDithers <- arbitrary[Option[NonEmptyList[WavelengthDither]]]
        defaultTelescopeConfigs   <- arbitrary[SlitTelescopeConfigs]
        explicitTelescopeConfigs  <- arbitrary[Option[SlitTelescopeConfigs]]
        exposureTimeMode          <- arbitrary[ExposureTimeMode]
        acquisition               <- arbitrary[ObservingMode.GmosNorthLongSlit.Acquisition]
        nodAndShuffle             <- arbitrary[Option[GmosNodAndShuffleOption]]
      yield ObservingMode.GmosNorthLongSlit(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        CentralWavelength(initialCentralWavelength),
        CentralWavelength(centralWavelength),
        defaultXBin,
        explicitXBin,
        defaultYBin,
        explicitYBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi,
        defaultWavelengthDithers,
        explicitWavelengthDithers,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        acquisition,
        nodAndShuffle
      )
    )

  given Arbitrary[ObservingMode.GmosSouthLongSlit] =
    Arbitrary[ObservingMode.GmosSouthLongSlit](
      for
        initialGrating            <- arbitrary[GmosSouthGrating]
        grating                   <- arbitrary[GmosSouthGrating]
        initialFilter             <- arbitrary[Option[GmosSouthFilter]]
        filter                    <- arbitrary[Option[GmosSouthFilter]]
        initialFpu                <- arbitrary[GmosSouthFpu]
        fpu                       <- arbitrary[GmosSouthFpu]
        initialCentralWavelength  <- arbitrary[Wavelength]
        centralWavelength         <- arbitrary[Wavelength]
        defaultXBin               <- arbitrary[GmosXBinning]
        explicitXBin              <- arbitrary[Option[GmosXBinning]]
        defaultYBin               <- arbitrary[GmosYBinning]
        explicitYBin              <- arbitrary[Option[GmosYBinning]]
        defaultAmpReadMode        <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode       <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain            <- arbitrary[GmosAmpGain]
        explicitAmpGain           <- arbitrary[Option[GmosAmpGain]]
        defaultRoi                <- arbitrary[GmosRoi]
        explicitRoi               <- arbitrary[Option[GmosRoi]]
        defaultWavelengthDithers  <- arbitrary[NonEmptyList[WavelengthDither]]
        explicitWavelengthDithers <- arbitrary[Option[NonEmptyList[WavelengthDither]]]
        defaultTelescopeConfigs   <- arbitrary[SlitTelescopeConfigs]
        explicitTelescopeConfigs  <- arbitrary[Option[SlitTelescopeConfigs]]
        exposureTimeMode          <- arbitrary[ExposureTimeMode]
        acquisition               <- arbitrary[ObservingMode.GmosSouthLongSlit.Acquisition]
        nodAndShuffle             <- arbitrary[Option[GmosNodAndShuffleOption]]
      yield ObservingMode.GmosSouthLongSlit(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        CentralWavelength(initialCentralWavelength),
        CentralWavelength(centralWavelength),
        defaultXBin,
        explicitXBin,
        defaultYBin,
        explicitYBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi,
        defaultWavelengthDithers,
        explicitWavelengthDithers,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        acquisition,
        nodAndShuffle
      )
    )

  given Cogen[ObservingMode.GmosNorthLongSlit] =
    Cogen[
      (GmosNorthGrating,
       GmosNorthGrating,
       Option[GmosNorthFilter],
       Option[GmosNorthFilter],
       GmosNorthFpu,
       GmosNorthFpu,
       Wavelength,
       Wavelength,
       GmosXBinning,
       Option[GmosXBinning],
       GmosYBinning,
       Option[GmosYBinning],
       GmosAmpReadMode,
       Option[GmosAmpReadMode],
       GmosAmpGain,
       Option[GmosAmpGain],
       GmosRoi,
       Option[GmosRoi],
       NonEmptyList[WavelengthDither],
       Option[NonEmptyList[WavelengthDither]],
       SlitTelescopeConfigs,
       (Option[SlitTelescopeConfigs],
        ExposureTimeMode,
        ObservingMode.GmosNorthLongSlit.Acquisition,
        Option[GmosNodAndShuffleOption]
       )
      )
    ]
      .contramap(o =>
        (o.initialGrating,
         o.grating,
         o.initialFilter,
         o.filter,
         o.initialFpu,
         o.fpu,
         o.initialCentralWavelength.value,
         o.centralWavelength.value,
         o.defaultXBin,
         o.explicitXBin,
         o.defaultYBin,
         o.explicitYBin,
         o.defaultAmpReadMode,
         o.explicitAmpReadMode,
         o.defaultAmpGain,
         o.explicitAmpGain,
         o.defaultRoi,
         o.explicitRoi,
         o.defaultWavelengthDithers,
         o.explicitWavelengthDithers,
         o.defaultTelescopeConfigs,
         (o.explicitTelescopeConfigs, o.exposureTimeMode, o.acquisition, o.nodAndShuffle)
        )
      )

  given Cogen[ObservingMode.GmosSouthLongSlit] =
    Cogen[
      (GmosSouthGrating,
       GmosSouthGrating,
       Option[GmosSouthFilter],
       Option[GmosSouthFilter],
       GmosSouthFpu,
       GmosSouthFpu,
       Wavelength,
       Wavelength,
       GmosXBinning,
       Option[GmosXBinning],
       GmosYBinning,
       Option[GmosYBinning],
       GmosAmpReadMode,
       Option[GmosAmpReadMode],
       GmosAmpGain,
       Option[GmosAmpGain],
       GmosRoi,
       Option[GmosRoi],
       NonEmptyList[WavelengthDither],
       Option[NonEmptyList[WavelengthDither]],
       SlitTelescopeConfigs,
       (Option[SlitTelescopeConfigs],
        ExposureTimeMode,
        ObservingMode.GmosSouthLongSlit.Acquisition,
        Option[GmosNodAndShuffleOption]
       )
      )
    ]
      .contramap(o =>
        (o.initialGrating,
         o.grating,
         o.initialFilter,
         o.filter,
         o.initialFpu,
         o.fpu,
         o.initialCentralWavelength.value,
         o.centralWavelength.value,
         o.defaultXBin,
         o.explicitXBin,
         o.defaultYBin,
         o.explicitYBin,
         o.defaultAmpReadMode,
         o.explicitAmpReadMode,
         o.defaultAmpGain,
         o.explicitAmpGain,
         o.defaultRoi,
         o.explicitRoi,
         o.defaultWavelengthDithers,
         o.explicitWavelengthDithers,
         o.defaultTelescopeConfigs,
         (o.explicitTelescopeConfigs, o.exposureTimeMode, o.acquisition, o.nodAndShuffle)
        )
      )

  // The attachment is unset until the mask is designed, so both cases must be generated.
  given Arbitrary[ObservingMode.GmosCustomMask] =
    Arbitrary[ObservingMode.GmosCustomMask](
      for
        attachmentId <- Gen.option(arbitrary[Attachment.Id])
        slitWidth    <- arbitrary[GmosCustomSlitWidth]
      yield ObservingMode.GmosCustomMask(attachmentId, slitWidth)
    )

  given Cogen[ObservingMode.GmosCustomMask] =
    Cogen[(Option[Attachment.Id], GmosCustomSlitWidth)]
      .contramap(m => (m.attachmentId, m.slitWidth))

  given given_Arbitrary_GmosNorthMos_Acquisition
    : Arbitrary[ObservingMode.GmosNorthMos.Acquisition] =
    Arbitrary[ObservingMode.GmosNorthMos.Acquisition](
      for {
        defaultFilter    <- arbitrary[GmosNorthFilter]
        explicitFilter   <- arbitrary[Option[GmosNorthFilter]]
        exposureTimeMode <- arbitrary[ExposureTimeMode]
      } yield ObservingMode.GmosNorthMos.Acquisition(
        defaultFilter,
        explicitFilter,
        exposureTimeMode
      )
    )

  given given_Cogen_GmosNorthMos_Acquisition: Cogen[ObservingMode.GmosNorthMos.Acquisition] =
    Cogen[
      (GmosNorthFilter, Option[GmosNorthFilter], ExposureTimeMode)
    ]
      .contramap(a => (a.defaultFilter, a.explicitFilter, a.exposureTimeMode))

  given given_Arbitrary_GmosSouthMos_Acquisition
    : Arbitrary[ObservingMode.GmosSouthMos.Acquisition] =
    Arbitrary[ObservingMode.GmosSouthMos.Acquisition](
      for {
        defaultFilter    <- arbitrary[GmosSouthFilter]
        explicitFilter   <- arbitrary[Option[GmosSouthFilter]]
        exposureTimeMode <- arbitrary[ExposureTimeMode]
      } yield ObservingMode.GmosSouthMos.Acquisition(
        defaultFilter,
        explicitFilter,
        exposureTimeMode
      )
    )

  given given_Cogen_GmosSouthMos_Acquisition: Cogen[ObservingMode.GmosSouthMos.Acquisition] =
    Cogen[
      (GmosSouthFilter, Option[GmosSouthFilter], ExposureTimeMode)
    ]
      .contramap(a => (a.defaultFilter, a.explicitFilter, a.exposureTimeMode))

  // `GmosIfuAnalysis` is a sum with no arbitrary in core's testkit.
  given Arbitrary[GmosIfuAnalysis] =
    Arbitrary[GmosIfuAnalysis](
      arbitrary[Angle].flatMap: a =>
        Gen.oneOf(GmosIfuAnalysis.Sum(a), GmosIfuAnalysis.Single(a))
    )

  given Cogen[GmosIfuAnalysis] =
    Cogen[(Boolean, Angle)].contramap:
      case GmosIfuAnalysis.Sum(radius)    => (true, radius)
      case GmosIfuAnalysis.Single(offset) => (false, offset)

  given given_Arbitrary_GmosNorthIfu_Acquisition
    : Arbitrary[ObservingMode.GmosNorthIfu.Acquisition] =
    Arbitrary[ObservingMode.GmosNorthIfu.Acquisition](
      for
        defaultFilter    <- arbitrary[GmosNorthFilter]
        explicitFilter   <- arbitrary[Option[GmosNorthFilter]]
        defaultRoi       <- arbitrary[GmosIfuAcquisitionRoi]
        explicitRoi      <- arbitrary[Option[GmosIfuAcquisitionRoi]]
        exposureTimeMode <- arbitrary[ExposureTimeMode]
      yield ObservingMode.GmosNorthIfu.Acquisition(
        defaultFilter,
        explicitFilter,
        defaultRoi,
        explicitRoi,
        exposureTimeMode
      )
    )

  given given_Cogen_GmosNorthIfu_Acquisition: Cogen[ObservingMode.GmosNorthIfu.Acquisition] =
    Cogen[
      (GmosNorthFilter,
       Option[GmosNorthFilter],
       GmosIfuAcquisitionRoi,
       Option[GmosIfuAcquisitionRoi],
       ExposureTimeMode
      )
    ]
      .contramap(a =>
        (a.defaultFilter, a.explicitFilter, a.defaultRoi, a.explicitRoi, a.exposureTimeMode)
      )

  given Arbitrary[ObservingMode.GmosNorthIfu] =
    Arbitrary[ObservingMode.GmosNorthIfu](
      for
        initialGrating            <- arbitrary[GmosNorthGrating]
        grating                   <- arbitrary[GmosNorthGrating]
        initialFilter             <- arbitrary[Option[GmosNorthFilter]]
        filter                    <- arbitrary[Option[GmosNorthFilter]]
        initialFpu                <- arbitrary[GmosNorthIfuFpu]
        fpu                       <- arbitrary[GmosNorthIfuFpu]
        initialCentralWavelength  <- arbitrary[Wavelength]
        centralWavelength         <- arbitrary[Wavelength]
        defaultIfuAnalysis        <- arbitrary[GmosIfuAnalysis]
        explicitIfuAnalysis       <- arbitrary[Option[GmosIfuAnalysis]]
        defaultXBin               <- arbitrary[GmosXBinning]
        explicitXBin              <- arbitrary[Option[GmosXBinning]]
        defaultYBin               <- arbitrary[GmosYBinning]
        explicitYBin              <- arbitrary[Option[GmosYBinning]]
        defaultAmpReadMode        <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode       <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain            <- arbitrary[GmosAmpGain]
        explicitAmpGain           <- arbitrary[Option[GmosAmpGain]]
        defaultRoi                <- arbitrary[GmosRoi]
        explicitRoi               <- arbitrary[Option[GmosRoi]]
        defaultWavelengthDithers  <- arbitrary[NonEmptyList[WavelengthDither]]
        explicitWavelengthDithers <- arbitrary[Option[NonEmptyList[WavelengthDither]]]
        defaultTelescopeConfigs   <- arbitrary[NonEmptyList[TelescopeConfigSpec]]
        explicitTelescopeConfigs  <- arbitrary[Option[NonEmptyList[TelescopeConfigSpec]]]
        exposureTimeMode          <- arbitrary[ExposureTimeMode]
        acquisition               <- arbitrary[ObservingMode.GmosNorthIfu.Acquisition]
      yield ObservingMode.GmosNorthIfu(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        CentralWavelength(initialCentralWavelength),
        CentralWavelength(centralWavelength),
        defaultIfuAnalysis,
        explicitIfuAnalysis,
        defaultXBin,
        explicitXBin,
        defaultYBin,
        explicitYBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi,
        defaultWavelengthDithers,
        explicitWavelengthDithers,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        acquisition
      )
    )

  given Cogen[ObservingMode.GmosNorthIfu] =
    Cogen[(GmosNorthGrating, GmosNorthIfuFpu, ExposureTimeMode)].contramap(m =>
      (m.grating, m.fpu, m.exposureTimeMode)
    )

  given given_Arbitrary_GmosSouthIfu_Acquisition
    : Arbitrary[ObservingMode.GmosSouthIfu.Acquisition] =
    Arbitrary[ObservingMode.GmosSouthIfu.Acquisition](
      for
        defaultFilter    <- arbitrary[GmosSouthFilter]
        explicitFilter   <- arbitrary[Option[GmosSouthFilter]]
        defaultRoi       <- arbitrary[GmosIfuAcquisitionRoi]
        explicitRoi      <- arbitrary[Option[GmosIfuAcquisitionRoi]]
        exposureTimeMode <- arbitrary[ExposureTimeMode]
      yield ObservingMode.GmosSouthIfu.Acquisition(
        defaultFilter,
        explicitFilter,
        defaultRoi,
        explicitRoi,
        exposureTimeMode
      )
    )

  given given_Cogen_GmosSouthIfu_Acquisition: Cogen[ObservingMode.GmosSouthIfu.Acquisition] =
    Cogen[
      (GmosSouthFilter,
       Option[GmosSouthFilter],
       GmosIfuAcquisitionRoi,
       Option[GmosIfuAcquisitionRoi],
       ExposureTimeMode
      )
    ]
      .contramap(a =>
        (a.defaultFilter, a.explicitFilter, a.defaultRoi, a.explicitRoi, a.exposureTimeMode)
      )

  given Arbitrary[ObservingMode.GmosSouthIfu] =
    Arbitrary[ObservingMode.GmosSouthIfu](
      for
        initialGrating            <- arbitrary[GmosSouthGrating]
        grating                   <- arbitrary[GmosSouthGrating]
        initialFilter             <- arbitrary[Option[GmosSouthFilter]]
        filter                    <- arbitrary[Option[GmosSouthFilter]]
        initialFpu                <- arbitrary[GmosSouthIfuFpu]
        fpu                       <- arbitrary[GmosSouthIfuFpu]
        initialCentralWavelength  <- arbitrary[Wavelength]
        centralWavelength         <- arbitrary[Wavelength]
        defaultIfuAnalysis        <- arbitrary[GmosIfuAnalysis]
        explicitIfuAnalysis       <- arbitrary[Option[GmosIfuAnalysis]]
        defaultXBin               <- arbitrary[GmosXBinning]
        explicitXBin              <- arbitrary[Option[GmosXBinning]]
        defaultYBin               <- arbitrary[GmosYBinning]
        explicitYBin              <- arbitrary[Option[GmosYBinning]]
        defaultAmpReadMode        <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode       <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain            <- arbitrary[GmosAmpGain]
        explicitAmpGain           <- arbitrary[Option[GmosAmpGain]]
        defaultRoi                <- arbitrary[GmosRoi]
        explicitRoi               <- arbitrary[Option[GmosRoi]]
        defaultWavelengthDithers  <- arbitrary[NonEmptyList[WavelengthDither]]
        explicitWavelengthDithers <- arbitrary[Option[NonEmptyList[WavelengthDither]]]
        defaultTelescopeConfigs   <- arbitrary[NonEmptyList[TelescopeConfigSpec]]
        explicitTelescopeConfigs  <- arbitrary[Option[NonEmptyList[TelescopeConfigSpec]]]
        exposureTimeMode          <- arbitrary[ExposureTimeMode]
        acquisition               <- arbitrary[ObservingMode.GmosSouthIfu.Acquisition]
      yield ObservingMode.GmosSouthIfu(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        CentralWavelength(initialCentralWavelength),
        CentralWavelength(centralWavelength),
        defaultIfuAnalysis,
        explicitIfuAnalysis,
        defaultXBin,
        explicitXBin,
        defaultYBin,
        explicitYBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi,
        defaultWavelengthDithers,
        explicitWavelengthDithers,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        acquisition
      )
    )

  given Cogen[ObservingMode.GmosSouthIfu] =
    Cogen[(GmosSouthGrating, GmosSouthIfuFpu, ExposureTimeMode)].contramap(m =>
      (m.grating, m.fpu, m.exposureTimeMode)
    )

  given Arbitrary[ObservingMode.GmosNorthMos] =
    Arbitrary[ObservingMode.GmosNorthMos](
      for
        initialGrating            <- arbitrary[GmosNorthGrating]
        grating                   <- arbitrary[GmosNorthGrating]
        initialFilter             <- arbitrary[Option[GmosNorthFilter]]
        filter                    <- arbitrary[Option[GmosNorthFilter]]
        initialSlitWidth          <- arbitrary[GmosCustomSlitWidth]
        customMask                <- arbitrary[ObservingMode.GmosCustomMask]
        initialCentralWavelength  <- arbitrary[Wavelength]
        centralWavelength         <- arbitrary[Wavelength]
        acquisitionType           <- arbitrary[GmosMosAcquisitionType]
        defaultXBin               <- arbitrary[GmosXBinning]
        explicitXBin              <- arbitrary[Option[GmosXBinning]]
        defaultYBin               <- arbitrary[GmosYBinning]
        explicitYBin              <- arbitrary[Option[GmosYBinning]]
        defaultAmpReadMode        <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode       <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain            <- arbitrary[GmosAmpGain]
        explicitAmpGain           <- arbitrary[Option[GmosAmpGain]]
        defaultRoi                <- arbitrary[GmosRoi]
        explicitRoi               <- arbitrary[Option[GmosRoi]]
        defaultWavelengthDithers  <- arbitrary[NonEmptyList[WavelengthDither]]
        explicitWavelengthDithers <- arbitrary[Option[NonEmptyList[WavelengthDither]]]
        defaultTelescopeConfigs   <- arbitrary[NonEmptyList[TelescopeConfigSpec]]
        explicitTelescopeConfigs  <- arbitrary[Option[NonEmptyList[TelescopeConfigSpec]]]
        exposureTimeMode          <- arbitrary[ExposureTimeMode]
        acquisition               <- arbitrary[ObservingMode.GmosNorthMos.Acquisition]
      yield ObservingMode.GmosNorthMos(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialSlitWidth,
        customMask,
        CentralWavelength(initialCentralWavelength),
        CentralWavelength(centralWavelength),
        acquisitionType,
        defaultXBin,
        explicitXBin,
        defaultYBin,
        explicitYBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi,
        defaultWavelengthDithers,
        explicitWavelengthDithers,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        acquisition
      )
    )

  given Arbitrary[ObservingMode.GmosSouthMos] =
    Arbitrary[ObservingMode.GmosSouthMos](
      for
        initialGrating            <- arbitrary[GmosSouthGrating]
        grating                   <- arbitrary[GmosSouthGrating]
        initialFilter             <- arbitrary[Option[GmosSouthFilter]]
        filter                    <- arbitrary[Option[GmosSouthFilter]]
        initialSlitWidth          <- arbitrary[GmosCustomSlitWidth]
        customMask                <- arbitrary[ObservingMode.GmosCustomMask]
        initialCentralWavelength  <- arbitrary[Wavelength]
        centralWavelength         <- arbitrary[Wavelength]
        acquisitionType           <- arbitrary[GmosMosAcquisitionType]
        defaultXBin               <- arbitrary[GmosXBinning]
        explicitXBin              <- arbitrary[Option[GmosXBinning]]
        defaultYBin               <- arbitrary[GmosYBinning]
        explicitYBin              <- arbitrary[Option[GmosYBinning]]
        defaultAmpReadMode        <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode       <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain            <- arbitrary[GmosAmpGain]
        explicitAmpGain           <- arbitrary[Option[GmosAmpGain]]
        defaultRoi                <- arbitrary[GmosRoi]
        explicitRoi               <- arbitrary[Option[GmosRoi]]
        defaultWavelengthDithers  <- arbitrary[NonEmptyList[WavelengthDither]]
        explicitWavelengthDithers <- arbitrary[Option[NonEmptyList[WavelengthDither]]]
        defaultTelescopeConfigs   <- arbitrary[NonEmptyList[TelescopeConfigSpec]]
        explicitTelescopeConfigs  <- arbitrary[Option[NonEmptyList[TelescopeConfigSpec]]]
        exposureTimeMode          <- arbitrary[ExposureTimeMode]
        acquisition               <- arbitrary[ObservingMode.GmosSouthMos.Acquisition]
      yield ObservingMode.GmosSouthMos(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialSlitWidth,
        customMask,
        CentralWavelength(initialCentralWavelength),
        CentralWavelength(centralWavelength),
        acquisitionType,
        defaultXBin,
        explicitXBin,
        defaultYBin,
        explicitYBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi,
        defaultWavelengthDithers,
        explicitWavelengthDithers,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        acquisition
      )
    )

  given Cogen[ObservingMode.GmosNorthMos] =
    Cogen[
      (GmosNorthGrating,
       GmosNorthGrating,
       Option[GmosNorthFilter],
       Option[GmosNorthFilter],
       GmosCustomSlitWidth,
       ObservingMode.GmosCustomMask,
       Wavelength,
       Wavelength,
       GmosXBinning,
       Option[GmosXBinning],
       GmosYBinning,
       Option[GmosYBinning],
       GmosAmpReadMode,
       Option[GmosAmpReadMode],
       GmosAmpGain,
       Option[GmosAmpGain],
       GmosRoi,
       Option[GmosRoi],
       NonEmptyList[WavelengthDither],
       Option[NonEmptyList[WavelengthDither]],
       NonEmptyList[TelescopeConfigSpec],
       (Option[NonEmptyList[TelescopeConfigSpec]],
        ExposureTimeMode,
        GmosMosAcquisitionType,
        ObservingMode.GmosNorthMos.Acquisition
       )
      )
    ]
      .contramap(o =>
        (o.initialGrating,
         o.grating,
         o.initialFilter,
         o.filter,
         o.initialSlitWidth,
         o.customMask,
         o.initialCentralWavelength.value,
         o.centralWavelength.value,
         o.defaultXBin,
         o.explicitXBin,
         o.defaultYBin,
         o.explicitYBin,
         o.defaultAmpReadMode,
         o.explicitAmpReadMode,
         o.defaultAmpGain,
         o.explicitAmpGain,
         o.defaultRoi,
         o.explicitRoi,
         o.defaultWavelengthDithers,
         o.explicitWavelengthDithers,
         o.defaultTelescopeConfigs,
         (o.explicitTelescopeConfigs, o.exposureTimeMode, o.acquisitionType, o.acquisition)
        )
      )

  given Cogen[ObservingMode.GmosSouthMos] =
    Cogen[
      (GmosSouthGrating,
       GmosSouthGrating,
       Option[GmosSouthFilter],
       Option[GmosSouthFilter],
       GmosCustomSlitWidth,
       ObservingMode.GmosCustomMask,
       Wavelength,
       Wavelength,
       GmosXBinning,
       Option[GmosXBinning],
       GmosYBinning,
       Option[GmosYBinning],
       GmosAmpReadMode,
       Option[GmosAmpReadMode],
       GmosAmpGain,
       Option[GmosAmpGain],
       GmosRoi,
       Option[GmosRoi],
       NonEmptyList[WavelengthDither],
       Option[NonEmptyList[WavelengthDither]],
       NonEmptyList[TelescopeConfigSpec],
       (Option[NonEmptyList[TelescopeConfigSpec]],
        ExposureTimeMode,
        GmosMosAcquisitionType,
        ObservingMode.GmosSouthMos.Acquisition
       )
      )
    ]
      .contramap(o =>
        (o.initialGrating,
         o.grating,
         o.initialFilter,
         o.filter,
         o.initialSlitWidth,
         o.customMask,
         o.initialCentralWavelength.value,
         o.centralWavelength.value,
         o.defaultXBin,
         o.explicitXBin,
         o.defaultYBin,
         o.explicitYBin,
         o.defaultAmpReadMode,
         o.explicitAmpReadMode,
         o.defaultAmpGain,
         o.explicitAmpGain,
         o.defaultRoi,
         o.explicitRoi,
         o.defaultWavelengthDithers,
         o.explicitWavelengthDithers,
         o.defaultTelescopeConfigs,
         (o.explicitTelescopeConfigs, o.exposureTimeMode, o.acquisitionType, o.acquisition)
        )
      )

  given arbGmosNorthImagingFilter: Arbitrary[ObservingMode.GmosNorthImaging.ImagingFilter] =
    Arbitrary(
      for {
        filter <- arbitrary[GmosNorthFilter]
        etm    <- arbitrary[ExposureTimeMode]
      } yield ObservingMode.GmosNorthImaging.ImagingFilter(filter, etm)
    )

  given Arbitrary[ObservingMode.GmosNorthImaging] =
    Arbitrary[ObservingMode.GmosNorthImaging](
      for
        variant             <- arbitrary[ImagingVariant]
        initialFilters      <- arbitrary[NonEmptyList[ObservingMode.GmosNorthImaging.ImagingFilter]]
        filters             <- arbitrary[NonEmptyList[ObservingMode.GmosNorthImaging.ImagingFilter]]
        defaultBin          <- arbitrary[GmosBinning]
        explicitBin         <- arbitrary[Option[GmosBinning]]
        defaultAmpReadMode  <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain      <- arbitrary[GmosAmpGain]
        explicitAmpGain     <- arbitrary[Option[GmosAmpGain]]
        defaultRoi          <- arbitrary[GmosRoi]
        explicitRoi         <- arbitrary[Option[GmosRoi]]
        offsets             <- arbitrary[List[Offset]]
      yield ObservingMode.GmosNorthImaging(
        variant,
        initialFilters,
        filters,
        defaultBin,
        explicitBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi
      )
    )

  given arbGmosSouthImagingFilter: Arbitrary[ObservingMode.GmosSouthImaging.ImagingFilter] =
    Arbitrary(
      for {
        filter <- arbitrary[GmosSouthFilter]
        etm    <- arbitrary[ExposureTimeMode]
      } yield ObservingMode.GmosSouthImaging.ImagingFilter(filter, etm)
    )

  given Arbitrary[ObservingMode.GmosSouthImaging] =
    Arbitrary[ObservingMode.GmosSouthImaging](
      for
        variant             <- arbitrary[ImagingVariant]
        initialFilters      <- arbitrary[NonEmptyList[ObservingMode.GmosSouthImaging.ImagingFilter]]
        filters             <- arbitrary[NonEmptyList[ObservingMode.GmosSouthImaging.ImagingFilter]]
        defaultBin          <- arbitrary[GmosBinning]
        explicitBin         <- arbitrary[Option[GmosBinning]]
        defaultAmpReadMode  <- arbitrary[GmosAmpReadMode]
        explicitAmpReadMode <- arbitrary[Option[GmosAmpReadMode]]
        defaultAmpGain      <- arbitrary[GmosAmpGain]
        explicitAmpGain     <- arbitrary[Option[GmosAmpGain]]
        defaultRoi          <- arbitrary[GmosRoi]
        explicitRoi         <- arbitrary[Option[GmosRoi]]
        offsets             <- arbitrary[List[Offset]]
      yield ObservingMode.GmosSouthImaging(
        variant,
        initialFilters,
        filters,
        defaultBin,
        explicitBin,
        defaultAmpReadMode,
        explicitAmpReadMode,
        defaultAmpGain,
        explicitAmpGain,
        defaultRoi,
        explicitRoi
      )
    )

  given arbFlamingos2ImagingFilter: Arbitrary[ObservingMode.Flamingos2Imaging.ImagingFilter] =
    Arbitrary(
      for {
        filter <- arbitrary[Flamingos2Filter]
        etm    <- arbitrary[ExposureTimeMode]
      } yield ObservingMode.Flamingos2Imaging.ImagingFilter(filter, etm)
    )

  given Arbitrary[ObservingMode.Flamingos2Imaging] =
    Arbitrary[ObservingMode.Flamingos2Imaging](
      for
        initialFilters      <- arbitrary[NonEmptyList[ObservingMode.Flamingos2Imaging.ImagingFilter]]
        filters             <- arbitrary[NonEmptyList[ObservingMode.Flamingos2Imaging.ImagingFilter]]
        defaultReadMode     <- arbitrary[Flamingos2ReadMode]
        explicitReadMode    <- arbitrary[Option[Flamingos2ReadMode]]
        defaultReads        <- arbitrary[Flamingos2Reads]
        explicitReads       <- arbitrary[Option[Flamingos2Reads]]
        defaultDecker       <- arbitrary[Flamingos2Decker]
        explicitDecker      <- arbitrary[Option[Flamingos2Decker]]
        defaultReadoutMode  <- arbitrary[Flamingos2ReadoutMode]
        explicitReadoutMode <- arbitrary[Option[Flamingos2ReadoutMode]]
        variant             <- arbitrary[ImagingVariant]
      yield ObservingMode.Flamingos2Imaging(
        initialFilters,
        filters,
        defaultReadMode,
        explicitReadMode,
        defaultReads,
        explicitReads,
        defaultDecker,
        explicitDecker,
        defaultReadoutMode,
        explicitReadoutMode,
        variant
      )
    )

  given Arbitrary[ObservingMode.Flamingos2LongSlit.Acquisition] =
    Arbitrary[ObservingMode.Flamingos2LongSlit.Acquisition](
      for {
        defaultFilter           <- arbitrary[Flamingos2Filter]
        explicitFilter          <- arbitrary[Option[Flamingos2Filter]]
        exposureTimeMode        <- arbitrary[ExposureTimeMode]
        explicitAcquisitionMode <- arbitrary[Option[Flamingos2AcquisitionMode]]
      } yield ObservingMode.Flamingos2LongSlit.Acquisition(
        defaultFilter,
        explicitFilter,
        exposureTimeMode,
        explicitAcquisitionMode
      )
    )

  given Arbitrary[ObservingMode.Flamingos2LongSlit] =
    Arbitrary[ObservingMode.Flamingos2LongSlit](
      for {
        initialDisperser         <- arbitrary[Flamingos2Disperser]
        disperser                <- arbitrary[Flamingos2Disperser]
        initialFilter            <- arbitrary[Flamingos2Filter]
        filter                   <- arbitrary[Flamingos2Filter]
        initialFpu               <- arbitrary[Flamingos2Fpu]
        fpu                      <- arbitrary[Flamingos2Fpu]
        explicitReadMode         <- arbitrary[Option[Flamingos2ReadMode]]
        explicitReads            <- arbitrary[Option[Flamingos2Reads]]
        defaultDecker            <- arbitrary[Flamingos2Decker]
        explicitDecker           <- arbitrary[Option[Flamingos2Decker]]
        defaultReadoutMode       <- arbitrary[Flamingos2ReadoutMode]
        expicitReadoutMode       <- arbitrary[Option[Flamingos2ReadoutMode]]
        defaultTelescopeConfigs  <- arbitrary[SlitTelescopeConfigs]
        explicitTelescopeConfigs <- arbitrary[Option[SlitTelescopeConfigs]]
        exposureTimeMode         <- arbitrary[ExposureTimeMode]
        telluricType             <- arbitrary[TelluricType]
        acquisition              <- arbitrary[ObservingMode.Flamingos2LongSlit.Acquisition]
      } yield ObservingMode.Flamingos2LongSlit(
        initialDisperser,
        disperser,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        explicitReadMode,
        explicitReads,
        defaultDecker,
        explicitDecker,
        defaultReadoutMode,
        expicitReadoutMode,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        telluricType,
        acquisition
      )
    )

  given Cogen[ObservingMode.Flamingos2LongSlit.Acquisition] =
    Cogen[
      (Flamingos2Filter,
       Option[Flamingos2Filter],
       ExposureTimeMode,
       Option[Flamingos2AcquisitionMode]
      )
    ]
      .contramap(a =>
        (a.defaultFilter, a.explicitFilter, a.exposureTimeMode, a.explicitAcquisitionMode)
      )

  given Cogen[ObservingMode.Flamingos2LongSlit] =
    Cogen[
      (Flamingos2Disperser,
       Flamingos2Disperser,
       Flamingos2Filter,
       Flamingos2Filter,
       Flamingos2Fpu,
       Flamingos2Fpu,
       Option[Flamingos2ReadMode],
       Option[Flamingos2Reads],
       Flamingos2Decker,
       Option[Flamingos2Decker],
       Flamingos2ReadoutMode,
       Option[Flamingos2ReadoutMode],
       SlitTelescopeConfigs,
       Option[SlitTelescopeConfigs],
       ExposureTimeMode,
       ObservingMode.Flamingos2LongSlit.Acquisition
      )
    ]
      .contramap(o =>
        (
          o.initialDisperser,
          o.disperser,
          o.initialFilter,
          o.filter,
          o.initialFpu,
          o.fpu,
          o.explicitReadMode,
          o.explicitReads,
          o.defaultDecker,
          o.explicitDecker,
          o.defaultReadoutMode,
          o.explicitReadoutMode,
          o.defaultTelescopeConfigs,
          o.explicitTelescopeConfigs,
          o.exposureTimeMode,
          o.acquisition
        )
      )

  given Arbitrary[ObservingMode.Flamingos2CustomMask] =
    Arbitrary[ObservingMode.Flamingos2CustomMask](
      for
        attachmentId <- Gen.option(arbitrary[Attachment.Id])
        slitWidth    <- arbitrary[Flamingos2CustomSlitWidth]
      yield ObservingMode.Flamingos2CustomMask(attachmentId, slitWidth)
    )

  given Cogen[ObservingMode.Flamingos2CustomMask] =
    Cogen[(Option[Attachment.Id], Flamingos2CustomSlitWidth)]
      .contramap(m => (m.attachmentId, m.slitWidth))

  given arbFlamingos2MosAcquisition: Arbitrary[ObservingMode.Flamingos2Mos.Acquisition] =
    Arbitrary[ObservingMode.Flamingos2Mos.Acquisition](
      for {
        defaultFilter           <- arbitrary[Flamingos2Filter]
        explicitFilter          <- arbitrary[Option[Flamingos2Filter]]
        exposureTimeMode        <- arbitrary[ExposureTimeMode]
        explicitAcquisitionMode <- arbitrary[Option[Flamingos2AcquisitionMode]]
      } yield ObservingMode.Flamingos2Mos.Acquisition(
        defaultFilter,
        explicitFilter,
        exposureTimeMode,
        explicitAcquisitionMode
      )
    )

  given cogenFlamingos2MosAcquisition: Cogen[ObservingMode.Flamingos2Mos.Acquisition] =
    Cogen[
      (Flamingos2Filter,
       Option[Flamingos2Filter],
       ExposureTimeMode,
       Option[Flamingos2AcquisitionMode]
      )
    ]
      .contramap(a =>
        (a.defaultFilter, a.explicitFilter, a.exposureTimeMode, a.explicitAcquisitionMode)
      )

  given Arbitrary[ObservingMode.Flamingos2Mos] =
    Arbitrary[ObservingMode.Flamingos2Mos](
      for {
        initialDisperser         <- arbitrary[Flamingos2Disperser]
        disperser                <- arbitrary[Flamingos2Disperser]
        initialFilter            <- arbitrary[Flamingos2Filter]
        filter                   <- arbitrary[Flamingos2Filter]
        initialSlitWidth         <- arbitrary[Flamingos2CustomSlitWidth]
        customMask               <- arbitrary[ObservingMode.Flamingos2CustomMask]
        explicitReadMode         <- arbitrary[Option[Flamingos2ReadMode]]
        explicitReads            <- arbitrary[Option[Flamingos2Reads]]
        defaultDecker            <- arbitrary[Flamingos2Decker]
        explicitDecker           <- arbitrary[Option[Flamingos2Decker]]
        defaultReadoutMode       <- arbitrary[Flamingos2ReadoutMode]
        explicitReadoutMode      <- arbitrary[Option[Flamingos2ReadoutMode]]
        defaultTelescopeConfigs  <- arbitrary[SlitTelescopeConfigs]
        explicitTelescopeConfigs <- arbitrary[Option[SlitTelescopeConfigs]]
        exposureTimeMode         <- arbitrary[ExposureTimeMode]
        telluricType             <- arbitrary[TelluricType]
        acquisition              <- arbitrary[ObservingMode.Flamingos2Mos.Acquisition]
      } yield ObservingMode.Flamingos2Mos(
        initialDisperser,
        disperser,
        initialFilter,
        filter,
        initialSlitWidth,
        customMask,
        explicitReadMode,
        explicitReads,
        defaultDecker,
        explicitDecker,
        defaultReadoutMode,
        explicitReadoutMode,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        exposureTimeMode,
        telluricType,
        acquisition
      )
    )

  given Cogen[ObservingMode.Flamingos2Mos] =
    Cogen[
      (Flamingos2Disperser,
       Flamingos2Disperser,
       Flamingos2Filter,
       Flamingos2Filter,
       Flamingos2CustomSlitWidth,
       ObservingMode.Flamingos2CustomMask,
       Option[Flamingos2ReadMode],
       Option[Flamingos2Reads],
       Flamingos2Decker,
       Option[Flamingos2Decker],
       Flamingos2ReadoutMode,
       Option[Flamingos2ReadoutMode],
       SlitTelescopeConfigs,
       Option[SlitTelescopeConfigs],
       ExposureTimeMode,
       ObservingMode.Flamingos2Mos.Acquisition
      )
    ]
      .contramap(o =>
        (
          o.initialDisperser,
          o.disperser,
          o.initialFilter,
          o.filter,
          o.initialSlitWidth,
          o.customMask,
          o.explicitReadMode,
          o.explicitReads,
          o.defaultDecker,
          o.explicitDecker,
          o.defaultReadoutMode,
          o.explicitReadoutMode,
          o.defaultTelescopeConfigs,
          o.explicitTelescopeConfigs,
          o.exposureTimeMode,
          o.acquisition
        )
      )

  given cogenGmosNorthImagingFilter: Cogen[ObservingMode.GmosNorthImaging.ImagingFilter] =
    Cogen[(GmosNorthFilter, ExposureTimeMode)].contramap(i => (i.filter, i.exposureTimeMode))

  given Cogen[ObservingMode.GmosNorthImaging] =
    Cogen[
      (
        ImagingVariant,
        NonEmptyList[ObservingMode.GmosNorthImaging.ImagingFilter],
        NonEmptyList[ObservingMode.GmosNorthImaging.ImagingFilter],
        GmosBinning,
        Option[GmosBinning],
        GmosAmpReadMode,
        Option[GmosAmpReadMode],
        GmosAmpGain,
        Option[GmosAmpGain],
        GmosRoi,
        Option[GmosRoi]
      )
    ]
      .contramap(o =>
        (
          o.variant,
          o.initialFilters,
          o.filters,
          o.defaultBin,
          o.explicitBin,
          o.defaultAmpReadMode,
          o.explicitAmpReadMode,
          o.defaultAmpGain,
          o.explicitAmpGain,
          o.defaultRoi,
          o.explicitRoi
        )
      )

  given cogenGmosSouthImagingFilter: Cogen[ObservingMode.GmosSouthImaging.ImagingFilter] =
    Cogen[(GmosSouthFilter, ExposureTimeMode)].contramap(i => (i.filter, i.exposureTimeMode))

  given Cogen[ObservingMode.GmosSouthImaging] =
    Cogen[
      (ImagingVariant,
       NonEmptyList[ObservingMode.GmosSouthImaging.ImagingFilter],
       NonEmptyList[ObservingMode.GmosSouthImaging.ImagingFilter],
       GmosBinning,
       Option[GmosBinning],
       GmosAmpReadMode,
       Option[GmosAmpReadMode],
       GmosAmpGain,
       Option[GmosAmpGain],
       GmosRoi,
       Option[GmosRoi]
      )
    ]
      .contramap(o =>
        (
          o.variant,
          o.initialFilters,
          o.filters,
          o.defaultBin,
          o.explicitBin,
          o.defaultAmpReadMode,
          o.explicitAmpReadMode,
          o.defaultAmpGain,
          o.explicitAmpGain,
          o.defaultRoi,
          o.explicitRoi
        )
      )

  given cogenFlamingos2ImagingFilter: Cogen[ObservingMode.Flamingos2Imaging.ImagingFilter] =
    Cogen[(Flamingos2Filter, ExposureTimeMode)].contramap(i => (i.filter, i.exposureTimeMode))

  given Cogen[ObservingMode.Flamingos2Imaging] =
    Cogen[
      (
        NonEmptyList[ObservingMode.Flamingos2Imaging.ImagingFilter],
        NonEmptyList[ObservingMode.Flamingos2Imaging.ImagingFilter],
        Flamingos2ReadMode,
        Option[Flamingos2ReadMode],
        Flamingos2Reads,
        Option[Flamingos2Reads],
        Flamingos2Decker,
        Option[Flamingos2Decker],
        Flamingos2ReadoutMode,
        Option[Flamingos2ReadoutMode],
        ImagingVariant
      )
    ]
      .contramap(o =>
        (
          o.initialFilters,
          o.filters,
          o.defaultReadMode,
          o.explicitReadMode,
          o.defaultReads,
          o.explicitReads,
          o.defaultDecker,
          o.explicitDecker,
          o.defaultReadoutMode,
          o.explicitReadoutMode,
          o.variant
        )
      )

  given arbGnirsImagingFilter: Arbitrary[ObservingMode.GnirsImaging.ImagingFilter] =
    Arbitrary[ObservingMode.GnirsImaging.ImagingFilter](
      for {
        filter <- arbitrary[GnirsFilter]
        etm    <- arbitrary[ExposureTimeMode]
        coadds <- arbitrary[PosInt]
      } yield ObservingMode.GnirsImaging.ImagingFilter(filter, etm, coadds)
    )

  @targetName("gnirsImagingAcquisitionArbitrary")
  given Arbitrary[ObservingMode.GnirsImaging.Acquisition] =
    Arbitrary[ObservingMode.GnirsImaging.Acquisition](
      for {
        explicitAcquisitionMode <- arbitrary[Option[GnirsAcquisitionMode]]
        explicitFilter          <- arbitrary[Option[GnirsFilter]]
        exposureTimeMode        <- arbitrary[ExposureTimeMode]
        explicitEtm             <- arbitrary[Option[ExposureTimeMode]]
        coadds                  <- arbitrary[PosInt]
      } yield ObservingMode.GnirsImaging.Acquisition(
        explicitAcquisitionMode,
        explicitFilter,
        exposureTimeMode,
        explicitEtm,
        coadds
      )
    )

  @targetName("gnirsImagingAcquisitionCogen")
  given Cogen[ObservingMode.GnirsImaging.Acquisition] =
    Cogen[
      (
        Option[GnirsAcquisitionMode],
        Option[GnirsFilter],
        ExposureTimeMode,
        Option[ExposureTimeMode],
        PosInt
      )
    ].contramap(a =>
      (a.explicitAcquisitionMode,
       a.explicitFilter,
       a.exposureTimeMode,
       a.explicitExposureTimeMode,
       a.coadds
      )
    )

  given Arbitrary[ObservingMode.GnirsImaging] =
    Arbitrary[ObservingMode.GnirsImaging](
      for
        initialFilters    <- arbitrary[NonEmptyList[ObservingMode.GnirsImaging.ImagingFilter]]
        filters           <- arbitrary[NonEmptyList[ObservingMode.GnirsImaging.ImagingFilter]]
        camera            <- arbitrary[GnirsCamera]
        explicitReadMode  <- arbitrary[Option[GnirsReadMode]]
        defaultWellDepth  <- arbitrary[GnirsWellDepth]
        explicitWellDepth <- arbitrary[Option[GnirsWellDepth]]
        variant           <- arbitrary[ImagingVariant]
        acquisition       <- arbitrary[ObservingMode.GnirsImaging.Acquisition]
      yield ObservingMode.GnirsImaging(
        initialFilters,
        filters,
        camera,
        explicitReadMode,
        defaultWellDepth,
        explicitWellDepth,
        variant,
        acquisition
      )
    )

  given cogenGnirsImagingFilter: Cogen[ObservingMode.GnirsImaging.ImagingFilter] =
    Cogen[(GnirsFilter, ExposureTimeMode, PosInt)].contramap(i =>
      (i.filter, i.exposureTimeMode, i.coadds)
    )

  given Cogen[ObservingMode.GnirsImaging] =
    Cogen[
      (
        NonEmptyList[ObservingMode.GnirsImaging.ImagingFilter],
        NonEmptyList[ObservingMode.GnirsImaging.ImagingFilter],
        GnirsCamera,
        Option[GnirsReadMode],
        GnirsWellDepth,
        Option[GnirsWellDepth],
        ImagingVariant,
        ObservingMode.GnirsImaging.Acquisition
      )
    ]
      .contramap(o =>
        (
          o.initialFilters,
          o.filters,
          o.camera,
          o.explicitReadMode,
          o.defaultWellDepth,
          o.explicitWellDepth,
          o.variant,
          o.acquisition
        )
      )

  given Arbitrary[ObservingMode.Igrins2LongSlit.Svc] =
    Arbitrary[ObservingMode.Igrins2LongSlit.Svc](
      for {
        defaultExposure          <- arbitrary[TimeSpan]
        explicitExposure         <- arbitrary[Option[TimeSpan]]
        defaultTelescopeConfigs  <- arbitrary[NonEmptyList[TelescopeConfigSpec]]
        explicitTelescopeConfigs <- arbitrary[Option[NonEmptyList[TelescopeConfigSpec]]]
      } yield ObservingMode.Igrins2LongSlit.Svc(
        defaultExposure,
        explicitExposure,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs
      )
    )

  given Cogen[ObservingMode.Igrins2LongSlit.Svc] =
    Cogen[
      (TimeSpan,
       Option[TimeSpan],
       NonEmptyList[TelescopeConfigSpec],
       Option[NonEmptyList[TelescopeConfigSpec]]
      )
    ].contramap(s =>
      (s.defaultExposure, s.explicitExposure, s.defaultTelescopeConfigs, s.explicitTelescopeConfigs)
    )

  given Arbitrary[ObservingMode.ScorpioLongSlit] = Arbitrary[ObservingMode.ScorpioLongSlit](
    for {
      fpu                      <- arbitrary[ScorpioFpu]
      g                        <- arbitrary[ExposureTimeMode]
      r                        <- arbitrary[ExposureTimeMode]
      i                        <- arbitrary[ExposureTimeMode]
      z                        <- arbitrary[ExposureTimeMode]
      defaultTelescopeConfigs  <- arbitrary[SlitTelescopeConfigs]
      explicitTelescopeConfigs <- arbitrary[Option[SlitTelescopeConfigs]]
      repeats                  <- arbitrary[PosInt]
    } yield ObservingMode.ScorpioLongSlit(
      fpu,
      g,
      r,
      i,
      z,
      defaultTelescopeConfigs,
      explicitTelescopeConfigs,
      repeats
    )
  )

  given Cogen[ObservingMode.ScorpioLongSlit] =
    Cogen[
      (ScorpioFpu,
       ExposureTimeMode,
       ExposureTimeMode,
       ExposureTimeMode,
       ExposureTimeMode,
       SlitTelescopeConfigs,
       Option[SlitTelescopeConfigs],
       PosInt
      )
    ].contramap(o =>
      (o.fpu, o.g, o.r, o.i, o.z, o.defaultTelescopeConfigs, o.explicitTelescopeConfigs, o.repeats)
    )

  given Arbitrary[ObservingMode.ScorpioImaging] = Arbitrary[ObservingMode.ScorpioImaging](
    for {
      stepCount  <- arbitrary[PosInt]
      g          <- arbitrary[ExposureTimeMode]
      r          <- arbitrary[ExposureTimeMode]
      i          <- arbitrary[ExposureTimeMode]
      z          <- arbitrary[ExposureTimeMode]
      offsets    <- arbitrary[Option[TelescopeConfigGenerator]]
      skyCount   <- arbitrary[NonNegInt]
      skyOffsets <- arbitrary[Option[TelescopeConfigGenerator]]
    } yield ObservingMode.ScorpioImaging(stepCount, g, r, i, z, offsets, skyCount, skyOffsets)
  )

  given Cogen[ObservingMode.ScorpioImaging] =
    Cogen[
      (PosInt,
       ExposureTimeMode,
       ExposureTimeMode,
       ExposureTimeMode,
       ExposureTimeMode,
       Option[TelescopeConfigGenerator],
       NonNegInt,
       Option[TelescopeConfigGenerator]
      )
    ].contramap(o => (o.stepCount, o.g, o.r, o.i, o.z, o.offsets, o.skyCount, o.skyOffsets))

  given Arbitrary[ObservingMode.Igrins2LongSlit] = Arbitrary[ObservingMode.Igrins2LongSlit](
    for {
      exposureTimeMode         <- arbitrary[ExposureTimeMode]
      svc                      <- arbitrary[Option[ObservingMode.Igrins2LongSlit.Svc]]
      defaultTelescopeConfigs  <- arbitrary[SlitTelescopeConfigs]
      explicitTelescopeConfigs <- arbitrary[Option[SlitTelescopeConfigs]]
      telluricType             <- arbitrary[TelluricType]
    } yield ObservingMode.Igrins2LongSlit(
      exposureTimeMode,
      svc,
      defaultTelescopeConfigs,
      explicitTelescopeConfigs,
      telluricType
    )
  )

  given Cogen[ObservingMode.Igrins2LongSlit] =
    Cogen[
      (ExposureTimeMode,
       Option[ObservingMode.Igrins2LongSlit.Svc],
       SlitTelescopeConfigs,
       Option[
         SlitTelescopeConfigs
       ]
      )
    ]
      .contramap(o =>
        (
          o.exposureTimeMode,
          o.svc,
          o.defaultTelescopeConfigs,
          o.explicitTelescopeConfigs
        )
      )

  @targetName("gnirsCentralWavelengthConfigArbitrary")
  given Arbitrary[ObservingMode.GnirsCentralWavelengthConfig] =
    Arbitrary[ObservingMode.GnirsCentralWavelengthConfig](
      for {
        centralWavelength <- arbitrary[Wavelength]
        exposureTimeMode  <- arbitrary[ExposureTimeMode]
        coadds            <- arbitrary[PosInt]
      } yield ObservingMode.GnirsCentralWavelengthConfig(
        CentralWavelength(centralWavelength),
        exposureTimeMode,
        coadds
      )
    )

  @targetName("gnirsCentralWavelengthConfigCogen")
  given Cogen[ObservingMode.GnirsCentralWavelengthConfig] =
    import ArbNewType.given
    Cogen[(CentralWavelength, ExposureTimeMode, PosInt)]
      .contramap(a => (a.centralWavelength, a.exposureTimeMode, a.coadds))

  @targetName("gnirsLongSlitAcquisitionArbitrary")
  given Arbitrary[ObservingMode.GnirsSpectroscopyAcquisition] =
    Arbitrary[ObservingMode.GnirsSpectroscopyAcquisition](
      for {
        explicitAcquisitionMode <- arbitrary[Option[GnirsAcquisitionMode]]
        explicitFilter          <- arbitrary[Option[GnirsFilter]]
        exposureTimeMode        <- arbitrary[ExposureTimeMode]
        explicitEtm             <- arbitrary[Option[ExposureTimeMode]]
        coadds                  <- arbitrary[PosInt]
      } yield ObservingMode.GnirsSpectroscopyAcquisition(
        explicitAcquisitionMode,
        explicitFilter,
        exposureTimeMode,
        explicitEtm,
        coadds
      )
    )

  @targetName("gnirsLongSlitAcquisitionCogen")
  given Cogen[ObservingMode.GnirsSpectroscopyAcquisition] =
    Cogen[
      (
        Option[GnirsAcquisitionMode],
        Option[GnirsFilter],
        ExposureTimeMode,
        Option[ExposureTimeMode],
        PosInt
      )
    ].contramap(a =>
      (a.explicitAcquisitionMode,
       a.explicitFilter,
       a.exposureTimeMode,
       a.explicitExposureTimeMode,
       a.coadds
      )
    )

  given Arbitrary[ObservingMode.GnirsLongSlit] =
    import ArbNewType.given
    Arbitrary:
      for
        initialGrating            <- arbitrary[GnirsGrating]
        grating                   <- arbitrary[GnirsGrating]
        initialFilter             <- arbitrary[GnirsFilter]
        filter                    <- arbitrary[GnirsFilter]
        initialFpu                <- arbitrary[GnirsFpuSlit]
        fpu                       <- arbitrary[GnirsFpuSlit]
        defaultTelescopeConfigs   <- arbitrary[SlitTelescopeConfigs]
        explicitTelescopeConfigs  <- arbitrary[Option[SlitTelescopeConfigs]]
        initialPrism              <- arbitrary[GnirsPrism]
        prism                     <- arbitrary[GnirsPrism]
        initialCamera             <- arbitrary[GnirsCamera]
        camera                    <- arbitrary[GnirsCamera]
        initialCentralWavelengths <-
          arbitrary[NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig]]
        centralWavelengths        <-
          arbitrary[NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig]]
        defaultDecker             <- arbitrary[GnirsDecker]
        explicitDecker            <- arbitrary[Option[GnirsDecker]]
        explicitReadMode          <- arbitrary[Option[GnirsReadMode]]
        defaultWellDepth          <- arbitrary[GnirsWellDepth]
        explicitWellDepth         <- arbitrary[Option[GnirsWellDepth]]
        explicitFocusMotorSteps   <- arbitrary[Option[GnirsFocusMotorStepsValue]]
        telluricType              <- arbitrary[TelluricType]
        acquisition               <- arbitrary[ObservingMode.GnirsSpectroscopyAcquisition]
      yield ObservingMode.GnirsLongSlit(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        defaultTelescopeConfigs,
        explicitTelescopeConfigs,
        initialPrism,
        prism,
        initialCamera,
        camera,
        initialCentralWavelengths,
        centralWavelengths,
        defaultDecker,
        explicitDecker,
        explicitReadMode,
        defaultWellDepth,
        explicitWellDepth,
        explicitFocusMotorSteps,
        telluricType,
        acquisition
      )

  // We exceed the max number of fields for contramap, so we use tuples.
  given Cogen[ObservingMode.GnirsLongSlit] =
    import ArbNewType.given
    Cogen[
      ((GnirsGrating, GnirsGrating),
       (GnirsFilter, GnirsFilter),
       (GnirsFpuSlit, GnirsFpuSlit, SlitTelescopeConfigs, Option[SlitTelescopeConfigs]),
       (GnirsPrism, GnirsPrism),
       (GnirsCamera, GnirsCamera),
       (NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig],
        NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig]
       ),
       (GnirsDecker, Option[GnirsDecker]),
       Option[GnirsReadMode],
       (GnirsWellDepth, Option[GnirsWellDepth]),
       Option[GnirsFocusMotorStepsValue],
       ObservingMode.GnirsSpectroscopyAcquisition
      )
    ]
      .contramap: o =>
        (
          (o.initialGrating, o.grating),
          (o.initialFilter, o.filter),
          (o.initialFpu, o.fpu, o.defaultTelescopeConfigs, o.explicitTelescopeConfigs),
          (o.initialPrism, o.prism),
          (o.initialCamera, o.camera),
          (o.initialCentralWavelengths, o.centralWavelengths),
          (o.defaultDecker, o.explicitDecker),
          o.explicitReadMode,
          (o.defaultWellDepth, o.explicitWellDepth),
          o.explicitFocusMotorSteps,
          o.acquisition
        )

  given Arbitrary[ObservingMode.GnirsIfu] =
    import ArbNewType.given
    Arbitrary:
      for
        initialGrating            <- arbitrary[GnirsGrating]
        grating                   <- arbitrary[GnirsGrating]
        initialFilter             <- arbitrary[GnirsFilter]
        filter                    <- arbitrary[GnirsFilter]
        initialFpu                <- arbitrary[GnirsFpuIfu]
        fpu                       <- arbitrary[GnirsFpuIfu]
        telescopeConfigs          <- arbitrary[NonEmptyList[TelescopeConfigSpec]]
        initialPrism              <- arbitrary[GnirsPrism]
        prism                     <- arbitrary[GnirsPrism]
        initialCamera             <- arbitrary[GnirsCamera]
        camera                    <- arbitrary[GnirsCamera]
        initialCentralWavelengths <-
          arbitrary[NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig]]
        centralWavelengths        <-
          arbitrary[NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig]]
        defaultDecker             <- arbitrary[GnirsDecker]
        explicitDecker            <- arbitrary[Option[GnirsDecker]]
        explicitReadMode          <- arbitrary[Option[GnirsReadMode]]
        defaultWellDepth          <- arbitrary[GnirsWellDepth]
        explicitWellDepth         <- arbitrary[Option[GnirsWellDepth]]
        explicitFocusMotorSteps   <- arbitrary[Option[GnirsFocusMotorStepsValue]]
        telluricType              <- arbitrary[TelluricType]
        acquisition               <- arbitrary[ObservingMode.GnirsSpectroscopyAcquisition]
      yield ObservingMode.GnirsIfu(
        initialGrating,
        grating,
        initialFilter,
        filter,
        initialFpu,
        fpu,
        telescopeConfigs,
        initialPrism,
        prism,
        initialCamera,
        camera,
        initialCentralWavelengths,
        centralWavelengths,
        defaultDecker,
        explicitDecker,
        explicitReadMode,
        defaultWellDepth,
        explicitWellDepth,
        explicitFocusMotorSteps,
        telluricType,
        acquisition
      )

  // We exceed the max number of fields for contramap, so we use tuples.
  given Cogen[ObservingMode.GnirsIfu] =
    import ArbNewType.given
    Cogen[
      ((GnirsGrating, GnirsGrating),
       (GnirsFilter, GnirsFilter),
       (GnirsFpuIfu, GnirsFpuIfu, List[TelescopeConfigSpec]),
       (GnirsPrism, GnirsPrism),
       (GnirsCamera, GnirsCamera),
       (NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig],
        NonEmptyList[ObservingMode.GnirsCentralWavelengthConfig]
       ),
       (GnirsDecker, Option[GnirsDecker]),
       Option[GnirsReadMode],
       (GnirsWellDepth, Option[GnirsWellDepth]),
       Option[GnirsFocusMotorStepsValue],
       ObservingMode.GnirsSpectroscopyAcquisition
      )
    ]
      .contramap: o =>
        (
          (o.initialGrating, o.grating),
          (o.initialFilter, o.filter),
          (o.initialFpu, o.fpu, o.telescopeConfigs.toList),
          (o.initialPrism, o.prism),
          (o.initialCamera, o.camera),
          (o.initialCentralWavelengths, o.centralWavelengths),
          (o.defaultDecker, o.explicitDecker),
          o.explicitReadMode,
          (o.defaultWellDepth, o.explicitWellDepth),
          o.explicitFocusMotorSteps,
          o.acquisition
        )

  given Arbitrary[ObservingMode.GhostIfu.GhostDetector] =
    Arbitrary[ObservingMode.GhostIfu.GhostDetector](
      for {
        timeAndCount     <- arbitrary[ExposureTimeMode.TimeAndCountMode]
        defaultReadMode  <- arbitrary[GhostReadMode]
        explicitReadMode <- arbitrary[Option[GhostReadMode]]
        defaultBinning   <- arbitrary[GhostBinning]
        explicitBinning  <- arbitrary[Option[GhostBinning]]
      } yield ObservingMode.GhostIfu.GhostDetector(
        timeAndCount,
        defaultBinning,
        explicitBinning,
        defaultReadMode,
        explicitReadMode
      )
    )

  given Cogen[ObservingMode.GhostIfu.GhostDetector] =
    Cogen[
      (ExposureTimeMode.TimeAndCountMode,
       GhostBinning,
       Option[GhostBinning],
       GhostReadMode,
       Option[GhostReadMode]
      )
    ]
      .contramap(o =>
        (o.timeAndCount, o.defaultBinning, o.explicitBinning, o.defaultReadMode, o.explicitReadMode)
      )

  given Arbitrary[ObservingMode.GhostIfu] = Arbitrary[ObservingMode.GhostIfu](
    for {
      resolutionMode <- arbitrary[GhostResolutionMode]
      skyPosition    <- arbitrary[Option[Coordinates]]
      snAt           <- arbitrary[Wavelength]
      stepCount      <- arbitrary[PosInt]
      red            <- arbitrary[ObservingMode.GhostIfu.GhostDetector]
      blue           <- arbitrary[ObservingMode.GhostIfu.GhostDetector]
      defaultIfu1    <- arbitrary[GhostIfu1FiberAgitator]
      explicitIfu1   <- arbitrary[Option[GhostIfu1FiberAgitator]]
      defaultIfu2    <- arbitrary[GhostIfu2FiberAgitator]
      explicitIfu2   <- arbitrary[Option[GhostIfu2FiberAgitator]]
    } yield ObservingMode.GhostIfu(
      resolutionMode,
      skyPosition,
      snAt,
      stepCount,
      red,
      blue,
      defaultIfu1,
      explicitIfu1,
      defaultIfu2,
      explicitIfu2
    )
  )

  given Cogen[ObservingMode.GhostIfu] =
    Cogen[
      (
        GhostResolutionMode,
        PosInt,
        ObservingMode.GhostIfu.GhostDetector,
        ObservingMode.GhostIfu.GhostDetector,
        GhostIfu1FiberAgitator,
        Option[GhostIfu1FiberAgitator],
        GhostIfu2FiberAgitator,
        Option[GhostIfu2FiberAgitator]
      )
    ]
      .contramap(o =>
        (
          o.resolutionMode,
          o.stepCount,
          o.red,
          o.blue,
          o.defaultIfu1Agitator,
          o.explicitIfu1Agitator,
          o.defaultIfu2Agitator,
          o.explicitIfu2Agitator
        )
      )

  given Arbitrary[ObservingMode.Visitor] = Arbitrary[ObservingMode.Visitor](
    for {
      mode <- arbitrary[VisitorObservingModeType]
      cw   <- arbitrary[Wavelength]
      gsms <- arbitrary[lucuma.core.math.Angle]
      fov  <- arbitrary[lucuma.core.math.Angle]
      name <- arbitrary[Option[NonEmptyString]]
      trt  <- arbitrary[Option[TimeSpan]]
    } yield ObservingMode.Visitor(mode, CentralWavelength(cw), gsms, fov, name, trt)
  )

  given Cogen[ObservingMode.Visitor] =
    Cogen[(VisitorObservingModeType, Wavelength, Long, Long)]
      .contramap: o =>
        (o.mode,
         o.centralWavelength.value,
         o.agsDiameter.toMicroarcseconds,
         o.scienceFovDiameter.toMicroarcseconds
        )

  given Arbitrary[ObservingMode.KeckExchange] = Arbitrary[ObservingMode.KeckExchange](
    for {
      keckInstrument   <- arbitrary[KeckInstrument]
      totalRequestTime <- arbitrary[TimeSpan]
    } yield ObservingMode.KeckExchange(keckInstrument, totalRequestTime)
  )

  given Cogen[ObservingMode.KeckExchange] =
    Cogen[(KeckInstrument, TimeSpan)]
      .contramap(o => (o.keckInstrument, o.totalRequestTime))

  given Arbitrary[ObservingMode.SubaruExchange] = Arbitrary[ObservingMode.SubaruExchange](
    for {
      subaruInstrument <- arbitrary[SubaruInstrument]
      totalRequestTime <- arbitrary[TimeSpan]
    } yield ObservingMode.SubaruExchange(subaruInstrument, totalRequestTime)
  )

  given Cogen[ObservingMode.SubaruExchange] =
    Cogen[(SubaruInstrument, TimeSpan)]
      .contramap(o => (o.subaruInstrument, o.totalRequestTime))

  given Arbitrary[DaytimeCalibrationSetup] = Arbitrary(
    Gen.oneOf(
      arbitrary[DynamicConfig.GmosNorth].map(DaytimeCalibrationSetup.GmosNorth(_)),
      arbitrary[DynamicConfig.GmosSouth].map(DaytimeCalibrationSetup.GmosSouth(_)),
      arbitrary[Flamingos2DynamicConfig].map(DaytimeCalibrationSetup.Flamingos2(_)),
      arbitrary[Igrins2DynamicConfig].map(DaytimeCalibrationSetup.Igrins2(_)),
      arbitrary[GnirsDynamicConfig].map(DaytimeCalibrationSetup.Gnirs(_)),
      arbitrary[GhostDynamicConfig].map(DaytimeCalibrationSetup.Ghost(_))
    )
  )

  given Arbitrary[DaytimeCalibrationSet] = Arbitrary(
    for
      kind  <- arbitrary[CalibrationSetType]
      exp   <- arbitrary[Option[PosInt]]
      gcal  <- arbitrary[Option[StepConfig.Gcal]]
      setup <- arbitrary[DaytimeCalibrationSetup]
      count <- Gen.oneOf(
                 Gen.const(DaytimeCalibrationSet.Count.Pending),
                 Gen.const(DaytimeCalibrationSet.Count.Missing),
                 arbitrary[PosInt].map(DaytimeCalibrationSet.Count.Resolved(_))
               )
    yield DaytimeCalibrationSet(kind, exp, gcal, setup, count)
  )

  given Arbitrary[ObservingMode.DaytimeCalibration] = Arbitrary(
    for
      instrument <- arbitrary[Instrument]
      sets       <- Gen.listOfN(3, arbitrary[DaytimeCalibrationSet])
      resolution <-
        if instrument === Instrument.Ghost then arbitrary[Option[GhostResolutionMode]]
        else Gen.const(none[GhostResolutionMode])
      wellDepth  <-
        if instrument === Instrument.Gnirs then arbitrary[Option[GnirsWellDepth]]
        else Gen.const(none[GnirsWellDepth])
    yield ObservingMode.DaytimeCalibration(instrument, sets, resolution, wellDepth)
  )

  given Cogen[DaytimeCalibrationSetup] =
    Cogen[
      Either[
        DynamicConfig.GmosNorth,
        Either[
          DynamicConfig.GmosSouth,
          Either[
            Flamingos2DynamicConfig,
            Either[Igrins2DynamicConfig, Either[GnirsDynamicConfig, GhostDynamicConfig]]
          ]
        ]
      ]
    ].contramap:
      case DaytimeCalibrationSetup.GmosNorth(c)  => c.asLeft
      case DaytimeCalibrationSetup.GmosSouth(c)  => c.asLeft.asRight
      case DaytimeCalibrationSetup.Flamingos2(c) => c.asLeft.asRight.asRight
      case DaytimeCalibrationSetup.Igrins2(c)    => c.asLeft.asRight.asRight.asRight
      case DaytimeCalibrationSetup.Gnirs(c)      => c.asLeft.asRight.asRight.asRight.asRight
      case DaytimeCalibrationSetup.Ghost(c)      => c.asRight.asRight.asRight.asRight.asRight

  given Cogen[DaytimeCalibrationSet] =
    Cogen[
      (CalibrationSetType,
       Option[PosInt],
       Option[StepConfig.Gcal],
       DaytimeCalibrationSetup,
       Option[Option[PosInt]]
      )
    ]
      .contramap: s =>
        val count = s.count match
          case DaytimeCalibrationSet.Count.Pending     => none
          case DaytimeCalibrationSet.Count.Missing     => none.some
          case DaytimeCalibrationSet.Count.Resolved(n) => n.some.some
        (s.kind, s.explicitCount, s.gcal, s.setup, count)

  given Cogen[ObservingMode.DaytimeCalibration] =
    Cogen[
      (Instrument, List[DaytimeCalibrationSet], Option[GhostResolutionMode], Option[GnirsWellDepth])
    ]
      .contramap: d =>
        (d.calibrationInstrument, d.calibrationSets, d.ghostResolutionMode, d.gnirsWellDepth)

  given Arbitrary[ObservingMode] = Arbitrary[ObservingMode](
    Gen.oneOf(
      arbitrary[ObservingMode.GmosNorthLongSlit],
      arbitrary[ObservingMode.GmosSouthLongSlit],
      arbitrary[ObservingMode.GmosNorthMos],
      arbitrary[ObservingMode.GmosSouthMos],
      arbitrary[ObservingMode.GmosNorthImaging],
      arbitrary[ObservingMode.GmosSouthImaging],
      arbitrary[ObservingMode.GmosNorthIfu],
      arbitrary[ObservingMode.GmosSouthIfu],
      arbitrary[ObservingMode.Flamingos2LongSlit],
      arbitrary[ObservingMode.Flamingos2Mos],
      arbitrary[ObservingMode.Flamingos2Imaging],
      arbitrary[ObservingMode.GnirsImaging],
      arbitrary[ObservingMode.Igrins2LongSlit],
      arbitrary[ObservingMode.GnirsLongSlit],
      arbitrary[ObservingMode.GnirsIfu],
      arbitrary[ObservingMode.GhostIfu],
      arbitrary[ObservingMode.ScorpioLongSlit],
      arbitrary[ObservingMode.ScorpioImaging],
      arbitrary[ObservingMode.Visitor],
      arbitrary[ObservingMode.KeckExchange],
      arbitrary[ObservingMode.SubaruExchange],
      arbitrary[ObservingMode.DaytimeCalibration]
    )
  )

  given Cogen[ObservingMode] =
    Cogen[Either[
      ObservingMode.GnirsImaging,
      Either[
        Either[ObservingMode.GnirsLongSlit, ObservingMode.GnirsIfu],
        Either[
          ObservingMode.Igrins2LongSlit,
          Either[
            ObservingMode.Flamingos2LongSlit,
            Either[
              ObservingMode.GmosNorthLongSlit,
              Either[
                ObservingMode.GmosSouthLongSlit,
                Either[
                  ObservingMode.GmosNorthImaging,
                  Either[
                    ObservingMode.GmosSouthImaging,
                    Either[
                      ObservingMode.GhostIfu,
                      Either[
                        ObservingMode.Flamingos2Imaging,
                        Either[
                          ObservingMode.Visitor,
                          Either[
                            ObservingMode.KeckExchange,
                            Either[
                              ObservingMode.SubaruExchange,
                              Either[
                                ObservingMode.GmosNorthMos,
                                Either[
                                  ObservingMode.GmosSouthMos,
                                  Either[
                                    ObservingMode.Flamingos2Mos,
                                    Either[
                                      ObservingMode.GmosNorthIfu,
                                      Either[ObservingMode.GmosSouthIfu, Either[
                                        ObservingMode.DaytimeCalibration,
                                        Either[ObservingMode.ScorpioLongSlit,
                                               ObservingMode.ScorpioImaging
                                        ]
                                      ]]
                                    ]
                                  ]
                                ]
                              ]
                            ]
                          ]
                        ]
                      ]
                    ]
                  ]
                ]
              ]
            ]
          ]
        ]
      ]
    ]]
      .contramap {
        case g: ObservingMode.GnirsImaging       => g.asLeft
        case g: ObservingMode.GnirsLongSlit      => g.asLeft.asLeft.asRight
        case g: ObservingMode.GnirsIfu           => g.asRight.asLeft.asRight
        case i: ObservingMode.Igrins2LongSlit    => i.asLeft.asRight.asRight
        case f: ObservingMode.Flamingos2LongSlit => f.asLeft.asRight.asRight.asRight
        case n: ObservingMode.GmosNorthLongSlit  => n.asLeft.asRight.asRight.asRight.asRight
        case s: ObservingMode.GmosSouthLongSlit  =>
          s.asLeft.asRight.asRight.asRight.asRight.asRight
        case n: ObservingMode.GmosNorthImaging   =>
          n.asLeft.asRight.asRight.asRight.asRight.asRight.asRight
        case s: ObservingMode.GmosSouthImaging   =>
          s.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case g: ObservingMode.GhostIfu           =>
          g.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case f: ObservingMode.Flamingos2Imaging  =>
          f.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case v: ObservingMode.Visitor            =>
          v.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case k: ObservingMode.KeckExchange       =>
          k.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case s: ObservingMode.SubaruExchange     =>
          s.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case n: ObservingMode.GmosNorthMos       =>
          n.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case s: ObservingMode.GmosSouthMos       =>
          s.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case f: ObservingMode.Flamingos2Mos      =>
          f.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case n: ObservingMode.GmosNorthIfu       =>
          n.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case s: ObservingMode.GmosSouthIfu       =>
          s.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case d: ObservingMode.DaytimeCalibration =>
          d.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case s: ObservingMode.ScorpioLongSlit    =>
          s.asLeft.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
        case s: ObservingMode.ScorpioImaging     =>
          s.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight.asRight
      }
}

object ArbObservingMode extends ArbObservingMode
