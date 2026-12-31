// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.data.NonEmptyChain
import cats.syntax.all.*
import eu.timepit.refined.api.Refined
import eu.timepit.refined.collection.NonEmpty
import eu.timepit.refined.numeric.Interval
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.enums.WavelengthUnits
import explore.model.formats.*
import lucuma.core.data.EmailAddress
import lucuma.core.enums.ObserveClass
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.ApparentRadialVelocity
import lucuma.core.math.BrightnessValue
import lucuma.core.math.Declination
import lucuma.core.math.Epoch
import lucuma.core.math.FluxDensityContinuumValue
import lucuma.core.math.FluxDensityContinuumValueRefinement
import lucuma.core.math.LineFluxValue
import lucuma.core.math.LineFluxValueRefinement
import lucuma.core.math.LineWidthValue
import lucuma.core.math.LineWidthValueRefinement
import lucuma.core.math.Parallax
import lucuma.core.math.ProperMotion
import lucuma.core.math.RadialVelocity
import lucuma.core.math.Redshift
import lucuma.core.math.RightAscension
import lucuma.core.math.SignalToNoise
import lucuma.core.math.Wavelength
import lucuma.core.math.WavelengthDelta
import lucuma.core.math.validation.MathValidators
import lucuma.core.model.ZeroTo100
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.core.model.sequence.exposure.ExposureRules
import lucuma.core.model.sequence.ghost as ghost
import lucuma.core.model.sequence.gnirs.GnirsFocusMotorStepRefinement
import lucuma.core.model.sequence.igrins2 as igrins2
import lucuma.core.optics.ValidFilter
import lucuma.core.syntax.validation.*
import lucuma.core.util.TimeSpan
import lucuma.core.validation.*
import lucuma.refined.*
import lucuma.ui.input.InputCodec
import lucuma.ui.input.InputmaskOptions
import lucuma.ui.input.Masks
import lucuma.ui.input.toCodec

import java.time.LocalTime

/**
 * The input codecs of Explore's text fields: parser/printer plus typing mask, defined once so that
 * `InputCodecsSuite` can check that each mask accepts the canonical text of every value.
 */
trait inputCodecs:
  // Coordinates
  val Ra: InputCodec[RightAscension]                = InputCodec.RoundedRa
  val Dec: InputCodec[Declination]                  = InputCodec.RoundedDec
  val EpochNoScheme: InputCodec[Epoch]              =
    MathValidators.epochNoScheme.toCodec.withDecimalMask(
      3,
      allowMinus = false,
      integerDigits = 4.some
    )
  val ProperMotionRa: InputCodec[ProperMotion.RA]   =
    ExploreModelValidators.pmRAValidWedge.toCodec.withDecimalMask(3)
  val ProperMotionDec: InputCodec[ProperMotion.Dec] =
    ExploreModelValidators.pmDecValidWedge.toCodec.withDecimalMask(3)
  val ParallaxMas: InputCodec[Parallax]             =
    ExploreModelValidators.pxValidWedge.toCodec.withDecimalMask(3)

  // Line of sight motion
  val RedshiftZ: InputCodec[Redshift]                              =
    InputValidSplitEpi.fromFormat(formatZ, "Must be a number".refined).toCodec.withDecimalMask(9)
  val ApparentRadialVelocityCz: InputCodec[ApparentRadialVelocity] =
    InputValidSplitEpi.fromFormat(formatCZ, "Must be a number".refined).toCodec.withDecimalMask(10)
  val RadialVelocityKms: InputCodec[RadialVelocity]                =
    InputValidSplitEpi.fromFormat(formatRV, "Must be a number".refined).toCodec.withDecimalMask(3)

  // Angles
  val PositionAngleDegrees: InputCodec[Angle]                  =
    MathValidators.roundedAngleDegrees.toCodec.withDecimalMask(2, integerDigits = 3.some)
  val Fwhm: InputCodec[Angle]                                  =
    MathValidators.angleArcSec.toCodec.withUnboundedDecimalMask(allowMinus = false)
  val DecimalArcseconds: InputCodec[Angle]                     =
    ExploreModelValidators.decimalArcsecondsValidWedge.toCodec.withDecimalMask(2)
  val OffsetArcseconds: InputCodec[Angle]                      =
    ExploreModelValidators.decimalArcsecondsValidWedge.toCodec
      .withDecimalMask(2, integerDigits = 5.some)
  val NonNegativeArcseconds: InputCodec[Angle]                 =
    ExploreModelValidators.decimalArcsecondsValidWedge.toCodec
      .withDecimalMask(2, allowMinus = false)
  val NonNegativeArcsecondsOptional: InputCodec[Option[Angle]] =
    ExploreModelValidators.decimalArcsecondsValidWedge.optional.toCodec
      .withDecimalMask(2, allowMinus = false)
  val SignedArcsecondsOptional: InputCodec[Option[Angle]]      =
    ExploreModelValidators.decimalArcsecondsValidWedge.optional.toCodec.withDecimalMask(2)

  val PositiveArcseconds: InputCodec[Angle] =
    ExploreModelValidators.positiveDecimalArcsecondsValidWedge.toCodec
      .withDecimalMask(2, allowMinus = false)

  /** Finder chart zoom factor. */
  val FinderChartZoom: InputCodec[BigDecimal] =
    InputValidWedge.roundedBigDecimal(2.refined).toCodec.withDecimalMask(2)

  /** IFU field sizes vary by kind, so the parser is supplied; the mask is shared. */
  def ifuArcseconds(valid: InputValidFormat[Angle]): InputCodec[Angle] =
    valid.toCodec.withDecimalMask(2, allowMinus = false, integerDigits = 5.some)

  /** Air mass and hour angle bounds depend on the other bound, so the parser is supplied. */
  def elevationRange[A](valid: InputValidFormat[A]): InputCodec[A] =
    valid.toCodec.withDecimalMask(1)

  // Time
  val DurationHm: InputCodec[TimeSpan]                                                    = durationHM.toCodec.withRegexMask(Masks.DurationHm)
  val DurationHmOptional: InputCodec[Option[TimeSpan]]                                    =
    durationHM.optional.toCodec.withRegexMask(Masks.DurationHm)
  val DurationHms: InputCodec[TimeSpan]                                                   = durationHMS.toCodec.withRegexMask(Masks.DurationHms)
  val DurationHmOptS: InputCodec[TimeSpan]                                                =
    durationHMOptS.toCodec.withRegexMask(Masks.DurationHmOptS)
  val Time24h: InputCodec[LocalTime]                                                      = time24h.toCodec.withRegexMask(Masks.Hm)
  private def boundedExposure(min: TimeSpan, max: Option[TimeSpan]): InputCodec[TimeSpan] =
    val message: String =
      max.fold(s"Must be at least ${seconds(min)} s"): m =>
        s"Must be between ${seconds(min)} and ${seconds(m)} s"
    InputValidWedge[TimeSpan](
      durationMs
        .getValid(_)
        .flatMap: t =>
          if t >= min && max.forall(t <= _) then t.asRight
          else NonEmptyChain(NonEmptyString.unsafeFrom(message)).asLeft,
      durationMs.reverseGet
    ).toCodec
      .withDecimalMask(2, allowMinus = false)
  val PositiveSecondsOptional: InputCodec[Option[TimeSpan]]                               =
    InputValidWedge[TimeSpan](
      durationS
        .getValid(_)
        .flatMap: t =>
          if t > TimeSpan.Zero then t.asRight
          else NonEmptyChain("Must be positive".refined[NonEmpty]).asLeft,
      durationS.reverseGet
    ).optional.toCodec
      .withIntegerMask(allowMinus = false)
  val Igrins2CalibrationExposure: InputCodec[TimeSpan]                                    =
    boundedExposure(igrins2.MinExposureTime, none)
  val GhostCalibrationExposure: InputCodec[TimeSpan]                                      =
    boundedExposure(ghost.MinExposureTime, ghost.MaxExposureTime.some)
  val ProposalHours: InputCodec[BigDecimal Refined HourRange]                             =
    ExploreModelValidators.hoursValidWedge.toCodec.withDecimalMask(2)

  // Exposure times, checked against the instrument's error rules (see `ExposureTimeRules`): a
  // value the rules reject never leaves the field, so the ODB does not get to flag it. Warnings
  // are left to the ODB.
  private def checkedExposure(
    base:  InputValidWedge[TimeSpan],
    rules: List[ExposureRule]
  ): InputValidWedge[TimeSpan] =
    InputValidWedge[TimeSpan](
      base
        .getValid(_)
        .flatMap: t =>
          NonEmptyChain
            .fromSeq:
              ExposureRules
                .check(rules.filter(_.isError), t, ObserveClass.Science)
                .flatMap(v => NonEmptyString.from(v.message).toOption)
            .toLeft(t),
      base.reverseGet
    )

  private def exposureTime(
    base:  InputValidWedge[TimeSpan],
    rules: List[ExposureRule]
  ): InputValidWedge[Option[TimeSpan]] =
    checkedExposure(base, rules).optional

  def exposureTimeSeconds(rules: List[ExposureRule]): InputCodec[Option[TimeSpan]] =
    exposureTime(durationS, rules).toCodec.withIntegerMask(allowMinus = false)

  def exposureTimeMilliseconds(rules: List[ExposureRule]): InputCodec[Option[TimeSpan]] =
    exposureTime(durationMs, rules).toCodec.withDecimalMask(2, allowMinus = false)

  def calibrationExposureMilliseconds(rules: List[ExposureRule]): InputCodec[TimeSpan] =
    checkedExposure(durationMs, rules).toCodec.withDecimalMask(2, allowMinus = false)

  // Counts and numbers
  val Integer: InputCodec[Int]                                                    = InputValidSplitEpi.int.toCodec.withIntegerMask()
  val NonNegativeInt: InputCodec[NonNegInt]                                       =
    InputValidSplitEpi.nonNegInt.toCodec.withIntegerMask(allowMinus = false)
  val GnirsFocusMotorSteps: InputCodec[Int Refined GnirsFocusMotorStepRefinement] =
    ExploreModelValidators.GnirsFocusMotorStepsValidSplitEpi.toCodec.withIntegerMask()
  val PositiveInt: InputCodec[PosInt]                                             =
    InputValidSplitEpi.posInt.toCodec.withIntegerMask(allowMinus = false)
  val FixedGridSize: InputCodec[OffsetGenerator.FixedGrid.Size]                   =
    InputValidSplitEpi
      .refinedInt[Interval.Closed[1, 100]]
      .withErrorMessage(_ => "Must be between 1 and 100".refined)
      .toCodec
      .withIntegerMask(allowMinus = false)
  val MaxCalibrationSetCount: PosInt                                              = 1000.refined
  val CalibrationSetCount: InputCodec[PosInt]                                     =
    InputValidSplitEpi.posInt
      .andThen(
        ValidFilter[NonEmptyChain[NonEmptyString], PosInt](
          _.value <= MaxCalibrationSetCount.value,
          _ => NonEmptyChain("Must be at most 1000".refined[NonEmpty])
        )
      )
      .toCodec
      .withIntegerMask(allowMinus = false)
  val ExposureCount: InputCodec[Option[PosInt]]                                   =
    InputValidSplitEpi.posInt.optional.toCodec.withIntegerMask(allowMinus = false)
  private val PosShortValidSplitEpi: InputValidSplitEpi[PosShort]                 =
    InputValidSplitEpi(
      s =>
        InputValidSplitEpi.posInt
          .getValid(s)
          .flatMap: i =>
            Option
              .when(i.value <= Short.MaxValue)(PosShort.unsafeFrom(i.value.toShort))
              .toRight(NonEmptyChain("Must be at most 32767".refined[NonEmpty])),
      _.value.toString
    )
  val PositiveShortOptional: InputCodec[Option[PosShort]]                         =
    PosShortValidSplitEpi.optional.toCodec.withIntegerMask(allowMinus = false)
  val Percent: InputCodec[Int Refined ZeroTo100]                                  =
    InputValidSplitEpi.refinedInt[ZeroTo100].toCodec.withRegexMask(Masks.segment(100, 3))
  // SignalToNoise prints three decimals (milli-S/N), so the mask must accept them.
  val SignalToNoiseOptional: InputCodec[Option[SignalToNoise]]                    =
    ExploreModelValidators.signalToNoiseValidSplitEpi.optional.toCodec
      .withDecimalMask(3, allowMinus = false)
  val Brightness: InputCodec[BrightnessValue]                                     =
    ExploreModelValidators.brightnessValidWedge.toCodec
      .withScientificMask(integerDigits = 2, decimals = 3.some, exponentDigits = 2)
  // `InputValidSplitEpi.bigDecimal` prints an exponent below 1e-6, which a decimal mask rejects.
  private val PlainBigDecimal: InputValidSplitEpi[BigDecimal]                     =
    InputValidSplitEpi(InputValidSplitEpi.bigDecimal.getValid, _.bigDecimal.toPlainString)
  val PowerLawIndex: InputCodec[BigDecimal]                                       =
    PlainBigDecimal.toCodec.withUnboundedDecimalMask()
  val BlackBodyTemperatureK: InputCodec[PosInt]                                   =
    InputValidSplitEpi.posInt.toCodec.withIntegerMask(allowMinus = false)
  val LineWidth: InputCodec[LineWidthValue]                                       =
    PlainBigDecimal
      .refined[LineWidthValueRefinement](_ => NonEmptyChain("Invalid format".refined[NonEmpty]))
      .andThen(LineWidthValue.Value.reverse)
      .toCodec
      .withUnboundedDecimalMask(allowMinus = false)
  val LineFlux: InputCodec[LineFluxValue]                                         =
    InputValidSplitEpi
      .refinedBigDecimalWithScientificNotation[LineFluxValueRefinement]
      .andThen(LineFluxValue.Value.reverse)
      .toCodec
      .withScientificMask(decimals = none, allowMinus = false)
  val FluxDensityContinuum: InputCodec[FluxDensityContinuumValue]                 =
    InputValidSplitEpi
      .refinedBigDecimalWithScientificNotation[FluxDensityContinuumValueRefinement]
      .andThen(FluxDensityContinuumValue.Value.reverse)
      .toCodec
      .withScientificMask(decimals = none, allowMinus = false)

  // Wavelengths
  // The decimals follow each unit's wedge: μm prints four, nm one, Å none.
  private def seconds(t: TimeSpan): String =
    t.toSeconds.bigDecimal.stripTrailingZeros.toPlainString

  private def wavelengthMask(units: WavelengthUnits): InputmaskOptions =
    units match
      case WavelengthUnits.Micrometers => Masks.decimalOptions(4.some, false, none)
      case WavelengthUnits.Nanometers  => Masks.decimalOptions(1.some, false, none)
      case WavelengthUnits.Angstroms   => Masks.integerOptions(false, none)

  def wavelengthValid(units: WavelengthUnits): InputValidWedge[Wavelength] =
    units match
      case WavelengthUnits.Micrometers => ExploreModelValidators.wavelengthMicroValidWedge
      case WavelengthUnits.Nanometers  => ExploreModelValidators.wavelengthNanoValidWedge
      case WavelengthUnits.Angstroms   => ExploreModelValidators.wavelengthAngstromValidWedge

  def wavelength(units: WavelengthUnits): InputCodec[Wavelength] =
    wavelengthValid(units).toCodec.withMask(wavelengthMask(units))

  def wavelengthOptional(units: WavelengthUnits): InputCodec[Option[Wavelength]] =
    wavelengthValid(units).optional.toCodec.withMask(wavelengthMask(units))

  def wavelengthDelta(units: WavelengthUnits): InputCodec[Option[WavelengthDelta]] =
    val valid: InputValidWedge[WavelengthDelta] =
      units match
        case WavelengthUnits.Micrometers => ExploreModelValidators.wavelengthMicroDeltaValidWedge
        case WavelengthUnits.Nanometers  => ExploreModelValidators.wavelengthNanoDeltaValidWedge
        case WavelengthUnits.Angstroms   => ExploreModelValidators.wavelengthAngstromDeltaValidWedge
    valid.optional.toCodec.withMask(wavelengthMask(units))

  /** Step wavelengths keep 0.1 nm precision; the μm wedge already prints four decimals. */
  def sequenceWavelength(units: WavelengthUnits): InputCodec[Wavelength] = wavelength(units)

  /** Comma separated dithers in nm; the parser depends on the mode, so it is supplied. */
  def wavelengthDithers[A](valid: InputValidFormat[A]): InputCodec[A] =
    valid.toCodec.withRegexMask:
      Masks.commaList(Masks.nonEmptyDecimalPattern(3, 1, allowMinus = true))

  // Text
  val Text: InputCodec[String]                                 = InputCodec.Text
  val NonEmptyText: InputCodec[NonEmptyString]                 = InputValidSplitEpi.nonEmptyString.toCodec
  val NonEmptyTextOptional: InputCodec[Option[NonEmptyString]] =
    InputValidSplitEpi.nonEmptyString.optional.toCodec
  val EmailOptional: InputCodec[Option[EmailAddress]]          =
    ExploreModelValidators.MailValidator.optional.toCodec

object inputCodecs extends inputCodecs
