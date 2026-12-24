// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import io.circe.Decoder
import io.circe.generic.semiauto.*
import io.circe.refined.given
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.enums.OffsetPurpose
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.util.TimeSpan
import lucuma.odb.json.telescopeConfigSpec.decoder.given
import lucuma.odb.json.time.decoder.given
import monocle.Focus
import monocle.Lens
import monocle.Optional

/**
 * The nod & shuffle option of a GMOS observing mode: each setting as set explicitly, if it is, and
 * its default. `timePerPosition` is the one a step runs with, which a time and count exposure time
 * mode derives from the time of the whole step.
 */
case class GmosNodAndShuffleOption(
  defaultTelescopeConfigA:         TelescopeConfigSpec,
  explicitTelescopeConfigA:        Option[TelescopeConfigSpec],
  defaultTelescopeConfigB:         TelescopeConfigSpec,
  explicitTelescopeConfigB:        Option[TelescopeConfigSpec],
  defaultUseElectronicOffsetting:  Boolean,
  explicitUseElectronicOffsetting: Option[Boolean],
  defaultShuffleOffset:            PosInt,
  explicitShuffleOffset:           Option[PosInt],
  defaultTimePerPosition:          TimeSpan,
  explicitTimePerPosition:         Option[TimeSpan],
  timePerPosition:                 TimeSpan,
  defaultShuffleCycles:            PosInt,
  explicitShuffleCycles:           Option[PosInt]
) derives Eq:
  import GmosNodAndShuffleOption.*

  val telescopeConfigA: TelescopeConfigSpec =
    explicitTelescopeConfigA.getOrElse(defaultTelescopeConfigA)
  val telescopeConfigB: TelescopeConfigSpec =
    explicitTelescopeConfigB.getOrElse(defaultTelescopeConfigB)
  val useElectronicOffsetting: Boolean      =
    explicitUseElectronicOffsetting.getOrElse(defaultUseElectronicOffsetting)
  val shuffleOffset: PosInt                 =
    explicitShuffleOffset.getOrElse(defaultShuffleOffset)
  val shuffleCycles: PosInt                 =
    explicitShuffleCycles.getOrElse(defaultShuffleCycles)

  /** Open shutter time of a step. */
  val stepTime: TimeSpan =
    stepTimeOf(timePerPosition, shuffleCycles)

  /**
   * The option as the ODB resolves it for a time and count step of `time`: the cycles that bring
   * the time per position closest to the one set, and the even time per position they leave. Its
   * `stepTime` is the step that then runs, the closest to `time` that the rounding allows.
   */
  def atStepTime(time: TimeSpan): GmosNodAndShuffleOption =
    val defaultCycles: PosInt =
      GmosNodAndShuffleConfig.cyclesFor(
        time,
        explicitTimePerPosition.getOrElse(defaultTimePerPosition)
      )
    copy(
      defaultShuffleCycles = defaultCycles,
      timePerPosition = GmosNodAndShuffleConfig.timePerPositionFor(
        time,
        explicitShuffleCycles.getOrElse(defaultCycles)
      )
    )

  /** A step of a new time: the cycles and the time per position go back to their defaults. */
  def forStepTime(time: TimeSpan): GmosNodAndShuffleOption =
    copy(explicitTimePerPosition = none, explicitShuffleCycles = none).atStepTime(time)

  /**
   * The option after an edit of the exposure time mode. A time and count mode sets the time of a
   * whole step: a new time sets the cycles and the time per position anew, and turning the mode on
   * keeps what was set.
   */
  def withExposureTimeMode(
    previous: ExposureTimeMode,
    next:     ExposureTimeMode
  ): GmosNodAndShuffleOption =
    val previousTime: Option[TimeSpan] = StepTime.getOption(previous)
    StepTime
      .getOption(next)
      .filterNot(previousTime.contains)
      .fold(this): time =>
        if previousTime.isDefined then forStepTime(time) else atStepTime(time)

  /**
   * A new time per position under a time and count exposure time mode, as an even number of
   * seconds. The cycles stay and the step, which is `stepTime`, follows. Without an explicit time,
   * the cycles stay too and the time per position is its plain default, not the one an earlier step
   * time yielded: that step time is gone once the time per position was edited.
   */
  def withLinkedTimePerPosition(time: Option[TimeSpan]): GmosNodAndShuffleOption =
    val explicit: Option[TimeSpan] = time.map(even)
    copy(explicitTimePerPosition = explicit)
      .atStepTime(stepTimeOf(explicit.getOrElse(defaultTimePerPosition), shuffleCycles))

  /**
   * New cycles under a time and count exposure time mode. The time per position stays and the step,
   * which is `stepTime`, follows. Without explicit cycles, the step stays and the cycles are its
   * default ones.
   */
  def withLinkedShuffleCycles(cycles: Option[PosInt]): GmosNodAndShuffleOption =
    copy(explicitShuffleCycles = cycles)
      .atStepTime(cycles.fold(stepTime)(stepTimeOf(timePerPosition, _)))

  // Micro shuffle nods by a fraction of the slits of the mask, which only the ODB knows: its
  // defaults are those nods. With a band shuffle mask the defaults nod to sky, and there micro
  // shuffle has no positions at all, as in lucuma-core, which has none for a mask of another
  // design.
  private def positions(
    preset: GmosNodAndShufflePreset
  ): Option[(TelescopeConfig, TelescopeConfig)] =
    val defaults: (TelescopeConfig, TelescopeConfig) =
      (resolve(defaultTelescopeConfigA), resolve(defaultTelescopeConfigB))
    preset match
      case GmosNodAndShufflePreset.MosMicroShuffleNodAlongSlit =>
        Option.unless(fixedPositions(GmosNodAndShufflePreset.MosNodToSky).contains(defaults)):
          defaults
      case _                                                   =>
        fixedPositions(preset)

  /** Whether `preset` can be chosen: micro shuffle cannot with a band shuffle mask. */
  def offers(preset: GmosNodAndShufflePreset): Boolean =
    positions(preset).isDefined

  /** The preset the nod positions come to, if any. Presets are not stored. */
  def preset(presets: NonEmptyList[GmosNodAndShufflePreset]): Option[GmosNodAndShufflePreset] =
    presets.find(positions(_).contains((resolve(telescopeConfigA), resolve(telescopeConfigB))))

  /** Nods as `preset` does. The positions of the default preset are left unset. */
  def withPreset(preset: GmosNodAndShufflePreset): GmosNodAndShuffleOption =
    positions(preset).fold(this): (a, b) =>
      val isDefault: Boolean =
        resolve(defaultTelescopeConfigA) === a && resolve(defaultTelescopeConfigB) === b
      copy(
        explicitTelescopeConfigA = Option.unless(isDefault)(toSpec(a)),
        explicitTelescopeConfigB = Option.unless(isDefault)(toSpec(b))
      )

  /**
   * Nods as the mode does by default: the positions the ODB works out, which in MOS follow the
   * mask. Not `withPreset` of the first preset: with a band shuffle mask that is not the default.
   */
  def withDefaultPositions: GmosNodAndShuffleOption =
    copy(explicitTelescopeConfigA = none, explicitTelescopeConfigB = none)

  // Choosing a preset is not a customization: only hand-edited nod positions are.
  def isCustomized(presets: NonEmptyList[GmosNodAndShufflePreset]): Boolean =
    preset(presets).isEmpty ||
      explicitUseElectronicOffsetting.exists(_ =!= defaultUseElectronicOffsetting) ||
      explicitShuffleOffset.exists(_ =!= defaultShuffleOffset) ||
      explicitTimePerPosition.exists(_ =!= defaultTimePerPosition) ||
      explicitShuffleCycles.exists(_ =!= defaultShuffleCycles)

  def revertCustomizations(
    presets: NonEmptyList[GmosNodAndShufflePreset]
  ): GmosNodAndShuffleOption =
    val keepPositions: Boolean = preset(presets).isDefined
    copy(
      explicitTelescopeConfigA = explicitTelescopeConfigA.filter(_ => keepPositions),
      explicitTelescopeConfigB = explicitTelescopeConfigB.filter(_ => keepPositions),
      explicitUseElectronicOffsetting = none,
      explicitShuffleOffset = none,
      explicitTimePerPosition = none,
      explicitShuffleCycles = none
    )

object GmosNodAndShuffleOption:
  private def stepTimeOf(timePerPosition: TimeSpan, cycles: PosInt): TimeSpan =
    TimeSpan.unsafeFromMicroseconds(timePerPosition.toMicroseconds * 2L * cycles.value)

  // The nearest even number of seconds: what one cycle leaves of a step of both its positions.
  private def even(timePerPosition: TimeSpan): TimeSpan =
    GmosNodAndShuffleConfig.timePerPositionFor(stepTimeOf(timePerPosition, OneCycle), OneCycle)

  private val OneCycle: PosInt = PosInt.unsafeFrom(1)

  /** The time of a whole step, which a time and count exposure time mode sets. */
  val StepTime: Optional[ExposureTimeMode, TimeSpan] =
    ExposureTimeMode.timeAndCount.andThen(ExposureTimeMode.TimeAndCountMode.time)

  // GMOS has no modeled science aperture, so a position without an explicit purpose is on the
  // object, as the ODB resolves it.
  private def resolve(spec: TelescopeConfigSpec): TelescopeConfig =
    spec.toTelescopeConfig(_ => OffsetPurpose.Object)

  private def toSpec(config: TelescopeConfig): TelescopeConfigSpec =
    TelescopeConfigSpec(config.offset, config.guiding, config.purpose.some)

  // The positions of a preset before a mask is attached, which is all there is to them outside
  // micro shuffle.
  private def fixedPositions(
    preset: GmosNodAndShufflePreset
  ): Option[(TelescopeConfig, TelescopeConfig)] =
    GmosNodAndShuffleConfig.positions(preset, none)

  given Decoder[GmosNodAndShuffleOption] = deriveDecoder

  val explicitTelescopeConfigA: Lens[GmosNodAndShuffleOption, Option[TelescopeConfigSpec]] =
    Focus[GmosNodAndShuffleOption](_.explicitTelescopeConfigA)
  val explicitTelescopeConfigB: Lens[GmosNodAndShuffleOption, Option[TelescopeConfigSpec]] =
    Focus[GmosNodAndShuffleOption](_.explicitTelescopeConfigB)
  val explicitUseElectronicOffsetting: Lens[GmosNodAndShuffleOption, Option[Boolean]]      =
    Focus[GmosNodAndShuffleOption](_.explicitUseElectronicOffsetting)
  val explicitShuffleOffset: Lens[GmosNodAndShuffleOption, Option[PosInt]]                 =
    Focus[GmosNodAndShuffleOption](_.explicitShuffleOffset)
  val explicitTimePerPosition: Lens[GmosNodAndShuffleOption, Option[TimeSpan]]             =
    Focus[GmosNodAndShuffleOption](_.explicitTimePerPosition)
  val explicitShuffleCycles: Lens[GmosNodAndShuffleOption, Option[PosInt]]                 =
    Focus[GmosNodAndShuffleOption](_.explicitShuffleCycles)
