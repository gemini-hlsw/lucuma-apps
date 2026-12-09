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
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.model.sequence.gmos.GmosNodAndShuffleConfig
import lucuma.core.util.TimeSpan
import lucuma.odb.json.telescopeConfigSpec.decoder.given
import lucuma.odb.json.time.decoder.given
import monocle.Focus
import monocle.Lens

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
    TimeSpan.unsafeFromMicroseconds(timePerPosition.toMicroseconds * 2L * shuffleCycles.value)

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
  // GMOS has no modeled science aperture, so a position without an explicit purpose is on the
  // object, as the ODB resolves it.
  private def resolve(spec: TelescopeConfigSpec): TelescopeConfig =
    spec.toTelescopeConfig(_ => OffsetPurpose.Object)

  private def toSpec(config: TelescopeConfig): TelescopeConfigSpec =
    TelescopeConfigSpec(config.offset, config.guiding, config.purpose.some)

  // Long slit and IFU presets need no mask design.
  private def positions(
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
