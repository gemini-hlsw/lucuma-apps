// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.derived.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.SequenceType
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.util.TimestampInterval
import lucuma.schemas.model.enums.AtomExecutionState
import monocle.Focus
import monocle.Lens

enum AtomRecord[+D]:
  def id: Atom.Id
  def description: Option[NonEmptyString]
  def executionState: AtomExecutionState
  def interval: Option[TimestampInterval]
  def sequenceType: SequenceType
  def steps: List[StepRecord[D]]

  case GmosNorth protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.GmosNorth]
  ) extends AtomRecord[gmos.DynamicConfig.GmosNorth]

  case GmosSouth protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.GmosSouth]
  ) extends AtomRecord[gmos.DynamicConfig.GmosSouth]

  case Flamingos2 protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.Flamingos2]
  ) extends AtomRecord[Flamingos2DynamicConfig]

  case Igrins2 protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.Igrins2]
  ) extends AtomRecord[Igrins2DynamicConfig]

  case Ghost protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.Ghost]
  ) extends AtomRecord[GhostDynamicConfig]

  case Gnirs protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.Gnirs]
  ) extends AtomRecord[GnirsDynamicConfig]

  case Scorpio protected[schemas] (
    id:             Atom.Id,
    description:    Option[NonEmptyString],
    executionState: AtomExecutionState,
    interval:       Option[TimestampInterval],
    sequenceType:   SequenceType,
    steps:          List[StepRecord.Scorpio]
  ) extends AtomRecord[ScorpioDynamicConfig]

object AtomRecord:
  given [A]: Eq[AtomRecord[A]] = Eq.derived

  object GmosNorth:
    given Eq[GmosNorth] = Eq.derived

    val id: Lens[GmosNorth, Atom.Id] =
      Focus[GmosNorth](_.id)

    val description: Lens[GmosNorth, Option[NonEmptyString]] =
      Focus[GmosNorth](_.description)

    val executionState: Lens[GmosNorth, AtomExecutionState] =
      Focus[GmosNorth](_.executionState)

    val interval: Lens[GmosNorth, Option[TimestampInterval]] =
      Focus[GmosNorth](_.interval)

    val sequenceType: Lens[GmosNorth, SequenceType] =
      Focus[GmosNorth](_.sequenceType)

    val steps: Lens[GmosNorth, List[StepRecord.GmosNorth]] =
      Focus[GmosNorth](_.steps)

  object GmosSouth:
    given Eq[GmosSouth] = Eq.derived

    val id: Lens[GmosSouth, Atom.Id] =
      Focus[GmosSouth](_.id)

    val description: Lens[GmosSouth, Option[NonEmptyString]] =
      Focus[GmosSouth](_.description)

    val interval: Lens[GmosSouth, Option[TimestampInterval]] =
      Focus[GmosSouth](_.interval)

    val sequenceType: Lens[GmosSouth, SequenceType] =
      Focus[GmosSouth](_.sequenceType)

    val steps: Lens[GmosSouth, List[StepRecord.GmosSouth]] =
      Focus[GmosSouth](_.steps)

  object Flamingos2:
    given Eq[Flamingos2] = Eq.derived

    val id: Lens[Flamingos2, Atom.Id] =
      Focus[Flamingos2](_.id)

    val description: Lens[Flamingos2, Option[NonEmptyString]] =
      Focus[Flamingos2](_.description)

    val executionState: Lens[Flamingos2, AtomExecutionState] =
      Focus[Flamingos2](_.executionState)

    val interval: Lens[Flamingos2, Option[TimestampInterval]] =
      Focus[Flamingos2](_.interval)

    val sequenceType: Lens[Flamingos2, SequenceType] =
      Focus[Flamingos2](_.sequenceType)

    val steps: Lens[Flamingos2, List[StepRecord.Flamingos2]] =
      Focus[Flamingos2](_.steps)

  object Igrins2:
    given Eq[Igrins2] = Eq.derived

    val id: Lens[Igrins2, Atom.Id] =
      Focus[Igrins2](_.id)

    val description: Lens[Igrins2, Option[NonEmptyString]] =
      Focus[Igrins2](_.description)

    val executionState: Lens[Igrins2, AtomExecutionState] =
      Focus[Igrins2](_.executionState)

    val interval: Lens[Igrins2, Option[TimestampInterval]] =
      Focus[Igrins2](_.interval)

    val sequenceType: Lens[Igrins2, SequenceType] =
      Focus[Igrins2](_.sequenceType)

    val steps: Lens[Igrins2, List[StepRecord.Igrins2]] =
      Focus[Igrins2](_.steps)

  object Ghost:
    given Eq[Ghost] = Eq.derived

    val id: Lens[Ghost, Atom.Id] =
      Focus[Ghost](_.id)

    val description: Lens[Ghost, Option[NonEmptyString]] =
      Focus[Ghost](_.description)

    val executionState: Lens[Ghost, AtomExecutionState] =
      Focus[Ghost](_.executionState)

    val interval: Lens[Ghost, Option[TimestampInterval]] =
      Focus[Ghost](_.interval)

    val sequenceType: Lens[Ghost, SequenceType] =
      Focus[Ghost](_.sequenceType)

    val steps: Lens[Ghost, List[StepRecord.Ghost]] =
      Focus[Ghost](_.steps)

  object Gnirs:
    given Eq[Gnirs] = Eq.derived

    val id: Lens[Gnirs, Atom.Id] =
      Focus[Gnirs](_.id)

    val description: Lens[Gnirs, Option[NonEmptyString]] =
      Focus[Gnirs](_.description)

    val executionState: Lens[Gnirs, AtomExecutionState] =
      Focus[Gnirs](_.executionState)

    val interval: Lens[Gnirs, Option[TimestampInterval]] =
      Focus[Gnirs](_.interval)

    val sequenceType: Lens[Gnirs, SequenceType] =
      Focus[Gnirs](_.sequenceType)

    val steps: Lens[Gnirs, List[StepRecord.Gnirs]] =
      Focus[Gnirs](_.steps)

  object Scorpio:
    given Eq[Scorpio] = Eq.derived

    val id: Lens[Scorpio, Atom.Id] =
      Focus[Scorpio](_.id)

    val description: Lens[Scorpio, Option[NonEmptyString]] =
      Focus[Scorpio](_.description)

    val executionState: Lens[Scorpio, AtomExecutionState] =
      Focus[Scorpio](_.executionState)

    val interval: Lens[Scorpio, Option[TimestampInterval]] =
      Focus[Scorpio](_.interval)

    val sequenceType: Lens[Scorpio, SequenceType] =
      Focus[Scorpio](_.sequenceType)

    val steps: Lens[Scorpio, List[StepRecord.Scorpio]] =
      Focus[Scorpio](_.steps)
