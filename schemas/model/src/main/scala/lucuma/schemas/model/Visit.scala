// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.given
import lucuma.core.enums.SequenceType
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import monocle.Focus
import monocle.Lens
import monocle.Optional
import monocle.Prism
import monocle.Traversal
import monocle.macros.GenPrism

enum Visit[+D]:
  def id: Visit.Id
  def effectiveTime: Timestamp
  def interval: Option[TimestampInterval]
  def atoms: List[AtomRecord[D]]

  def acquisitionAtoms: List[AtomRecord[D]] =
    atoms.filter(_.sequenceType === SequenceType.Acquisition)

  def scienceAtoms: List[AtomRecord[D]] =
    atoms.filter(_.sequenceType === SequenceType.Science)

  case GmosNorth(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.GmosNorth]
  ) extends Visit[gmos.DynamicConfig.GmosNorth]

  case GmosSouth(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.GmosSouth]
  ) extends Visit[gmos.DynamicConfig.GmosSouth]

  case Flamingos2(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.Flamingos2]
  ) extends Visit[Flamingos2DynamicConfig]

  case Igrins2(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.Igrins2]
  ) extends Visit[Igrins2DynamicConfig]

  case Ghost(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.Ghost]
  ) extends Visit[GhostDynamicConfig]

  case Gnirs(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.Gnirs]
  ) extends Visit[GnirsDynamicConfig]

  case Scorpio(
    id:            Visit.Id,
    effectiveTime: Timestamp,
    interval:      Option[TimestampInterval],
    atoms:         List[AtomRecord.Scorpio]
  ) extends Visit[ScorpioDynamicConfig]

object Visit:
  type Id = lucuma.core.model.Visit.Id
  val Id = lucuma.core.model.Visit.Id

  given [A]: Eq[Visit[A]] = Eq.derived

  object GmosNorth:
    given Eq[GmosNorth] = Eq.derived

    val id: Lens[GmosNorth, Visit.Id] =
      Focus[GmosNorth](_.id)

    val effectiveTime: Lens[GmosNorth, Timestamp] =
      Focus[GmosNorth](_.effectiveTime)

    val interval: Lens[GmosNorth, Option[TimestampInterval]] =
      Focus[GmosNorth](_.interval)

    val atoms: Lens[GmosNorth, List[AtomRecord.GmosNorth]] =
      Focus[GmosNorth](_.atoms)

  object GmosSouth:
    given Eq[GmosSouth] = Eq.derived

    val id: Lens[GmosSouth, Visit.Id] =
      Focus[GmosSouth](_.id)

    val effectiveTime: Lens[GmosSouth, Timestamp] =
      Focus[GmosSouth](_.effectiveTime)

    val interval: Lens[GmosSouth, Option[TimestampInterval]] =
      Focus[GmosSouth](_.interval)

    val atoms: Lens[GmosSouth, List[AtomRecord.GmosSouth]] =
      Focus[GmosSouth](_.atoms)

  object Flamingos2:
    given Eq[Flamingos2] = Eq.derived

    val id: Lens[Flamingos2, Visit.Id] =
      Focus[Flamingos2](_.id)

    val effectiveTime: Lens[Flamingos2, Timestamp] =
      Focus[Flamingos2](_.effectiveTime)

    val interval: Lens[Flamingos2, Option[TimestampInterval]] =
      Focus[Flamingos2](_.interval)

    val atoms: Lens[Flamingos2, List[AtomRecord.Flamingos2]] =
      Focus[Flamingos2](_.atoms)

  object Igrins2:
    given Eq[Igrins2] = Eq.derived

    val id: Lens[Igrins2, Visit.Id] =
      Focus[Igrins2](_.id)

    val effectiveTime: Lens[Igrins2, Timestamp] =
      Focus[Igrins2](_.effectiveTime)

    val interval: Lens[Igrins2, Option[TimestampInterval]] =
      Focus[Igrins2](_.interval)

    val atoms: Lens[Igrins2, List[AtomRecord.Igrins2]] =
      Focus[Igrins2](_.atoms)

  object Ghost:
    given Eq[Ghost] = Eq.derived

    val id: Lens[Ghost, Visit.Id] =
      Focus[Ghost](_.id)

    val effectiveTime: Lens[Ghost, Timestamp] =
      Focus[Ghost](_.effectiveTime)

    val interval: Lens[Ghost, Option[TimestampInterval]] =
      Focus[Ghost](_.interval)

    val atoms: Lens[Ghost, List[AtomRecord.Ghost]] =
      Focus[Ghost](_.atoms)

  object Gnirs:
    given Eq[Gnirs] = Eq.derived

    val id: Lens[Gnirs, Visit.Id] =
      Focus[Gnirs](_.id)

    val effectiveTime: Lens[Gnirs, Timestamp] =
      Focus[Gnirs](_.effectiveTime)

    val interval: Lens[Gnirs, Option[TimestampInterval]] =
      Focus[Gnirs](_.interval)

    val atoms: Lens[Gnirs, List[AtomRecord.Gnirs]] =
      Focus[Gnirs](_.atoms)

  object Scorpio:
    given Eq[Scorpio] = Eq.derived

    val id: Lens[Scorpio, Visit.Id] =
      Focus[Scorpio](_.id)

    val effectiveTime: Lens[Scorpio, Timestamp] =
      Focus[Scorpio](_.effectiveTime)

    val interval: Lens[Scorpio, Option[TimestampInterval]] =
      Focus[Scorpio](_.interval)

    val atoms: Lens[Scorpio, List[AtomRecord.Scorpio]] =
      Focus[Scorpio](_.atoms)

  val gmosNorth: Prism[Visit[?], Visit.GmosNorth]   = GenPrism[Visit[?], Visit.GmosNorth]
  val gmosSouth: Prism[Visit[?], Visit.GmosSouth]   = GenPrism[Visit[?], Visit.GmosSouth]
  val flamingos2: Prism[Visit[?], Visit.Flamingos2] = GenPrism[Visit[?], Visit.Flamingos2]
  val gnirs: Prism[Visit[?], Visit.Gnirs]           = GenPrism[Visit[?], Visit.Gnirs]
  val igrins2: Prism[Visit[?], Visit.Igrins2]       = GenPrism[Visit[?], Visit.Igrins2]
  val ghost: Prism[Visit[?], Visit.Ghost]           = GenPrism[Visit[?], Visit.Ghost]
  val scorpio: Prism[Visit[?], Visit.Scorpio]       = GenPrism[Visit[?], Visit.Scorpio]

  val gmosNorthAtoms: Optional[Visit[?], List[AtomRecord.GmosNorth]]   =
    gmosNorth.andThen(Visit.GmosNorth.atoms)
  val gmosSouthAtoms: Optional[Visit[?], List[AtomRecord.GmosSouth]]   =
    gmosSouth.andThen(Visit.GmosSouth.atoms)
  val flamingos2Atoms: Optional[Visit[?], List[AtomRecord.Flamingos2]] =
    flamingos2.andThen(Visit.Flamingos2.atoms)
  val gnirsAtoms: Optional[Visit[?], List[AtomRecord.Gnirs]]           =
    gnirs.andThen(Visit.Gnirs.atoms)
  val igrins2Atoms: Optional[Visit[?], List[AtomRecord.Igrins2]]       =
    igrins2.andThen(Visit.Igrins2.atoms)
  val ghostAtoms: Optional[Visit[?], List[AtomRecord.Ghost]]           =
    ghost.andThen(Visit.Ghost.atoms)
  val scorpioAtoms: Optional[Visit[?], List[AtomRecord.Scorpio]]       =
    scorpio.andThen(Visit.Scorpio.atoms)

  val gmosNorthAtomSteps: Traversal[Visit[?], List[StepRecord.GmosNorth]]   =
    gmosNorthAtoms.each.andThen(AtomRecord.GmosNorth.steps)
  val gmosSouthAtomSteps: Traversal[Visit[?], List[StepRecord.GmosSouth]]   =
    gmosSouthAtoms.each.andThen(AtomRecord.GmosSouth.steps)
  val flamingos2AtomSteps: Traversal[Visit[?], List[StepRecord.Flamingos2]] =
    flamingos2Atoms.each.andThen(AtomRecord.Flamingos2.steps)
  val gnirsAtomSteps: Traversal[Visit[?], List[StepRecord.Gnirs]]           =
    gnirsAtoms.each.andThen(AtomRecord.Gnirs.steps)
  val igrins2AtomSteps: Traversal[Visit[?], List[StepRecord.Igrins2]]       =
    igrins2Atoms.each.andThen(AtomRecord.Igrins2.steps)
  val ghostAtomSteps: Traversal[Visit[?], List[StepRecord.Ghost]]           =
    ghostAtoms.each.andThen(AtomRecord.Ghost.steps)
  val scorpioAtomSteps: Traversal[Visit[?], List[StepRecord.Scorpio]]       =
    scorpioAtoms.each.andThen(AtomRecord.Scorpio.steps)
