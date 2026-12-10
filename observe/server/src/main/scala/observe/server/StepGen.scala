// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import cats.syntax.eq.*
import lucuma.core.enums.Breakpoint
import lucuma.core.enums.SequenceType
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig as CoreTelescopeConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import observe.model.Subsystem
import observe.model.SubsystemOverrides
import observe.model.dhs.DataId
import observe.server.engine.EngineStep

sealed trait StepGen[F[_]]:
  type D
  def atomId: Atom.Id
  def sequenceType: SequenceType
  def id: Step.Id
  def dataId: DataId
  def subsystems: Set[Subsystem]
  def obsControl: SubsystemOverrides => InstrumentHandler.ObserveControl[F]
  def generator: StepActionsGen[F]
  def instConfig: D
  def config: StepConfig
  def kind: StepKind
  def telescopeConfig: CoreTelescopeConfig
  def breakpoint: Breakpoint
  def statusGen: StepStatusGen = StepStatusGen.Null

  def isSameAs(other: StepGen[F]): Boolean =
    atomId === other.atomId && sequenceType === other.sequenceType && id === other.id && dataId === other.dataId && subsystems === other.subsystems &&
      config === other.config && kind === other.kind && telescopeConfig === other.telescopeConfig &&
      ((this, other) match
        case (a: StepGen.GmosNorth[F], b: StepGen.GmosNorth[F])   =>
          a.instConfig === b.instConfig
        case (a: StepGen.GmosSouth[F], b: StepGen.GmosSouth[F])   =>
          a.instConfig === b.instConfig
        case (a: StepGen.Flamingos2[F], b: StepGen.Flamingos2[F]) =>
          a.instConfig === b.instConfig
        case (a: StepGen.Igrins2[F], b: StepGen.Igrins2[F])       =>
          a.instConfig === b.instConfig
        case (a: StepGen.Gnirs[F], b: StepGen.Gnirs[F])           =>
          a.instConfig === b.instConfig
        case (a: StepGen.Ghost[F], b: StepGen.Ghost[F])           =>
          a.instConfig === b.instConfig
        case (a: StepGen.Scorpio[F], b: StepGen.Scorpio[F])       =>
          a.instConfig === b.instConfig
        case _                                                    =>
          false)

object StepGen:
  type Aux[F[_], D0] = StepGen[F] { type D = D0 }

  type Factory[F[_], D] = (
    atomId: Atom.Id,
    sequenceType: SequenceType,
    id: Step.Id,
    dataId: DataId,
    subsystems: Set[Subsystem],
    obsControl: SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator: StepActionsGen[F],
    instConfig: D,
    config: StepConfig,
    kind: StepKind,
    telescopeConfig: CoreTelescopeConfig,
    breakpoint: Breakpoint,
    statusGen: StepStatusGen
  ) => Aux[F, D]

  def generate[F[_]](
    step:               StepGen[F],
    subsystemOverrides: SubsystemOverrides,
    ctx:                HeaderExtraData
  ): (EngineStep[F], Breakpoint) =
    (EngineStep[F](step.id, step.generator.generate(ctx, subsystemOverrides)), step.breakpoint)

  case class GmosNorth[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             gmos.DynamicConfig.GmosNorth,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = gmos.DynamicConfig.GmosNorth

  case class GmosSouth[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             gmos.DynamicConfig.GmosSouth,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = gmos.DynamicConfig.GmosSouth

  case class Flamingos2[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             Flamingos2DynamicConfig,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = Flamingos2DynamicConfig

  case class Igrins2[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             Igrins2DynamicConfig,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = Igrins2DynamicConfig

  case class Gnirs[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             GnirsDynamicConfig,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = GnirsDynamicConfig

  case class Ghost[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             GhostDynamicConfig,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = GhostDynamicConfig

  case class Scorpio[F[_]](
    atomId:                 Atom.Id,
    sequenceType:           SequenceType,
    id:                     Step.Id,
    dataId:                 DataId,
    subsystems:             Set[Subsystem],
    obsControl:             SubsystemOverrides => InstrumentHandler.ObserveControl[F],
    generator:              StepActionsGen[F],
    instConfig:             ScorpioDynamicConfig,
    config:                 StepConfig,
    kind:                   StepKind,
    telescopeConfig:        CoreTelescopeConfig,
    breakpoint:             Breakpoint,
    override val statusGen: StepStatusGen = StepStatusGen.Null
  ) extends StepGen[F]:
    type D = ScorpioDynamicConfig
