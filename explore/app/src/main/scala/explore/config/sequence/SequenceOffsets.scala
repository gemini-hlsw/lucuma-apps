// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.sequence

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import lucuma.core.enums.OffsetPurpose
import lucuma.core.math.Offset
import lucuma.core.model.sequence.ExecutionSequence
import lucuma.core.model.sequence.InstrumentExecutionConfig
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig

/**
 * The positions the science sequence still has to visit, each one once, in visiting order.
 *
 * @param hasMore
 *   the sequence is longer than what was loaded, so positions may be missing
 */
case class SequenceOffsets(science: List[Offset], sky: List[Offset], hasMore: Boolean) derives Eq:
  def hasOffsets: Boolean = (science ++ sky).exists(_ =!= Offset.Zero)

object SequenceOffsets:
  val Empty: SequenceOffsets = SequenceOffsets(Nil, Nil, false)

  def fromTelescopeConfigs(configs: List[TelescopeConfig], hasMore: Boolean): SequenceOffsets =
    val (sky, science) = configs.partition(_.purpose === OffsetPurpose.Sky)
    SequenceOffsets(science.map(_.offset).distinct, sky.map(_.offset).distinct, hasMore)

  private def fromSequence[D](sequence: Option[ExecutionSequence[D]]): SequenceOffsets =
    sequence.fold(Empty): s =>
      fromTelescopeConfigs(
        (s.nextAtom :: s.possibleFuture)
          .flatMap(_.steps.toList)
          .filter(_.stepConfig === StepConfig.Science)
          .map(_.telescopeConfig),
        s.hasMore
      )

  def fromConfig(config: InstrumentExecutionConfig): SequenceOffsets =
    config match
      case c: InstrumentExecutionConfig.GmosNorth  => fromSequence(c.executionConfig.science)
      case c: InstrumentExecutionConfig.GmosSouth  => fromSequence(c.executionConfig.science)
      case c: InstrumentExecutionConfig.Flamingos2 => fromSequence(c.executionConfig.science)
      case c: InstrumentExecutionConfig.Gnirs      => fromSequence(c.executionConfig.science)
      case _                                       => Empty
