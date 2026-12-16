// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import lucuma.core.enums.ExecutionEnvironment
import observe.model.Observation
import observe.server.keywords.*
import observe.server.tcs.Tcs

import odb.OdbProxy

/**
 * Describes the parameters for an observation
 */
final case class ObserveEnvironment[F[_]](
  odb:             OdbProxy[F],
  dhs:             DhsClientProvider[F],
  stepType:        StepKind,
  obsId:           Observation.Id,
  inst:            InstrumentHandler[F],
  otherSubsystems: List[SubsystemHandler[F]],
  headersFor:      KeywordsClient[F] => HeaderExtraData => List[Header[F]],
  ctx:             HeaderExtraData,
  environment:     ExecutionEnvironment
) {
  def headers: HeaderExtraData => List[Header[F]] = headersFor(inst.keywordsClient)

  def getTcs: Option[Tcs[F]] = otherSubsystems.collectFirst {
    case x if x.isInstanceOf[Tcs[F]] => x.asInstanceOf[Tcs[F]]
  }
}
