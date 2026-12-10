// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.sequence

import cats.effect.IO
import cats.syntax.all.*
import clue.StreamingClient
import crystal.react.*
import crystal.react.hooks.*
import explore.*
import explore.model.AppContext
import explore.model.Observation
import japgolly.scalajs.react.*
import lucuma.core.model.Target
import lucuma.core.util.Timestamp
import lucuma.schemas.ObservationDB
import lucuma.ui.reusability.given
import lucuma.ui.sequence.LiveSequence

import scala.concurrent.duration.*

object SequenceTileHelper:
  protected[sequence] def useLiveSequence(
    obsId:               Observation.Id,
    targetIds:           List[Target.Id],
    customSedTimestamps: List[Timestamp],
    includeItc:          Boolean
  ): HookResult[LiveSequence] =
    for
      ctx                                     <- useGivenContext(AppContext)
      given StreamingClient[IO, ObservationDB] = ctx.clients.odb
      visits                                  <- useEffectKeepResultOnMount(ctx.odbApi.observationVisits(obsId))
      sequenceData                            <-
        useEffectKeepResultWithDeps(includeItc): includeItc =>
          ctx.odbApi.sequenceData(obsId, includeItc)
      // The throttled callback and the subscriptions are created once, so they must read the
      // current refresh: the first one queries with the initial `includeItc`.
      latestRefresh                           <- useRef(sequenceData.refresh.value)
      _                                       <-
        useEffectWithDeps(sequenceData.refresh)(refresh => latestRefresh.set(refresh.value))
      refreshVisits                           <- useThrottledCallback(5.seconds)(visits.refresh.value.to[IO])
      refreshSequence                         <-
        useThrottledCallback(2.seconds)(latestRefresh.get.flatMap(identity).to[IO])
      _                                       <-
        useEffectStreamResourceOnMount: // Subscribe to observation edits
          ctx.odbApi
            .observationEditSubscription(obsId)
            .map(_.evalMap(_ => refreshSequence))
      _                                       <-
        useEffectStreamResourceOnMount: // Subscribe to target edits
          targetIds
            .traverse: targetId =>
              ctx.odbApi.targetEditSubscription(targetId)
            .map(_.combineAll.evalMap(_ => refreshSequence))
      _                                       <-
        useEffectStreamResourceOnMount: // Subscribe to step executed events
          ctx.odbApi
            .stepEventSubscription(obsId)
            .map:
              _.evalMap(_ => (refreshSequence >> refreshVisits).to[IO])
      _                                       <-
        useEffectStreamResourceOnMount: // Subscribe to dataset edits
          ctx.odbApi
            .datasetEventSubscription(obsId)
            .map:
              _.evalMap(_ => (refreshSequence >> refreshVisits).to[IO])
      _                                       <-
        useEffectStreamOnMount: // Resync after a reconnection
          ctx.odbReconnections.evalMap(_ => (refreshSequence >> refreshVisits).to[IO])
      _                                       <-
        useEffectWithDeps(customSedTimestamps): _ =>
          // if the timestamp for a custom sed attachment changes, it means either a new custom sed
          // has been assigned, OR a new version of the custom sed has been uploaded. This is to
          // catch the latter case.
          refreshSequence.value
    yield LiveSequence(visits.state, sequenceData.state, sequenceData.isRunning)
