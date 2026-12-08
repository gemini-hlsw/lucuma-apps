// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.engine

import cats.effect.IO
import cats.syntax.option.*
import observe.model.CurrentConditions
import observe.model.DaytimeQueue
import observe.model.Observation
import observe.model.SubsystemOverrides
import observe.server.EngineState
import observe.server.Selected
import observe.server.SequenceData
import observe.server.TestCommon.*

object TestUtil {
  def initStateWithSequence(
    obsId: Observation.Id,
    seq:   SequenceState[IO]
  ): EngineState[IO] =
    val odbObs = odbObservation(obsId)
    EngineState[IO](
      selected = Selected(
        gmosNorth = SequenceData
          .GmosNorth[IO](
            observer = none,
            overrides = SubsystemOverrides.AllEnabled,
            observation = odbObs,
            constraintSet = odbObs.constraintSet,
            staticCfg = staticCfg1,
            seq = seq,
            pendingObsCmd = none,
            visitStartDone = false,
            sequenceSubsystems = Set.empty
          )
          .some,
        gmosSouth = none,
        ghost = none,
        flamingos2 = none,
        igrins2 = none,
        gnirs = none,
        scorpio = none
      ),
      conditions = CurrentConditions.Default,
      operator = None,
      daytimeQueue = DaytimeQueue.Empty,
      daytimeQueueObserver = none,
      daytimeQueueLampsOff = false
    )
}
