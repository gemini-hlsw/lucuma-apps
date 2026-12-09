// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import lucuma.schemas.ObservationDB
import lucuma.schemas.model.GmosNodAndShuffleOption

@GraphQLType("GmosNodAndShuffleConfig")
object GmosNodAndShuffleConfigSubquery
    extends GraphQLSubquery.Typed[ObservationDB, GmosNodAndShuffleOption]:
  override val subquery = gql"""
        {
          defaultTelescopeConfigA $TelescopeConfigSpecSubquery
          explicitTelescopeConfigA $TelescopeConfigSpecSubquery
          defaultTelescopeConfigB $TelescopeConfigSpecSubquery
          explicitTelescopeConfigB $TelescopeConfigSpecSubquery
          defaultUseElectronicOffsetting
          explicitUseElectronicOffsetting
          defaultShuffleOffset
          explicitShuffleOffset
          defaultTimePerPosition $TimeSpanSubquery
          explicitTimePerPosition $TimeSpanSubquery
          timePerPosition $TimeSpanSubquery
          defaultShuffleCycles
          explicitShuffleCycles
        }
      """
