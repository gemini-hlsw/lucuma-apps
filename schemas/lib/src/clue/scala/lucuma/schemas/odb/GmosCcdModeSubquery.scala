// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.core.model.sequence.gmos.GmosCcdMode
import lucuma.odb.json.gmos.given
import lucuma.schemas.ObservationDB

@GraphQL
@GraphQLType("GmosCcdMode")
object GmosCcdModeSubquery extends GraphQLSubquery.Typed[ObservationDB, GmosCcdMode]:
  override val subquery = gql"""
        {
          xBin
          yBin
          ampCount
          ampGain
          ampReadMode
        }
      """
