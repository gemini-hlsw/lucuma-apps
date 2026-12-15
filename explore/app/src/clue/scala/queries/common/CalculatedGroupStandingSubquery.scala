// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.core.model.group.GroupStanding
import lucuma.core.util.CalculatedValue
import lucuma.odb.json.groupprogress.given
import lucuma.schemas.ObservationDB
import lucuma.schemas.decoders.given

@GraphQL
@GraphQLType("CalculatedGroupStanding")
object CalculatedGroupStandingSubquery
    extends GraphQLSubquery.Typed[ObservationDB, CalculatedValue[GroupStanding]]:
  override val subquery = gql"""
    {
      calculationState
      value {
        status
        groupId
      }
    }
  """
