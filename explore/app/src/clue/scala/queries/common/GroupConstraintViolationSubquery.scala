// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.odb.json.groupprogress.given
import lucuma.schemas.ObservationDB

// Selects every field the odb decoder (lucuma.odb.json.groupprogress) reads.
@GraphQL
@GraphQLType("GroupConstraintViolation")
object GroupConstraintViolationSubquery
    extends GraphQLSubquery.Typed[ObservationDB, GroupConstraintViolation]:
  override val subquery = gql"""
    {
      code
      element {
        groupId
        observationId
      }
      night {
        site
        date
      }
      subgroupId
    }
  """
