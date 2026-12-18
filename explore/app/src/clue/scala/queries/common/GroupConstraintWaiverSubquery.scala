// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.odb.json.groupprogress.given
import lucuma.schemas.ObservationDB

// Selects every field the odb decoder (lucuma.odb.json.groupprogress) reads.
@GraphQL
@GraphQLType("GroupConstraintWaiver")
object GroupConstraintWaiverSubquery
    extends GraphQLSubquery.Typed[ObservationDB, GroupConstraintWaiver]:
  override val subquery = gql"""
    {
      id
      groupId
      violation $GroupConstraintViolationSubquery
      granted {
        by
        at
        reason
      }
      revoked {
        by
        at
        reason
      }
    }
  """
