// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.odb.json.telescopeConfigSpec.decoder.given
import lucuma.schemas.ObservationDB

@GraphQL
@GraphQLType("TelescopeConfigSpec")
object TelescopeConfigSpecSubquery
    extends GraphQLSubquery.Typed[ObservationDB, TelescopeConfigSpec]:
  override val subquery = gql"""
        {
          offset $OffsetSubquery
          guiding
          explicitPurpose
        }
      """
