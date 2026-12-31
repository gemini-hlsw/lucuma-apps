// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import lucuma.schemas.ObservationDB
import lucuma.schemas.decoders.given
import lucuma.schemas.model.TelescopeConfigGenerator
import lucuma.schemas.odb.*

@GraphQLType("TelescopeConfigGenerator")
object TelescopeConfigGeneratorSubquery
    extends GraphQLSubquery.Typed[ObservationDB, Option[TelescopeConfigGenerator]]:
  override val subquery = gql"""
    {
      generatorType
      enumerated {
        values {
          offset $OffsetSubquery
          guiding
          purpose
        }
      }
      random {
        size $AngleSubquery
        center $OffsetSubquery
        seed
        count
        shape
      }
      spiral {
        size $AngleSubquery
        center $OffsetSubquery
        seed
        count
      }
      uniform {
        cornerA $OffsetSubquery
        cornerB $OffsetSubquery
        count
      }
      fixedGrid {
        rows
        columns
        stepP $AngleSubquery
        stepQ $AngleSubquery
        center $OffsetSubquery
        addCenter
        order
      }
    }
  """
