// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.schemas.ObservationDB
import lucuma.schemas.decoders.given
import lucuma.schemas.model.ExecutionVisits

@GraphQL
@GraphQLType("Execution")
object ExecutionVisitsSubquery
    extends GraphQLSubquery.Typed[ObservationDB, Option[ExecutionVisits]]:
  type VariableDefs = "($visitIdOffset: VisitId)"

  override val subquery = gql"""
    {
      visits(OFFSET_AT: $$visitIdOffset) {
        matches {
          id
          instrument
          effectiveTime
          interval $TimestampIntervalSubquery
          atomRecords {
            matches {
              id
              description
              executionState
              interval $TimestampIntervalSubquery
              sequenceType
              steps {
                matches {
                  id
                  executionState
                  interval $TimestampIntervalSubquery
                  stepConfig {
                    stepType
                    __typename
                    ... on Gcal {
                      continuum
                      arcs
                      filter
                      diffuser
                      shutter
                    }
                  }
                  telescopeConfig {
                    offset $OffsetSubquery
                    guiding
                  }
                  observeClass
                  qaState
                  datasets {
                    matches {
                      id
                      index
                      filename
                      qaState
                      comment
                      interval $TimestampIntervalSubquery
                      isWritten
                    }
                  }
                  gmosNorth $GmosNorthDynamicConfigSubquery
                  gmosSouth $GmosSouthDynamicConfigSubquery
                  flamingos2 $Flamingos2DynamicConfigSubquery
                  igrins2 $Igrins2DynamicConfigSubquery
                  ghost $GhostDynamicConfigSubquery
                  gnirs $GnirsDynamicConfigSubquery
                }
              }
            }
          }
        }
      }
    }
  """

  // At some point we hope to support properly having fragments in subQueries, but currently these
  // fragments need to be redeclared where this subquery is used...
  val Fragments = s"""
    fragment nodAndShuffleFields on GmosNodAndShuffle {
      telescopeConfigA $TelescopeConfigSubquery
      telescopeConfigB $TelescopeConfigSubquery
      useElectronicOffsetting
      shuffleOffset
      shuffleCycles
    }
  """
