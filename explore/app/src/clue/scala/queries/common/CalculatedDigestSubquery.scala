// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import explore.model.ObservationDigest
import lucuma.core.model.sequence.SequenceDigest
import lucuma.core.model.sequence.StepDigest
import lucuma.core.util.CalculatedValue
import lucuma.odb.json.sequence.given
import lucuma.schemas.ObservationDB
import lucuma.schemas.decoders.given
import lucuma.schemas.odb.OffsetSubquery
import lucuma.schemas.odb.TimeSpanSubquery

@GraphQL
@GraphQLType("CalculatedExecutionDigest")
object CalculatedDigestSubquery
    extends GraphQLSubquery.Typed[ObservationDB, CalculatedValue[Option[ObservationDigest]]]:
  override val subquery = gql"""
    {
      calculationState
      value {
        estimate {
          setup {
            full $TimeSpanSubquery
            reacquisition $TimeSpanSubquery
          }
          setupCount
          reacquisitionCount
          calibrations {
            existing {
              count
              time {
                program $TimeSpanSubquery
                nonCharged $TimeSpanSubquery
                total $TimeSpanSubquery
              }
            }
            expected {
              count
              time {
                program $TimeSpanSubquery
                nonCharged $TimeSpanSubquery
                total $TimeSpanSubquery
              }
            }
          }
          total {
            program $TimeSpanSubquery
          }
        }
        acquisition $SequenceDigestSubquery
        science $SequenceDigestSubquery
      }
    }
  """

@GraphQL
@GraphQLType("SequenceDigest")
object SequenceDigestSubquery extends GraphQLSubquery.Typed[ObservationDB, SequenceDigest]:
  override val subquery = gql"""
      {
        observeClass
        atomCount
        gcalSets
        timeEstimate {
          program $TimeSpanSubquery
          nonCharged $TimeSpanSubquery
          total $TimeSpanSubquery
        }
        telescopeConfigs {
          offset $OffsetSubquery
          guiding
          purpose
        }
        steps {
          bias $StepDigestSubquery
          dark $StepDigestSubquery
          arc $StepDigestSubquery
          flat $StepDigestSubquery
          science $StepDigestSubquery
        }
        executionState
        stepViolations {
          code
          message
        }
      }
  """

@GraphQL
@GraphQLType("StepDigest")
object StepDigestSubquery extends GraphQLSubquery.Typed[ObservationDB, StepDigest]:
  override val subquery = gql"""
      {
        count
        time {
          program $TimeSpanSubquery
          nonCharged $TimeSpanSubquery
          total $TimeSpanSubquery
        }
      }
  """
