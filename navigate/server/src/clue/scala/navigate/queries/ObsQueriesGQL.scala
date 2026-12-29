// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.queries

import clue.GraphQLOperation
import clue.annotation.GraphQL
import lucuma.schemas.ObservationDB

object ObsQueriesGQL:

  @GraphQL
  trait AddSlewEventMutation extends GraphQLOperation[ObservationDB]:
    val document = gql"""
      mutation($$obsId: ObservationId!, $$stg: SlewStage!, $$clientTime: Timestamp)  {
        addSlewEvent(input: { observationId: $$obsId, slewStage: $$stg, clientTime: $$clientTime } ) {
          event {
            id
          }
        }
      }
      """

  @GraphQL
  trait ActiveNonsiderealTargetsQuery extends GraphQLOperation[ObservationDB] {
    val document = gql"""
      query($$site: Site!, $$startDate: Date!, $$endDate: Date!, $$OFFSET_AFTER: ObservationId) {
        observations(
          OFFSET_AFTER: $$OFFSET_AFTER,
          WHERE: {
            site: { EQ: $$site },
            program: {
              type: { NEQ: SYSTEM },
              AND: [
                { activeStart: { LTE: $$endDate } },
                { activeEnd: { GTE: $$startDate } }
              ]
            },
            reference: { IS_NULL: false },
            workflow: {
              workflowState: {
                IN: [READY, ONGOING, COMPLETED]
              }
            }
          }
        ) {
          matches {
            id
            targetEnvironment {
              firstScienceTarget {
                nonsidereal {
                  des
                  keyType
                  key
                }
              }
              blindOffsetTarget {
                nonsidereal {
                  des
                  keyType
                  key
                }
              }
            }
          }
          hasMore
        }
      }
    """

    object Data {
      object Observations {
        object Matches {
          object TargetEnvironment {
            object FirstScienceTarget {
              type Nonsidereal = navigate.model.OdbNonsidereal
            }
            object BlindOffsetTarget  {
              type Nonsidereal = navigate.model.OdbNonsidereal
            }
          }
        }
      }
    }
  }

  @GraphQL
  trait NonsiderealGuideTargetsQuery extends GraphQLOperation[ObservationDB] {
    val document = gql"""
      query($$obsId: ObservationId!) {
        observation(
          observationId: $$obsId
        ) {
          id
          targetEnvironment {
            guideEnvironment {
              guideTargets {
                nonsidereal {
                  des
                  keyType
                  key
                }
              }
            }
          }
        }
      }
    """
    object Data {
      object Observations {
        object Matches {
          object TargetEnvironment {
            object GuideEnvironment {
              object GuideTargets {
                type Nonsidereal = navigate.model.OdbNonsidereal
              }
            }
          }
        }
      }
    }
  }
