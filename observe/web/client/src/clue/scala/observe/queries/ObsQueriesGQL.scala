// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.queries

import clue.GraphQLOperation
import clue.annotation.GraphQL
import lucuma.schemas.ObservationDB

object ObsQueriesGQL {

  @GraphQL
  trait ActiveObservationIdsQuery extends GraphQLOperation[ObservationDB] {
    val document = gql"""
      query($$site: Site!, $$date: Date!, $$offsetAfter: ObservationId) {
        observations(
          WHERE: {
            site: { EQ: $$site },
            program: {
              type: { NEQ: SYSTEM },
              AND: [
                { activeStart: { LTE: $$date } },
                { activeEnd: { GTE: $$date } }
              ]
            },
            reference: { IS_NULL: false },
            workflow: {
              workflowState: {
                IN: [READY, ONGOING, COMPLETED]
              }
            }
          },
          OFFSET_AFTER: $$offsetAfter
        ) {
          hasMore
          matches $ObservationSummarySubquery
        }
      }
    """
  }

  @GraphQL
  trait ObservationEditSubscription extends GraphQLOperation[ObservationDB] {
    val document = gql"""
      subscription {
        observationEdit {
          observationId
          value {
            instrument
            workflow { value { state } }
          }
        }
      }
    """
  }

  // The calculated workflow state is only written when a calculation ends (READY or RETRY).
  @GraphQL
  trait ObscalcUpdateSubscription extends GraphQLOperation[ObservationDB]:
    val document = gql"""
      subscription {
        obscalcUpdate(input: { newCalculationState: { IN: [READY, RETRY] } }) {
          observationId
          value {
            instrument
            workflow { value { state } }
          }
        }
      }
    """

  @GraphQL
  trait SingleObservationEditSubscription extends GraphQLOperation[ObservationDB] {
    val document = gql"""
      subscription($$input: ObservationEditInput!) {
        observationEdit(input: $$input) {
          value {
            id
          }
        }
      }
    """
  }

  @GraphQL
  trait DatasetEditSubscription extends GraphQLOperation[ObservationDB]:
    val document = gql"""
      subscription($$obsId: ObservationId!) {
        datasetEdit(input: { observationId: $$obsId }) {
          value { id }
        }
      }
    """

  @GraphQL
  trait InsertSmartGcalMutation extends GraphQLOperation[ObservationDB]:
    val document = gql"""
      mutation($$obsId: ObservationId!, $$smartGcalTypes: [SmartGcalType!]!) {
        insertSmartGcal(input: { observationId: $$obsId, smartGcalTypes: $$smartGcalTypes }) {
          stepIds
        }
      }
    """
}
