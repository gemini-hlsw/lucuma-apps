// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLOperation
import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import explore.model.Group
import lucuma.schemas.ObservationDB
import lucuma.schemas.odb.TimeSpanSubquery

object GroupQueriesGQL:

  @GraphQLType("Group")
  object GroupSubQuery extends GraphQLSubquery.Typed[ObservationDB, Group]:
    override val subquery = gql"""
      {
        id
        name
        constraints {
          __typename
          type
          ... on AndGroupConstraints {
            ordered
            minimumInterval $TimeSpanSubquery
            maximumInterval $TimeSpanSubquery
            strictIntervals
            sameNight
            minimumObservationsPerNight
            maximumObservationsPerNight
          }
          ... on OrGroupConstraints {
            minimumRequired
          }
        }
        system
        calibrationRoles
        timeEstimateRange $CalculatedProgramTimeRangeSubquery
        progress $CalculatedGroupProgressSubquery
        standing $CalculatedGroupStandingSubquery
        waivers(includeRevoked: true) $GroupConstraintWaiverSubquery
        parentId
        parentIndex
      }
    """

  @GraphQL
  trait UpdateGroupsMutation extends GraphQLOperation[ObservationDB]:
    override val document = gql"""
      mutation($$input: UpdateGroupsInput!) {
        updateGroups(input: $$input) {
          groups { id }
        }
      }
    """

  @GraphQL
  trait WaiveGroupConstraintMutation extends GraphQLOperation[ObservationDB]:
    override val document = gql"""
      mutation($$input: WaiveGroupConstraintInput!) {
        waiveGroupConstraint(input: $$input) {
          waiver { id }
        }
      }
    """

  @GraphQL
  trait RevokeGroupConstraintWaiverMutation extends GraphQLOperation[ObservationDB]:
    override val document = gql"""
      mutation($$input: RevokeGroupConstraintWaiverInput!) {
        revokeGroupConstraintWaiver(input: $$input) {
          waiver { id }
        }
      }
    """

  @GraphQL
  trait CreateGroupMutation extends GraphQLOperation[ObservationDB]:
    override val document = gql"""
      mutation($$input: CreateGroupInput!) {
        createGroup(input: $$input) {
          group $GroupSubQuery
        }
      }"""

  @GraphQL
  trait CloneGroupMutation extends GraphQLOperation[ObservationDB]:
    // The contents come under an alias because the same field can't be selected twice in a typed way
    val document = gql"""
      mutation($$input: CloneGroupInput!) {
        cloneGroup(input: $$input) {
          newGroup $GroupSubQuery
          contents:newGroup {
            allElements {
              group $GroupSubQuery
              observation $ObservationSubquery
            }
          }
        }
      }"""
