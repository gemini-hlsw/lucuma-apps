// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLOperation
import clue.annotation.GraphQL
import explore.model.GlobalPreferences
import queries.schemas.UserPreferencesDB

object UserPreferencesQueriesGQL {

  /**
   * Query to create a user, this is called when the app is started. If the user exists the error is
   * ignored
   */
  @GraphQL
  trait UserInsertMutation extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation insertUser($$id: String) {
        insertLucumaUserOne(
          object: {
            userId: $$id
          },
          onConflict: {
            update_columns: [],
            constraint: lucuma_user_pkey
          }
        ) {
          userId
          }
        }
    """
  }

  /**
   * Read the grid layout for a given section
   */
  @GraphQL
  trait FinderChartTransformationQuery extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      query finderCharById($$attachmentId: String!, $$observationId: String!) {
        exploreFinderChartByPk(attachmentId: $$attachmentId, observationId: $$observationId) {
          flipX
          flipY
          rotate
          scaleX
          scaleY
          inverted
        }
      }
    """
  }

  @GraphQL
  trait FinderChartUpsert extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation finderChartUpsert($$observationId: String!, $$exploreFinderCharts: ExploreFinderChartInsertInput!) {
        insertLucumaObservationOne(
          object: {
            observationId: $$observationId,
            exploreFinderCharts: {
              data: [$$exploreFinderCharts],
              onConflict: {
                constraint: exploreFinderChart_pkey,
                update_columns: [flipX, flipY, rotate, scaleX, scaleY, inverted]
              }
            }
          },
          onConflict: {
            constraint: lucuma_observation_pkey,
            update_columns: [observationId]
          }
        ) {
            observationId
          }
        }
      """
  }

  /**
   * Read the grid layout or a given section
   */
  @GraphQL
  trait UserGridLayoutQuery extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      query tabPositions($$userId: String!){
        lucumaGridLayoutPositions(where: {userId: {_eq: $$userId}}) {
          breakpointName
          section
          height
          width
          x
          y
          tile
        }
      }
    """
  }

  @GraphQL
  trait UserGridLayoutUpdates extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      subscription gridLayoutPositions($$userId: String!) {
        lucumaGridLayoutPositions(where: {userId: {_eq: $$userId}}) {
          breakpointName
          section
          height
          width
          x
          y
          tile
        }
      }
    """
  }

  @GraphQL
  trait UserGridLayoutUpsert extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation insertLayoutPositions($$objects: [LucumaGridLayoutPositionsInsertInput!]! = {}) {
        insertLucumaGridLayoutPositions(objects: $$objects, onConflict: {
          constraint: grid_layout_positions_pkey,
          update_columns: [width, height, x, y]
        }) {
          affected_rows
        }
      }"""
  }

  @GraphQL
  trait UserGridLayoutsDelete extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation deleteLayoutPositions($$userId: String!) {
        deleteLucumaGridLayoutPositions(where : {userId: {_eq: $$userId}}) {
          affected_rows
        }
      }
    """
  }

  @GraphQL
  trait AsterismPreferencesQuery extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
    query asterismPreferences($$userId: String!, $$targetIds: [String!] = []) {
      exploreAsterismPreferences(where: {_and: [{userId: {_eq: $$userId}}, {lucumaAsterisms: {targetId: {_in: $$targetIds}}}]}) {
        id
        brightness
        saturation
        fovRA
        fovDec
        viewOffsetP
        viewOffsetQ
        imageSurvey
        imageSurveyDefault
        lucumaAsterisms {
          targetId
        }
      }
    }
    """
  }

  @GraphQL
  trait AsterismPreferencesUpdates extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
    subscription asterismPreferences($$userId: String!) {
      exploreAsterismPreferences(where: {userId: {_eq: $$userId}}) {
        id
        brightness
        saturation
        fovRA
        fovDec
        viewOffsetP
        viewOffsetQ
        imageSurvey
        imageSurveyDefault
        lucumaAsterisms {
          targetId
        }
      }
    }
    """
  }

  @GraphQL
  trait AsterismUpsert extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation asterismUpsert($$object: ExploreAsterismPreferencesInsertInput!, $$updateColumns: [ExploreAsterismPreferencesUpdateColumn!]!) {
        insertExploreAsterismPreferencesOne(object: $$object, onConflict: {constraint: exploreAsterismPreferences_pkey, update_columns: $$updateColumns}) {
          id
        }
      }"""
  }

  @GraphQL
  trait TargetPreferencesQuery extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      query targetPreferences($$userId: String!, $$targetId: String!) {
        lucumaTargetByPk(userId: $$userId, targetId: $$targetId) {
          userId
          targetId
          lineOfSightMotion
        }
      }
    """
  }

  @GraphQL
  trait TargetPreferencesUpsert extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation targetPreferencesUpsert($$object: LucumaTargetInsertInput!, $$updateColumns: [LucumaTargetUpdateColumn!]!) {
        insertLucumaTargetOne(object: $$object, onConflict: {constraint: lucumaTarget_pkey, update_columns: $$updateColumns}) {
          userId
          targetId
          lineOfSightMotion
        }
      }"""
  }

  @GraphQL
  trait UserPreferencesQuery extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      query userPreferences($$userId: String!) {
        lucumaUserPreferencesByPk(userId: $$userId) {
          aladinMouseScroll
          showCatalog
          fullScreen
          agsOverlay
          scienceOffsets
          acquisitionOffsets
          elevationPlotRange
          elevationPlotTime
          elevationPlotScheduling
          itcChartType
          itcDetailsOpen
          elevationPlotElevationVisible
          elevationPlotParallacticAngleVisible
          elevationPlotSkyBrightnessVisible
          elevationPlotLunarElevationVisible
          wavelengthUnits
          observationTableFilters
          programsTableFilters
          archiveDuplicationTableFilters
          logLevel
          lastOpenPrograms
          exploreGuideButton
          obsTreeWidth
          showObsTree
          spectroscopyModesTableFilters
          imagingModesTableFilters
          theme
        }
      }
    """

    object Data:
      type LucumaUserPreferencesByPk = GlobalPreferences
  }

  @GraphQL
  trait UserPreferencesUpdates extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      subscription userPreferences($$userId: String!) {
        lucumaUserPreferencesByPk(userId: $$userId) {
          aladinMouseScroll
          showCatalog
          fullScreen
          agsOverlay
          scienceOffsets
          acquisitionOffsets
          elevationPlotRange
          elevationPlotTime
          elevationPlotScheduling
          itcChartType
          itcDetailsOpen
          elevationPlotElevationVisible
          elevationPlotParallacticAngleVisible
          elevationPlotSkyBrightnessVisible
          elevationPlotLunarElevationVisible
          wavelengthUnits
          observationTableFilters
          programsTableFilters
          archiveDuplicationTableFilters
          logLevel
          lastOpenPrograms
          exploreGuideButton
          obsTreeWidth
          showObsTree
          spectroscopyModesTableFilters
          imagingModesTableFilters
          theme
        }
      }
    """

    object Data:
      type LucumaUserPreferencesByPk = GlobalPreferences
  }

  @GraphQL
  trait TargetPreferencesUpdates extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      subscription targetPreferences($$userId: String!) {
        lucumaTarget(where: {userId: {_eq: $$userId}}) {
          userId
          targetId
          lineOfSightMotion
        }
      }
    """
  }

  @GraphQL
  trait UserPreferencesAladinUpdate extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
    mutation aladinUserPreferences($$objects: LucumaUserPreferencesInsertInput! = {}, $$update_columns: [LucumaUserPreferencesUpdateColumn!]!) {
      insertLucumaUserPreferencesOne(object: $$objects, onConflict: {constraint: lucuma_user_preferences_pkey, update_columns: $$update_columns}) {
        userId
      }
    }"""
  }

  @GraphQL
  trait UserWavelengthUnitsUpdate extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation userPreferencesUpsert(
        $$userId: String = "",
        $$wavelengthUnits: LucumaWavelengthUnitsEnum,
      ) {
        insertLucumaUserPreferencesOne(
          object: {
            userId: $$userId,
            wavelengthUnits: $$wavelengthUnits
          },
          onConflict: {
            constraint: lucuma_user_preferences_pkey,
            update_columns: [
              wavelengthUnits
            ]
          }
        ) {
          userId
        }
      }
    """
  }

  @GraphQL
  trait UserThemeUpdate extends GraphQLOperation[UserPreferencesDB]:
    val document = gql"""
      mutation userPreferencesUpsert(
        $$userId: String = "",
        $$theme: LucumaThemeEnum,
      ) {
        insertLucumaUserPreferencesOne(
          object: {
            userId: $$userId,
            theme: $$theme
          },
          onConflict: {
            constraint: lucuma_user_preferences_pkey,
            update_columns: [
              theme
            ]
          }
        ) {
          userId
        }
      }
    """

  @GraphQL
  trait UserLogLevelUpdate extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation userPreferencesUpsert(
        $$userId: String = "",
        $$logLevel: String = ""
      ) {
        insertLucumaUserPreferencesOne(
          object: {
            userId: $$userId,
            logLevel: $$logLevel
          },
          onConflict: {
            constraint: lucuma_user_preferences_pkey,
            update_columns: [
              logLevel
            ]
          }
        ) {
          userId
        }
      }
    """
  }

  @GraphQL
  trait UserPreferencesElevPlotUpdate extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation userPreferencesUpsert(
        $$userId: String = "",
        $$elevationPlotRange: ExplorePlotRangeEnum!,
        $$elevationPlotTime: ExplorePlotTimeEnum!,
        $$elevationPlotScheduling: Boolean!
        $$elevationPlotElevationVisible: Boolean!,
        $$elevationPlotParallacticAngleVisible: Boolean!,
        $$elevationPlotSkyBrightnessVisible: Boolean!,
        $$elevationPlotLunarElevationVisible: Boolean!
      ) {
        insertLucumaUserPreferencesOne(
          object: {
            userId: $$userId,
            elevationPlotRange: $$elevationPlotRange,
            elevationPlotTime: $$elevationPlotTime,
            elevationPlotScheduling: $$elevationPlotScheduling,
            elevationPlotElevationVisible: $$elevationPlotElevationVisible,
            elevationPlotParallacticAngleVisible: $$elevationPlotParallacticAngleVisible,
            elevationPlotSkyBrightnessVisible: $$elevationPlotSkyBrightnessVisible,
            elevationPlotLunarElevationVisible: $$elevationPlotLunarElevationVisible
          },
          onConflict: {
            constraint: lucuma_user_preferences_pkey,
            update_columns: [
              elevationPlotRange,
              elevationPlotTime,
              elevationPlotScheduling,
              elevationPlotElevationVisible,
              elevationPlotParallacticAngleVisible,
              elevationPlotSkyBrightnessVisible,
              elevationPlotLunarElevationVisible
            ]
          }
        ) {
          userId
        }
      }
    """
  }

  @GraphQL
  trait UserPreferencesItcPlotUpdate extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation userPreferencesUpsert($$userId: String = "", $$itcChartType: ItcChartTypeEnum!, $$itcDetailsOpen: Boolean!) {
        insertLucumaUserPreferencesOne(
          object: {
            userId: $$userId,
            itcChartType: $$itcChartType
            itcDetailsOpen: $$itcDetailsOpen
          },
          onConflict: {
            constraint: lucuma_user_preferences_pkey,
            update_columns: [
              itcChartType,
              itcDetailsOpen
            ]
          }
        ) {
          userId
        }
      }
    """
  }

  @GraphQL
  trait UserLastOpenProgramsUpdate extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation userLastOpenProgramsUpdate($$userId: String!, $$lastOpenPrograms: jsonb!) {
        updateLucumaUserPreferencesByPk(
          pk_columns: { userId: $$userId },
          _set: { lastOpenPrograms: $$lastOpenPrograms }
        ) {
          userId
        }
      }
    """
  }

  @GraphQL
  trait ObservationPreferencesUpdates extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      subscription observationPreferencesUpdates {
        lucumaObservation {
          observationId
          perferredTargetId
        }
      }
    """
  }

  @GraphQL
  trait ObservationPreferencesUpsert extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation observationPreferencesUpsert($$observationId: String!, $$perferredTargetId: String) {
        insertLucumaObservationOne(
          object: {
            observationId: $$observationId,
            perferredTargetId: $$perferredTargetId
          },
          onConflict: {
            constraint: lucuma_observation_pkey,
            update_columns: [perferredTargetId]
          }
        ) {
          observationId
        }
      }
    """
  }

  @GraphQL
  trait TablePreferencesQuery extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      query($$tableId: LucumaTableIdsEnum!, $$userId: String!) {
        lucumaTablePreferencesByPk(tableId: $$tableId, userId: $$userId) {
          preferences
        }
      }"""
  }

  @GraphQL
  trait TableColumnPreferencesUpsert extends GraphQLOperation[UserPreferencesDB] {
    val document = gql"""
      mutation($$object: LucumaTablePreferencesInsertInput!) {
        insertLucumaTablePreferences(
          objects: [$$object],
          onConflict: {
            constraint: lucumaTablePreferences_pkey,
            update_columns: [preferences]
          }) {
          affected_rows
        }
      }"""
  }
}
