// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.schemas

import clue.annotation.GraphQLSchema
import io.circe.Decoder
import io.circe.Encoder
import io.circe.Json
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.core.util.Enumerated
import lucuma.core.util.time.format.IsoUTCFormatter
import lucuma.react.table.SortDirection

import java.time.ZonedDateTime

@GraphQLSchema
trait UserPreferencesDB:
  given Decoder[ZonedDateTime] =
    Decoder.decodeZonedDateTimeWithFormatter(IsoUTCFormatter)

  given Encoder[ZonedDateTime] =
    Encoder.encodeZonedDateTimeWithFormatter(IsoUTCFormatter)

  type Timestamptz = java.time.ZonedDateTime
  type Timestamp   = java.time.ZonedDateTime

  given Enumerated[SortDirection] =
    Enumerated.from(SortDirection.Ascending, SortDirection.Descending).withTag {
      case SortDirection.Ascending  => "ASC"
      case SortDirection.Descending => "DESC"
    }

  object Scalars:
    type UserId        = User.Id
    type TargetId      = Target.Id
    type ResizableArea = String
    type Bigint        = Long
    type Jsonb         = Json

  object Enums:
    type ItcChartTypeEnum             = lucuma.itc.GraphType
    type LucumaTableIdsEnum           = explore.model.enums.TableId
    type LucumaSortDirectionEnum      = SortDirection
    type LucumaGridLayoutIdEnum       = explore.model.enums.GridLayoutSection
    type LucumaGridBreakpointNameEnum = explore.model.enums.GridBreakpointName
    type ExplorePlotRangeEnum         = explore.model.enums.PlotRange
    type ExplorePlotTimeEnum          = explore.model.enums.TimeDisplay
    type LucumaWavelengthUnitsEnum    = explore.model.enums.WavelengthUnits
    type LucumaThemeEnum              = lucuma.ui.enums.Theme
    type LucumaLineOfSightMotionEnum  = explore.model.enums.LineOfSightMotion
    type ExploreImageSurveyEnum       = lucuma.ui.aladin.ImageSurvey
