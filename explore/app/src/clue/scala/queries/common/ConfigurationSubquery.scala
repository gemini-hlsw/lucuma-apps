// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package queries.common

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import clue.annotation.GraphQL
import lucuma.core.model.Configuration
import lucuma.odb.json.configurationrequest.query.given
import lucuma.schemas.ObservationDB
import lucuma.schemas.odb.AngleSubquery
import lucuma.schemas.odb.DecSubquery
import lucuma.schemas.odb.RASubquery

@GraphQL
@GraphQLType("Configuration")
object ConfigurationSubquery extends GraphQLSubquery.Typed[ObservationDB, Configuration]:
  override val subquery = gql"""
    {
      conditions {
        imageQuality
        cloudExtinction
        skyBackground
        waterVapor
      }
      target {
        coordinates {
          ra $RASubquery
          dec $DecSubquery
        }
        region {
          rightAscensionArc {
            type
            start $RASubquery
            end $RASubquery
          }
          declinationArc {
            type
            start $DecSubquery
            end $DecSubquery
          }
        }
      }
      observingMode {
        instrument
        mode
        gmosNorthLongSlit {
          grating
          isNodAndShuffle
        }
        gmosSouthLongSlit {
          grating
          isNodAndShuffle
        }
        gmosNorthMos {
          grating
          isNodAndShuffle
        }
        gmosSouthMos {
          grating
          isNodAndShuffle
        }
        gmosNorthIfu {
          grating
          fpu
        }
        gmosSouthIfu {
          grating
          fpu
        }
        flamingos2Imaging {
          filters
        }
        flamingos2LongSlit {
          disperser
        }
        flamingos2Mos {
          disperser
        }
        ghostIfu {
          resolutionMode
        }
        gmosNorthImaging {
          filters
        }
        gmosSouthImaging {
          filters
        }
        gnirsLongSlit {
          grating
          camera
          prism
        }
        gnirsIfu {
          grating
          fpu
        }
        gnirsImaging {
          camera
          filters
        }
        visitor {
          mode
          radius $AngleSubquery
        }
      }
      altairMode
      schedulingMode
    }
  """
