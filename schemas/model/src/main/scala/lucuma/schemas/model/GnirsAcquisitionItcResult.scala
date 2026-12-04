// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.derived.*
import lucuma.core.util.TimeSpan

/**
 * The ITC result for a GNIRS imaging acquisition. The exposure time picks out the acquisition steps
 * the result describes: the keyhole image of a Bright or Very Bright acquisition has a fixed
 * exposure of its own, which the ITC did not compute. Corresponds to `ItcGnirsImaging.acquisition`
 * in the ODB schema.
 */
case class GnirsAcquisitionItcResult(
  exposureTime: TimeSpan,
  values:       ItcResultValues
) derives Eq
