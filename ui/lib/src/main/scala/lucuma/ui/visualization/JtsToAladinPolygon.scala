// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import lucuma.core.geom.ShapePolygon
import lucuma.ui.aladin.facade.CoordinateTransform

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/**
 * Converts evaluated shapes to Aladin polygon coordinate arrays
 */
object JtsToAladinPolygon:

  /**
   * One array of [ra, dec] vertices per polygon. Only the exterior ring: Aladin footprints have no
   * holes.
   */
  def toPolygonArrays(
    polygons: List[ShapePolygon],
    baseRa:   Double,
    baseDec:  Double
  ): js.Array[js.Array[js.Array[Double]]] =
    polygons
      .map:
        _.exterior.toList
          .map: o =>
            val (ra, dec) = CoordinateTransform.offsetToRaDec(o, baseRa, baseDec)
            js.Array(ra, dec)
          .toJSArray
      .toJSArray
