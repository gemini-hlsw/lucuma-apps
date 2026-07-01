// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import lucuma.core.geom.jts.JtsShape
import lucuma.ui.aladin.facade.CoordinateTransform
import org.locationtech.jts.geom.*

import scala.scalajs.js

/**
 * Converts JTS geometries to Aladin polygon coordinate arrays
 */
object JtsToAladinPolygon {

  // Use common coordinate transformation utility
  private def offsetToRaDec(
    microArcSecP: Double,
    microArcSecQ: Double,
    baseRa:       Double,
    baseDec:      Double
  ): (Double, Double) =
    CoordinateTransform.offsetToRaDec(microArcSecP, microArcSecQ, baseRa, baseDec)

  private def coordinateToRaDec(
    coord:   Coordinate,
    baseRa:  Double,
    baseDec: Double
  ): js.Array[Double] = {
    val (ra, dec) = offsetToRaDec(coord.x, coord.y, baseRa, baseDec)
    js.Array(ra, dec)
  }

  private def lineStringToRaDecArray(
    lineString: LineString,
    baseRa:     Double,
    baseDec:    Double
  ): js.Array[js.Array[Double]] = {
    val coords = lineString.getCoordinates
    val result = js.Array[js.Array[Double]]()
    coords.foreach { coord =>
      result.push(coordinateToRaDec(coord, baseRa, baseDec))
    }
    result
  }

  /**
   * Convert JTS Polygon to Aladin polygon coordinate
   */
  private def polygonToRaDecArray(
    polygon: Polygon,
    baseRa:  Double,
    baseDec: Double
  ): js.Array[js.Array[Double]] =
    // Convert exterior ring to RA/Dec coordinates
    lineStringToRaDecArray(polygon.getExteriorRing, baseRa, baseDec)

  /**
   * Convert JTS shape to array of Aladin polygon coordinate arrays
   */
  def toPolygonArrays(
    jts:     JtsShape,
    baseRa:  Double,
    baseDec: Double
  ): js.Array[js.Array[js.Array[Double]]] = {
    val result = js.Array[js.Array[js.Array[Double]]]()

    jts.g match {
      case p: Polygon =>
        result.push(polygonToRaDecArray(p, baseRa, baseDec))

      case mp: MultiPolygon =>
        (0 until mp.getNumGeometries).foreach { i =>
          val geom = mp.getGeometryN(i).asInstanceOf[Polygon]
          result.push(polygonToRaDecArray(geom, baseRa, baseDec))
        }

      case gc: GeometryCollection =>
        (0 until gc.getNumGeometries).foreach { i =>
          val geom = gc.getGeometryN(i)
          geom match {
            case p: Polygon       =>
              result.push(polygonToRaDecArray(p, baseRa, baseDec))
            case mp: MultiPolygon =>
              (0 until mp.getNumGeometries).foreach { j =>
                val poly = mp.getGeometryN(j).asInstanceOf[Polygon]
                result.push(polygonToRaDecArray(poly, baseRa, baseDec))
              }
            case _                => // Skip non-polygon geometries
          }
        }

      case _ =>
      // Unsupported geometry type
    }

    result
  }
}
