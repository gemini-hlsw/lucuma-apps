// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import lucuma.core.geom.jts.JtsShape
import org.locationtech.jts.geom.*
import org.scalajs.dom
import org.scalajs.dom.CanvasRenderingContext2D

/**
 * Extension methods to draw JTS geometries to HTML5 Canvas Similar to JtsDemo's toAwt() but for
 * JavaScript Canvas
 */
trait ToCanvasOps {

  extension (jts: JtsShape)
    /**
     * Draw a JTS Polygon to Canvas using Aladin's coordinate system
     *
     * @param ctx
     *   Canvas rendering context
     * @param aladin
     *   Aladin instance for world2pix coordinate conversion
     * @param baseRa
     *   Base RA in degrees (center of coordinate system)
     * @param baseDec
     *   Base Dec in degrees (center of coordinate system)
     */
    def drawPolygonToCanvas(
      ctx:     CanvasRenderingContext2D,
      aladin:  JsAladin,
      baseRa:  Double,
      baseDec: Double
    ): Unit =
      jts.g match {
        case p: Polygon =>
          drawPolygon(ctx, p, aladin, baseRa, baseDec)

        case mp: MultiPolygon =>
          (0 until mp.getNumGeometries).foreach { i =>
            val geom = mp.getGeometryN(i).asInstanceOf[Polygon]
            drawPolygon(ctx, geom, aladin, baseRa, baseDec)
          }

        case gc: GeometryCollection =>
          (0 until gc.getNumGeometries).foreach { i =>
            val geom = gc.getGeometryN(i)
            geom match {
              case p: Polygon       => drawPolygon(ctx, p, aladin, baseRa, baseDec)
              case mp: MultiPolygon =>
                (0 until mp.getNumGeometries).foreach { j =>
                  val poly = mp.getGeometryN(j).asInstanceOf[Polygon]
                  drawPolygon(ctx, poly, aladin, baseRa, baseDec)
                }
              case _                => // Skip non-polygon geometries for now
            }
          }

        case _ =>
          dom.console.warn(s"CanvasJts: Unsupported geometry type: ${jts.g.getGeometryType}")
      }

  // Use common coordinate transformation utility
  private def offsetToRaDec(
    microArcSecP: Double,
    microArcSecQ: Double,
    baseRa:       Double,
    baseDec:      Double
  ): (Double, Double) =
    CoordinateTransform.offsetToRaDec(microArcSecP, microArcSecQ, baseRa, baseDec)

  private def drawPolygon(
    ctx:     CanvasRenderingContext2D,
    polygon: Polygon,
    aladin:  JsAladin,
    baseRa:  Double,
    baseDec: Double
  ): Unit = {
    ctx.beginPath()

    // Draw exterior ring
    drawLineString(ctx, polygon.getExteriorRing, aladin, baseRa, baseDec, close = true)

    // Draw interior rings (holes)
    (0 until polygon.getNumInteriorRing).foreach { i =>
      drawLineString(ctx, polygon.getInteriorRingN(i), aladin, baseRa, baseDec, close = true)
    }

    ctx.stroke()
  }

  private def drawLineString(
    ctx:        CanvasRenderingContext2D,
    lineString: LineString,
    aladin:     JsAladin,
    baseRa:     Double,
    baseDec:    Double,
    close:      Boolean
  ): Unit = {
    val coords = lineString.getCoordinates

    if (coords.isEmpty) return

    // First coordinate
    val first       = coords.head
    val (ra0, dec0) = offsetToRaDec(first.x, first.y, baseRa, baseDec)
    val pix0        = aladin.world2pix(ra0, dec0)

    if (pix0.length >= 2) {
      ctx.moveTo(pix0(0), pix0(1))

      // Remaining coordinates
      coords.tail.foreach { coord =>
        val (ra, dec) = offsetToRaDec(coord.x, coord.y, baseRa, baseDec)
        val pix       = aladin.world2pix(ra, dec)

        if (pix.length >= 2) {
          ctx.lineTo(pix(0), pix(1))
        }
      }

      if (close) {
        ctx.closePath()
      }
    }
  }
}

object canvasJts extends ToCanvasOps
