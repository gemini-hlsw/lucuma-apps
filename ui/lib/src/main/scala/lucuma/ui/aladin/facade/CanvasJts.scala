// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import lucuma.core.geom.jts.JtsShape
import org.locationtech.jts.geom.*
import org.scalajs.dom
import org.scalajs.dom.CanvasFillRule
import org.scalajs.dom.CanvasRenderingContext2D

/**
 * Extension methods to draw JTS geometries to HTML5 Canvas Similar to JtsDemo's toAwt() but for
 * JavaScript Canvas
 */
trait ToCanvasOps:

  extension (jts: JtsShape)
    /**
     * Draw a JTS geometry to Canvas using Aladin's coordinate system. The base RA/Dec (degrees) is
     * the center of the P/Q offset frame the geometry lives in. Each polygon is stroked and, when
     * the style has a fill, filled with the evenodd rule so interior rings stay unfilled, matching
     * the SVG overlay.
     */
    def drawPolygonToCanvas(
      ctx:     CanvasRenderingContext2D,
      aladin:  JsAladin,
      baseRa:  Double,
      baseDec: Double,
      style:   CanvasStyle = CanvasStyle()
    ): Unit =
      jts.g match
        case p: Polygon =>
          drawPolygon(ctx, p, aladin, baseRa, baseDec, style)

        case mp: MultiPolygon =>
          (0 until mp.getNumGeometries).foreach: i =>
            drawPolygon(ctx,
                        mp.getGeometryN(i).asInstanceOf[Polygon],
                        aladin,
                        baseRa,
                        baseDec,
                        style
            )

        case gc: GeometryCollection =>
          (0 until gc.getNumGeometries).foreach: i =>
            gc.getGeometryN(i) match
              case p: Polygon       =>
                drawPolygon(ctx, p, aladin, baseRa, baseDec, style)
              case mp: MultiPolygon =>
                (0 until mp.getNumGeometries).foreach: j =>
                  drawPolygon(ctx,
                              mp.getGeometryN(j).asInstanceOf[Polygon],
                              aladin,
                              baseRa,
                              baseDec,
                              style
                  )
              case _                => // Skip non-polygon geometries for now

        case _ =>
          dom.console.warn(s"CanvasJts: Unsupported geometry type: ${jts.g.getGeometryType}")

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
    baseDec: Double,
    style:   CanvasStyle
  ): Unit =
    ctx.beginPath()

    drawLineString(ctx, polygon.getExteriorRing, aladin, baseRa, baseDec, close = true)

    // Interior rings (holes) become subpaths; evenodd leaves them unfilled
    (0 until polygon.getNumInteriorRing).foreach: i =>
      drawLineString(ctx, polygon.getInteriorRingN(i), aladin, baseRa, baseDec, close = true)

    if style.hasFill then
      ctx.fillStyle = style.fill
      ctx.globalAlpha = style.alpha * style.fillOpacity
      ctx.fill(CanvasFillRule.evenodd)
      ctx.globalAlpha = style.alpha

    ctx.stroke()

  private def drawLineString(
    ctx:        CanvasRenderingContext2D,
    lineString: LineString,
    aladin:     JsAladin,
    baseRa:     Double,
    baseDec:    Double,
    close:      Boolean
  ): Unit =
    val coords = lineString.getCoordinates

    coords.headOption.foreach: first =>
      val (ra0, dec0) = offsetToRaDec(first.x, first.y, baseRa, baseDec)
      val pix0        = aladin.world2pix(ra0, dec0)

      if pix0.length >= 2 then
        ctx.moveTo(pix0(0), pix0(1))

        coords.tail.foreach: coord =>
          val (ra, dec) = offsetToRaDec(coord.x, coord.y, baseRa, baseDec)
          val pix       = aladin.world2pix(ra, dec)

          if pix.length >= 2 then ctx.lineTo(pix(0), pix(1))

        if close then ctx.closePath()

object canvasJts extends ToCanvasOps
