// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.geom.ShapePolygon
import lucuma.core.math.Offset
import org.scalajs.dom.CanvasFillRule
import org.scalajs.dom.CanvasRenderingContext2D

import scala.scalajs.js

/**
 * Extension methods to draw evaluated shapes to an HTML5 Canvas.
 */
trait ToCanvasOps:

  extension (polygons: List[ShapePolygon])
    /**
     * Draw the polygons to Canvas using Aladin's coordinate system. The base RA/Dec (degrees) is
     * the center of the P/Q offset frame the geometry lives in. Each polygon is stroked and, when
     * the style has a fill, filled with the evenodd rule so holes stay unfilled, matching the SVG
     * overlay.
     */
    def drawPolygonToCanvas(
      ctx:     CanvasRenderingContext2D,
      aladin:  JsAladin,
      baseRa:  Double,
      baseDec: Double,
      style:   CanvasStyle = CanvasStyle()
    ): Unit =
      polygons.foreach(drawPolygon(ctx, _, aladin, baseRa, baseDec, style))

  private def drawPolygon(
    ctx:     CanvasRenderingContext2D,
    polygon: ShapePolygon,
    aladin:  JsAladin,
    baseRa:  Double,
    baseDec: Double,
    style:   CanvasStyle
  ): Unit =
    ctx.beginPath()

    // Holes become subpaths; evenodd leaves them unfilled
    (polygon.exterior :: polygon.holes).foreach(drawRing(ctx, _, aladin, baseRa, baseDec))

    if style.hasFill then
      ctx.fillStyle = style.fill
      ctx.globalAlpha = style.alpha * style.fillOpacity
      ctx.fill(CanvasFillRule.evenodd)
      ctx.globalAlpha = style.alpha

    ctx.stroke()

    // Last, it replaces the current path
    style.hatch.foreach(drawHatch(ctx, aladin, baseRa, baseDec, _))

  private val HatchTileArcsec = 15.0

  // Lines clipped to the current path. They are anchored at the base and follow north, so
  // they move, turn and scale with the shape.
  private def drawHatch(
    ctx:     CanvasRenderingContext2D,
    aladin:  JsAladin,
    baseRa:  Double,
    baseDec: Double,
    hatch:   CanvasHatch
  ): Unit =
    def pixel(o: Offset): Option[(Double, Double)] =
      val (ra, dec) = CoordinateTransform.offsetToRaDec(o, baseRa, baseDec)
      aladin.world2pix(ra, dec).toOption.filter(_.length >= 2).map(p => (p(0), p(1)))

    val tileOffset =
      Offset.signedDecimalArcseconds.reverseGet((BigDecimal(0), BigDecimal(HatchTileArcsec)))

    (pixel(Offset.Zero), pixel(tileOffset)).tupled.foreach:
      case ((x, y), (nx, ny)) =>
        val tile = Math.hypot(nx - x, ny - y)
        // Zoomed out the lines merge, the faint fill is enough
        if tile >= 4 then
          val w      = ctx.canvas.width
          val h      = ctx.canvas.height
          val radius = Math.hypot(x - w / 2.0, y - h / 2.0) + Math.hypot(w, h) / 2
          val lines  = Math.ceil(radius / tile).toInt

          ctx.save()
          ctx.clip(CanvasFillRule.evenodd)
          ctx.translate(x, y)
          ctx.rotate(Math.atan2(nx - x, y - ny) + Math.toRadians(hatch.angleDeg))
          ctx.setLineDash(js.Array())
          ctx.lineWidth = hatch.lineWidthArcsec * tile / HatchTileArcsec
          ctx.beginPath()
          (-lines to lines).foreach: k =>
            ctx.moveTo(k * tile, -radius)
            ctx.lineTo(k * tile, radius)
          ctx.stroke()
          ctx.restore()

  private def drawRing(
    ctx:     CanvasRenderingContext2D,
    ring:    NonEmptyList[Offset],
    aladin:  JsAladin,
    baseRa:  Double,
    baseDec: Double
  ): Unit =
    // A vertex aladin cannot project, e.g. on the far hemisphere, is skipped
    val pixels = ring.toList.flatMap: o =>
      val (ra, dec) = CoordinateTransform.offsetToRaDec(o, baseRa, baseDec)
      aladin.world2pix(ra, dec).toOption.filter(_.length >= 2)

    pixels match
      case first :: rest =>
        ctx.moveTo(first(0), first(1))
        rest.foreach(pix => ctx.lineTo(pix(0), pix(1)))
        ctx.closePath()
      case Nil           => ()

object canvasJts extends ToCanvasOps
