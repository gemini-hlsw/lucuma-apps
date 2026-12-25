// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import cats.data.NonEmptyList
import lucuma.core.geom.ShapePolygon
import lucuma.core.math.Offset
import org.scalajs.dom.CanvasFillRule
import org.scalajs.dom.CanvasRenderingContext2D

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
