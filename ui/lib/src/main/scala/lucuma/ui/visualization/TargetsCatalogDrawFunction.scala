// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import lucuma.ui.aladin.facade.AladinSource
import lucuma.ui.aladin.facade.CatalogOptions
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.JsAladin
import lucuma.ui.aladin.facade.SourceDraw
import org.scalajs.dom
import org.scalajs.dom.CanvasRenderingContext2D

import scala.scalajs.js

/**
 * Draw function for Aladin to render target visualizations (crosshairs, circles, guide stars,
 * offset indicators, etc.) using canvas drawing operations
 */
object TargetsCatalogDrawFunction:

  /**
   * Creates a catalog draw function that extracts target data from source and renders it using
   * canvas drawing operations
   */
  def apply(aladin: JsAladin): CatalogOptions.DrawFunction =
    (source: AladinSource, ctx: CanvasRenderingContext2D, _: SourceDraw) => {
      ctx.save()
      try {
        val data = source.data.asInstanceOf[TargetVizData]

        // Dispatch to appropriate drawing function based on target type
        data.targetType match
          case "crosshair"          => drawCrosshair(ctx, aladin, data)
          case "circle"             => drawCircle(ctx, aladin, data)
          case "science"            => drawScience(ctx, aladin, data)
          case "offset"             => drawOffsetIndicator(ctx, aladin, data)
          case "guidestar"          => drawGuidestar(ctx, aladin, data)
          case "guidestar-candidate" => drawGuidestarCandidate(ctx, aladin, data)
          case "blind-offset"       => drawBlindOffset(ctx, aladin, data)
          case "line"               => drawLine(ctx, aladin, data)
          case _                    =>
            dom.console.warn(s"Unknown target type: ${data.targetType}")
      } catch {
        case e: Exception =>
          dom.console.error(s"Error drawing target: ${e.getMessage}")
      }
      ctx.restore()
    }

  /**
   * Draws a crosshair (horizontal and vertical lines intersecting at the target position)
   */
  private def drawCrosshair(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val pix = aladin.world2pix(data.ra, data.dec)
    if (pix.length >= 2) {
      val (x, y) = (pix(0), pix(1))
      val side   = data.side.getOrElse(10.0)

      // Apply styling
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)

      // Draw horizontal line
      ctx.beginPath()
      ctx.moveTo(x - side, y)
      ctx.lineTo(x + side, y)
      ctx.stroke()

      // Draw vertical line
      ctx.beginPath()
      ctx.moveTo(x, y - side)
      ctx.lineTo(x, y + side)
      ctx.stroke()
    }
  }

  /**
   * Draws a simple circle at the target position
   */
  private def drawCircle(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val pix = aladin.world2pix(data.ra, data.dec)
    if (pix.length >= 2) {
      val (x, y) = (pix(0), pix(1))
      val radius = data.radius.getOrElse(3.0)

      // Apply styling
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)

      // Draw circle
      ctx.beginPath()
      ctx.arc(x, y, radius, 0, 2 * Math.PI)
      ctx.stroke()
    }
  }

  /**
   * Draws a science target (circle with selection indicator if selected)
   */
  private def drawScience(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val pix = aladin.world2pix(data.ra, data.dec)
    if (pix.length >= 2) {
      val (x, y) = (pix(0), pix(1))
      val radius = data.radius.getOrElse(3.0)

      // Draw selection indicator (larger circle) if selected
      if (data.selected.getOrElse(false)) {
        ctx.strokeStyle = CssCanvasUtils.extractColor(data.selectedCss.get)
        ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.selectedCss.get)
        ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.selectedCss.get)

        ctx.beginPath()
        ctx.arc(x, y, radius + 3, 0, 2 * Math.PI)
        ctx.stroke()
      }

      // Draw main target circle
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)

      // Apply fill if present
      val style = CssCanvasUtils.extractStyle(data.css)
      if (style.fill.nonEmpty && style.fill != "none") {
        ctx.fillStyle = style.fill
        ctx.globalAlpha = style.fillOpacity
      }

      ctx.beginPath()
      ctx.arc(x, y, radius, 0, 2 * Math.PI)
      ctx.stroke()
      if (style.fill.nonEmpty) {
        ctx.fill()
      }
    }
  }

  /**
   * Draws an offset indicator (square with position number)
   */
  private def drawOffsetIndicator(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val pix = aladin.world2pix(data.ra, data.dec)
    if (pix.length >= 2) {
      val (x, y) = (pix(0), pix(1))
      val radius = data.radius.getOrElse(3.0)
      val size   = 2 * radius + 3

      // Apply styling
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)
      ctx.setLineDash(CssCanvasUtils.extractLineDash(data.css))

      // Draw square
      ctx.beginPath()
      ctx.rect(x - size / 2, y - size / 2, size, size)
      ctx.stroke()

      // Draw position number in center (if provided)
      data.pos.foreach { pos =>
        ctx.fillStyle = ctx.strokeStyle
        ctx.font = "10px sans-serif"
        ctx.textAlign = "center"
        ctx.textBaseline = "middle"
        ctx.fillText(pos.toString, x, y)
      }
    }
  }

  /**
   * Draws a guide star (circle)
   */
  private def drawGuidestar(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val pix = aladin.world2pix(data.ra, data.dec)
    if (pix.length >= 2) {
      val (x, y) = (pix(0), pix(1))
      val radius = data.radius.getOrElse(3.0)

      // Apply styling
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)

      // Draw circle
      ctx.beginPath()
      ctx.arc(x, y, radius, 0, 2 * Math.PI)
      ctx.stroke()
    }
  }

  /**
   * Draws a guide star candidate (circle)
   */
  private def drawGuidestarCandidate(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    // Same as guidestar for now
    drawGuidestar(ctx, aladin, data)
  }

  /**
   * Draws a blind offset target (circle with selection indicator if selected)
   */
  private def drawBlindOffset(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val pix = aladin.world2pix(data.ra, data.dec)
    if (pix.length >= 2) {
      val (x, y) = (pix(0), pix(1))
      val radius = data.radius.getOrElse(3.0)

      // Draw selection indicator (larger circle) if selected
      if (data.selected.getOrElse(false)) {
        ctx.strokeStyle = CssCanvasUtils.extractColor(data.selectedCss.get)
        ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.selectedCss.get)
        ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.selectedCss.get)

        ctx.beginPath()
        ctx.arc(x, y, radius + 3, 0, 2 * Math.PI)
        ctx.stroke()
      }

      // Draw main target circle
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)

      // Apply fill if present
      val style = CssCanvasUtils.extractStyle(data.css)
      if (style.fill.nonEmpty && style.fill != "none") {
        ctx.fillStyle = style.fill
        ctx.globalAlpha = style.fillOpacity
      }

      ctx.beginPath()
      ctx.arc(x, y, radius, 0, 2 * Math.PI)
      ctx.stroke()
      if (style.fill.nonEmpty) {
        ctx.fill()
      }
    }
  }

  /**
   * Draws a line between two coordinates (for LineTo targets)
   */
  private def drawLine(
    ctx: CanvasRenderingContext2D,
    aladin: JsAladin,
    data: TargetVizData
  ): Unit = {
    val fromPix = aladin.world2pix(data.ra, data.dec)
    val toPix   = aladin.world2pix(data.toRa.get, data.toDec.get)

    if (fromPix.length >= 2 && toPix.length >= 2) {
      val (x1, y1) = (fromPix(0), fromPix(1))
      val (x2, y2) = (toPix(0), toPix(1))

      // Apply styling
      ctx.strokeStyle = CssCanvasUtils.extractColor(data.css)
      ctx.lineWidth = CssCanvasUtils.extractLineWidth(data.css)
      ctx.globalAlpha = CssCanvasUtils.extractAlpha(data.css)
      ctx.setLineDash(CssCanvasUtils.extractLineDash(data.css))

      // Draw line
      ctx.beginPath()
      ctx.moveTo(x1, y1)
      ctx.lineTo(x2, y2)
      ctx.stroke()
    }
  }
