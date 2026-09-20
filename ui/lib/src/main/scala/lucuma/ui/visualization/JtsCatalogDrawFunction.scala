// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import lucuma.core.geom.jts.JtsShape
import lucuma.react.common.Css
import lucuma.ui.aladin.facade.AladinSource
import lucuma.ui.aladin.facade.CatalogOptions
import lucuma.ui.aladin.facade.CoordinateTransform
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.JsAladin
import lucuma.ui.aladin.facade.SourceDraw
import lucuma.ui.aladin.facade.canvasJts.*
import org.scalajs.dom
import org.scalajs.dom.CanvasRenderingContext2D

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

// This is not native aladin but more specific for jts
@js.native
trait VizShape extends js.Object:
  val jtsShape: JtsShape        = js.native
  val css: Css                  = js.native
  val baseRa: Double            = js.native
  val baseDec: Double           = js.native
  // Text drawn above the shape, see BasicConfiguration.shapeLabels
  val label: js.UndefOr[String] = js.native

object VizShape:
  def apply(
    jtsShape: JtsShape,
    css:      Css,
    baseRa:   Double,
    baseDec:  Double,
    label:    Option[String] = None
  ): VizShape =
    js.Dynamic
      .literal(
        jtsShape = jtsShape.asInstanceOf[js.Any],
        css = css.asInstanceOf[js.Any],
        baseRa = baseRa,
        baseDec = baseDec,
        label = label.getOrElse(js.undefined)
      )
      .asInstanceOf[VizShape]

/**
 * Draw function for Aladin to render jts geometries
 */
object JtsCatalogDrawFunction:

  // Screen-space label metrics, matching SvgVisualizationOverlay
  private val labelFont      = "11px sans-serif"
  private val labelPaddingPx = 5.0

  /**
   * Creates a catalog draw function that extracts JTS geometry from source data and renders it
   * using canvas drawing operations
   */
  def apply(aladin: JsAladin): CatalogOptions.DrawFunction =
    (source: AladinSource, ctx: CanvasRenderingContext2D, _: SourceDraw) =>
      ctx.save()
      try
        val data                = source.data.asInstanceOf[VizShape]
        val (jts, css, ra, dec) = (data.jtsShape, data.css, data.baseRa, data.baseDec)
        val style               = CssCanvasUtils.extractStyle(css)

        if style.display != "none" then
          ctx.strokeStyle = style.stroke
          ctx.lineWidth = style.strokeWidth
          ctx.globalAlpha = style.alpha
          ctx.setLineDash(style.strokeDasharray.toJSArray)

          jts.drawPolygonToCanvas(ctx, aladin, ra, dec, style)

          data.label.foreach(drawLabel(ctx, aladin, jts, ra, dec, _))
      catch
        case e: Exception =>
          dom.console.error(s"Error drawing JTS shape: ${e.getMessage}")
      ctx.restore()

  /**
   * Draws the label centered above the shape's envelope, in the stroke color with a dark halo so it
   * stays readable over the sky image.
   */
  private def drawLabel(
    ctx:     CanvasRenderingContext2D,
    aladin:  JsAladin,
    jts:     JtsShape,
    baseRa:  Double,
    baseDec: Double,
    label:   String
  ): Unit =
    val env       = jts.g.getEnvelopeInternal
    val (ra, dec) = CoordinateTransform.offsetToRaDec((env.getMinX + env.getMaxX) / 2,
                                                      env.getMaxY,
                                                      baseRa,
                                                      baseDec
    )
    val pix       = aladin.world2pix(ra, dec)
    if pix.length >= 2 then
      ctx.setLineDash(js.Array())
      ctx.globalAlpha = 1.0
      ctx.font = labelFont
      ctx.textAlign = "center"
      ctx.textBaseline = "bottom"
      ctx.shadowColor = "black"
      ctx.shadowBlur = 3
      ctx.fillStyle = ctx.strokeStyle
      ctx.fillText(label, pix(0), pix(1) - labelPaddingPx)
