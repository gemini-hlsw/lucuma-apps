// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import lucuma.core.geom.jts.JtsShape
import lucuma.react.common.Css
import lucuma.ui.aladin.facade.AladinSource
import lucuma.ui.aladin.facade.CatalogOptions
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.JsAladin
import lucuma.ui.aladin.facade.SourceDraw
import lucuma.ui.aladin.facade.canvasJts.*
import org.scalajs.dom
import org.scalajs.dom.CanvasRenderingContext2D

import scala.scalajs.js

// This is not native aladin but more specific for jts
@js.native
trait VizShape extends js.Object:
  val jtsShape: JtsShape = js.native
  val css: Css           = js.native
  val baseRa: Double     = js.native
  val baseDec: Double    = js.native

object VizShape:
  def apply(jtsShape: JtsShape, css: Css, baseRa: Double, baseDec: Double): VizShape =
    js.Dynamic
      .literal(
        jtsShape = jtsShape.asInstanceOf[js.Any],
        css = css.asInstanceOf[js.Any],
        baseRa = baseRa,
        baseDec = baseDec
      )
      .asInstanceOf[VizShape]

/**
 * Draw function for Aladin to render jts geometries
 */
object JtsCatalogDrawFunction:

  /**
   * Creates a catalog draw function that extracts JTS geometry from source data and renders it
   * using canvas drawing operations
   */
  def apply(aladin: JsAladin): CatalogOptions.DrawFunction =
    (source: AladinSource, ctx: CanvasRenderingContext2D, _: SourceDraw) => {
      ctx.save()
      try {
        val data                = source.data.asInstanceOf[VizShape]
        val (jts, css, ra, dec) = (data.jtsShape, data.css, data.baseRa, data.baseDec)

        // Apply styling from CSS
        val facadeCtx = ctx
        facadeCtx.strokeStyle = CssCanvasUtils.extractColor(css)
        facadeCtx.lineWidth = CssCanvasUtils.extractLineWidth(css)
        facadeCtx.globalAlpha = CssCanvasUtils.extractAlpha(css)
        facadeCtx.setLineDash(CssCanvasUtils.extractLineDash(css))

        // Draw the JTS geometry
        jts.drawPolygonToCanvas(facadeCtx, aladin, ra, dec)
      } catch {
        case e: Exception =>
          dom.console.error(s"Error drawing JTS shape: ${e.getMessage}")
      }
      ctx.restore()
    }
