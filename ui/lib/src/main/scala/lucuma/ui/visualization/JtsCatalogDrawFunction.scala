// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.ShapeInterpreter
import lucuma.core.geom.ShapePolygon
import lucuma.core.math.Angle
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

// This is not native aladin, it is the data of a catalog source drawn by JtsCatalogDrawFunction
@js.native
trait VizShape extends js.Object:
  val polygons: List[ShapePolygon] = js.native
  val css: Css                     = js.native
  val baseRa: Double               = js.native
  val baseDec: Double              = js.native
  // Text drawn above the shape, see BasicConfiguration.shapeLabels
  val label: js.UndefOr[String]    = js.native

object VizShape:
  def apply(
    polygons: List[ShapePolygon],
    css:      Css,
    baseRa:   Double,
    baseDec:  Double,
    label:    Option[String] = None
  ): VizShape =
    js.Dynamic
      .literal(
        polygons = polygons.asInstanceOf[js.Any],
        css = css.asInstanceOf[js.Any],
        baseRa = baseRa,
        baseDec = baseDec,
        label = label.getOrElse(js.undefined)
      )
      .asInstanceOf[VizShape]

  /**
   * Evaluates the shapes SvgVisualizationOverlay takes into catalog source data. Only plain polygon
   * data escapes the arena, so a native engine frees the shapes here.
   */
  def fromShapes(
    shapes:  NonEmptyList[(Css, ShapeExpression)],
    baseRa:  Double,
    baseDec: Double,
    labels:  List[(Css, String)] = List.empty
  )(using interpreter: ShapeInterpreter): List[VizShape] =
    interpreter.withArena:
      shapes.toList.map: (css, shape) =>
        VizShape(
          shape.eval.polygons,
          css,
          baseRa,
          baseDec,
          labels.collectFirst { case (`css`, text) => text }
        )

/**
 * Draw function for Aladin to render instrument shapes
 */
object JtsCatalogDrawFunction:

  // Screen-space label metrics, matching SvgVisualizationOverlay
  private val labelFont      = "11px sans-serif"
  private val labelPaddingPx = 5.0

  /**
   * Creates a catalog draw function that takes the polygons from the source data and renders them
   * using canvas drawing operations
   */
  def apply(aladin: JsAladin): CatalogOptions.DrawFunction =
    (source: AladinSource, ctx: CanvasRenderingContext2D, _: SourceDraw) =>
      ctx.save()
      try
        val data                     = source.data.asInstanceOf[VizShape]
        val (polygons, css, ra, dec) = (data.polygons, data.css, data.baseRa, data.baseDec)
        val style                    = CssCanvasUtils.extractStyle(css)

        if style.display != "none" then
          ctx.strokeStyle = style.stroke
          ctx.lineWidth = style.strokeWidth
          ctx.globalAlpha = style.alpha
          ctx.setLineDash(style.strokeDasharray.toJSArray)

          polygons.drawPolygonToCanvas(ctx, aladin, ra, dec, style)

          data.label.foreach(drawLabel(ctx, aladin, polygons, ra, dec, _))
      catch
        case e: Exception =>
          dom.console.error(s"Error drawing shape: ${e.getMessage}")
      ctx.restore()

  /**
   * Draws the label centered above the shape's envelope, in the stroke color with a dark halo so it
   * stays readable over the sky image.
   */
  private[visualization] def drawLabel(
    ctx:      CanvasRenderingContext2D,
    aladin:   JsAladin,
    polygons: List[ShapePolygon],
    baseRa:   Double,
    baseDec:  Double,
    label:    String
  ): Unit =
    val vertices = polygons.flatMap(_.exterior.toList)
    val ps       = vertices.map(o => Angle.signedMicroarcseconds.get(o.p.toAngle).toDouble)
    val qs       = vertices.map(o => Angle.signedMicroarcseconds.get(o.q.toAngle).toDouble)

    (ps.minimumOption, ps.maximumOption, qs.maximumOption)
      .mapN: (minP, maxP, maxQ) =>
        // p is flipped, as in the geometry engines
        CoordinateTransform.offsetToRaDec(-(minP + maxP) / 2, maxQ, baseRa, baseDec)
      .flatMap((ra, dec) => aladin.world2pix(ra, dec).toOption.filter(_.length >= 2))
      .foreach: pix =>
        ctx.setLineDash(js.Array())
        ctx.globalAlpha = 1.0
        ctx.font = labelFont
        ctx.textAlign = "center"
        ctx.textBaseline = "bottom"
        ctx.shadowColor = "black"
        ctx.shadowBlur = 3
        ctx.fillStyle = ctx.strokeStyle
        ctx.fillText(label, pix(0), pix(1) - labelPaddingPx)
