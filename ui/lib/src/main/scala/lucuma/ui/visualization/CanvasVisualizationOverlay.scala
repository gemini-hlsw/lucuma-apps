// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.data.NonEmptyList
import cats.syntax.all.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.ShapeInterpreter
import lucuma.core.geom.ShapePolygon
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.react.common.Css
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.ui.aladin.*
import lucuma.ui.aladin.facade.CanvasStyle
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.canvasJts.*
import org.scalajs.dom
import org.scalajs.dom.CanvasRenderingContext2D

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.util.control.NonFatal

/**
 * Shapes drawn and styled together, what one SvgVisualizationOverlay takes.
 */
case class CanvasShapes(
  shapes: List[(Css, List[ShapePolygon])],
  clazz:  Css,
  labels: List[(Css, String)]
)

object CanvasShapes:
  // Only plain polygon data escapes the arena, so a native engine frees the shapes here
  def eval(
    shapes: NonEmptyList[(Css, ShapeExpression)],
    clazz:  Css = Css.Empty,
    labels: List[(Css, String)] = List.empty
  )(using interpreter: ShapeInterpreter): CanvasShapes =
    CanvasShapes(
      interpreter.withArena(shapes.toList.map((css, shape) => (css, shape.eval.polygons))),
      clazz,
      labels
    )

/**
 * Draws targets and instrument shapes on aladin's own canvas. Aladin redraws them on every frame,
 * so they follow pans and zooms without a react render. Styles come from the rules of the SVG
 * overlays.
 */
case class CanvasVisualizationOverlay(
  aladin:  Aladin,
  base:    Option[Coordinates],
  targets: List[SvgTarget],
  shapes:  List[CanvasShapes]
) extends ReactFnProps(CanvasVisualizationOverlay)

object CanvasVisualizationOverlay
    extends ReactFnComponent[CanvasVisualizationOverlay](p =>
      import CanvasVisualization.given

      for
        scene <- useRef(none[CanvasVisualizationOverlay])
        _     <- useEffectWithDeps(p.aladin): aladin =>
                   CallbackTo:
                     val overlay = CanvasVisualization.overlay: ctx =>
                       scene.value.foreach(CanvasVisualization.draw(ctx, _))
                     aladin.view.addOverlay(overlay)
                     Callback:
                       aladin.view.removeOverlay(overlay)
                       aladin.view.requestRedraw()
        _     <- useEffect(scene.set(p.some) *> Callback(p.aladin.view.requestRedraw()))
      yield EmptyVdom
    )

private object CanvasVisualization:
  given Reusability[Aladin] = Reusability.byRef

  private val TargetsParent: Css =
    VisualizationStyles.JtsTargets |+| VisualizationStyles.VisualizationTooltipTarget

  private val FullCircle = 2 * Math.PI

  /**
   * The object aladin's view keeps in its overlay list, it only needs to register and draw itself.
   */
  def overlay(draw: CanvasRenderingContext2D => Unit): js.Object =
    val o = js.Dynamic.literal(
      name = "lucuma-visualization",
      `type` = "overlay",
      isShowing = true,
      overlayItems = js.Array[js.Any]()
    )
    o.setView = (view: js.Dynamic, idx: Int) =>
      view.overlays.push(o)
      view.insertOverlay(o, idx)
      ()
    o.draw = (ctx: CanvasRenderingContext2D) =>
      ctx.save()
      // An exception here would stop aladin's render loop
      try draw(ctx)
      catch case NonFatal(e) => dom.console.error(s"Error drawing visualization: ${e.getMessage}")
      finally ctx.restore()
    o

  def draw(ctx: CanvasRenderingContext2D, p: CanvasVisualizationOverlay): Unit =
    p.targets.foreach(drawTarget(ctx, p.aladin, _))
    p.base.foreach: base =>
      val ra  = base.ra.toAngle.toDoubleDegrees
      val dec = Angle.toSignedDoubleDegrees(base.dec.toAngle)
      p.shapes.foreach(drawShapes(ctx, p.aladin, ra, dec, _))

  private def applyStroke(ctx: CanvasRenderingContext2D, style: CanvasStyle): Unit =
    ctx.globalAlpha = style.alpha
    ctx.strokeStyle = style.stroke
    // canvas ignores a zero width instead of hiding the line
    if style.strokeWidth > 0 then ctx.lineWidth = style.strokeWidth
    else ctx.strokeStyle = "transparent"
    ctx.lineJoin = style.strokeLinejoin
    ctx.setLineDash(style.strokeDasharray.toJSArray)

  private def paint(ctx: CanvasRenderingContext2D, css: Css, tag: String)(path: => Unit): Unit =
    val style = CssCanvasUtils.svgStyle(VisualizationStyles.TargetsSvg, TargetsParent, css, tag)
    if style.display != "none" then
      ctx.beginPath()
      path
      if style.hasFill then
        ctx.globalAlpha = style.alpha * style.fillOpacity
        ctx.fillStyle = style.fill
        ctx.fill()
      applyStroke(ctx, style)
      ctx.stroke()

  private def drawTarget(ctx: CanvasRenderingContext2D, aladin: Aladin, target: SvgTarget): Unit =
    def circle(x: Double, y: Double, radius: Double, css: Css): Unit =
      paint(ctx, css, "circle")(ctx.arc(x, y, radius, 0, FullCircle))

    aladin
      .world2pixel(target.coordinates)
      .foreach: (x, y) =>
        target match
          case SvgTarget.CircleTarget(_, css, radius, _) =>
            circle(x, y, radius, VisualizationStyles.CircleTarget |+| css)

          case SvgTarget.CrosshairTarget(_, css, side, _) =>
            paint(ctx, VisualizationStyles.CrosshairTarget |+| css, "line"):
              ctx.moveTo(x - side, y)
              ctx.lineTo(x + side, y)
              ctx.moveTo(x, y - side)
              ctx.lineTo(x, y + side)

          case SvgTarget.SkyPositionTarget(_, css, side, _) =>
            paint(ctx, VisualizationStyles.SkyPositionTarget |+| css, "polygon"):
              ctx.moveTo(x, y - side)
              ctx.lineTo(x + side, y)
              ctx.lineTo(x, y + side)
              ctx.lineTo(x - side, y)
              ctx.closePath()

          case SvgTarget.ScienceTarget(_, css, selectedCss, side, selected, _) =>
            if selected then circle(x, y, side + 3, selectedCss)
            circle(x, y, side, VisualizationStyles.CrosshairTarget |+| css)

          case SvgTarget.GuideStarCandidateTarget(_, css, radius, _, _) =>
            circle(x, y, radius, VisualizationStyles.GuideStarCandidateTarget |+| css)

          case SvgTarget.GuideStarTarget(_, css, radius, _, _) =>
            circle(
              x,
              y,
              radius,
              VisualizationStyles.GuideStarCandidateTarget |+| VisualizationStyles.GuideStarTarget |+|
                css
            )

          case SvgTarget.OffsetIndicator(_, _, _, _, css, radius, _) =>
            val size = 2 * radius + 3
            paint(ctx, VisualizationStyles.OffsetPosition |+| css, "rect"):
              ctx.rect(x - size / 2, y - size / 2, size, size)

          case SvgTarget.BlindOffsetTarget(_, css, selectedCss, radius, selected, _) =>
            if selected then circle(x, y, radius + 3, selectedCss)
            circle(x, y, radius, VisualizationStyles.BlindOffsetTarget |+| css)

          case SvgTarget.LineTo(_, to, css, _) =>
            aladin
              .world2pixel(to)
              .foreach: (toX, toY) =>
                paint(ctx, VisualizationStyles.ArrowBetweenTargets |+| css, "line"):
                  ctx.moveTo(x, y)
                  ctx.lineTo(toX, toY)

  private def drawShapes(
    ctx:     CanvasRenderingContext2D,
    aladin:  Aladin,
    baseRa:  Double,
    baseDec: Double,
    shapes:  CanvasShapes
  ): Unit =
    val root = VisualizationStyles.VisualizationSvg |+| shapes.clazz
    shapes.shapes.foreach: (css, polygons) =>
      // The elements SvgVisualizationOverlay renders for these polygons
      val parent = if polygons.sizeIs > 1 then css |+| VisualizationStyles.JtsCollection else Css.Empty
      val tag    = if polygons.exists(_.holes.nonEmpty) then "path" else "polygon"
      val style  = CssCanvasUtils.svgStyle(root, parent, css |+| VisualizationStyles.JtsPolygon, tag)

      if style.display != "none" then
        ctx.save()
        applyStroke(ctx, style)
        polygons.drawPolygonToCanvas(ctx, aladin, baseRa, baseDec, style)
        shapes.labels
          .collectFirst { case (`css`, text) => text }
          .foreach(JtsCatalogDrawFunction.drawLabel(ctx, aladin, polygons, baseRa, baseDec, _))
        ctx.restore()
