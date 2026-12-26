// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.Eq
import cats.data.NonEmptyList
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.ShapeInterpreter
import lucuma.core.geom.ShapePolygon
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.model.Target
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
  aladin:             Aladin,
  base:               Option[Coordinates],
  targets:            List[SvgTarget],
  shapes:             List[CanvasShapes],
  scienceTargetNames: Map[Target.Id, NonEmptyString] = Map.empty
) extends ReactFnProps(CanvasVisualizationOverlay)

object CanvasVisualizationOverlay
    extends ReactFnComponent[CanvasVisualizationOverlay](p =>
      import CanvasVisualization.given

      for
        scene   <- useRef(none[CanvasVisualizationOverlay])
        hovered <- useState(none[CanvasVisualization.Hovered])
        _       <- useEffectWithDeps(p.aladin): aladin =>
                     CallbackTo:
                       val overlay = CanvasVisualization.overlay: ctx =>
                         scene.value.foreach(CanvasVisualization.draw(ctx, _))
                       aladin.view.addOverlay(overlay)

                       // The canvas has no elements to hover, so the target under the mouse is
                       // found here. The state only changes when that target does.
                       val onMove: js.Function1[dom.MouseEvent, Unit]  = e =>
                         val rect = aladin.aladinDiv.getBoundingClientRect()
                         val hit  = scene.value.flatMap(
                           CanvasVisualization.targetAt(_, e.clientX - rect.left, e.clientY - rect.top)
                         )
                         hovered.modState(prev => if prev === hit then prev else hit).runNow()
                       val onLeave: js.Function1[dom.MouseEvent, Unit] =
                         _ => hovered.setState(none).runNow()
                       aladin.aladinDiv.addEventListener("mousemove", onMove)
                       aladin.aladinDiv.addEventListener("mouseleave", onLeave)

                       Callback:
                         aladin.aladinDiv.removeEventListener("mousemove", onMove)
                         aladin.aladinDiv.removeEventListener("mouseleave", onLeave)
                         aladin.view.removeOverlay(overlay)
                         aladin.view.requestRedraw()
        _       <- useEffect(scene.set(p.some) *> Callback(p.aladin.view.requestRedraw()))
      yield hovered.value
        .flatMap(h => CanvasVisualization.tooltip(h.target, p.scienceTargetNames).map((h, _)))
        .map: (h, content) =>
          // The markup of a PrimeReact tooltip, so it looks like the ones of the SVG overlays
          <.div(
            Css("p-tooltip p-component p-tooltip-top") |+| VisualizationStyles.VisualizationTooltip,
            ^.display       := "block",
            ^.position      := "absolute",
            ^.left          := s"${h.x}px",
            ^.top           := s"${h.y - h.radius - 6}px",
            ^.transform     := "translate(-50%, -100%)",
            ^.pointerEvents := "none",
            ^.zIndex        := "50",
            <.div(Css("p-tooltip-text"), content)
          )
    )

private object CanvasVisualization:
  given Reusability[Aladin] = Reusability.byRef

  private val TargetsParent: Css =
    VisualizationStyles.JtsTargets |+| VisualizationStyles.VisualizationTooltipTarget

  private val FullCircle = 2 * Math.PI

  /** The target under the mouse and where its marker is on the canvas. */
  case class Hovered(target: SvgTarget, x: Double, y: Double, radius: Double)

  given Eq[Hovered] = Eq.instance((a, b) => (a.target eq b.target) && a.x == b.x && a.y == b.y)

  /** The topmost visible target with a tooltip whose marker covers the canvas position. */
  def targetAt(p: CanvasVisualizationOverlay, mouseX: Double, mouseY: Double): Option[Hovered] =
    p.targets.reverseIterator
      .flatMap: target =>
        for
          radius    <- renderedRadius(target)
          (x, y)    <- p.aladin.world2pixel(target.coordinates)
          if Math.hypot(mouseX - x, mouseY - y) <= radius
          if tooltip(target, Map.empty).isDefined
          (css, tag) = marker(target)
          if targetStyle(css, tag).display != "none"
        yield Hovered(target, x, y, radius)
      .nextOption()

  def tooltip(target: SvgTarget, names: Map[Target.Id, NonEmptyString]): Option[VdomNode] =
    target match
      case SvgTarget.GuideStarCandidateTarget(analysis = ags)              =>
        (GuideStarTooltip(ags, names): VdomNode).some
      case SvgTarget.GuideStarTarget(analysis = ags)                       =>
        (GuideStarTooltip(ags, names): VdomNode).some
      case SvgTarget.OffsetIndicator(pos = idx, offset = o, oType = oType) =>
        (OffsetSvg.tooltip(oType, idx, o): VdomNode).some
      case SvgTarget.BlindOffsetTarget(title = title)                      =>
        (s"Blind Offset: ${title.getOrElse("<>")}": VdomNode).some
      case SvgTarget.ScienceTarget(title = title)                          => (title.getOrElse("<>"): VdomNode).some
      case SvgTarget.SkyPositionTarget(title = title)                      => (title.getOrElse("<>"): VdomNode).some
      case SvgTarget.CrosshairTarget(title = title)                        => title.map(t => t: VdomNode)
      case SvgTarget.CircleTarget(title = title)                           => title.map(t => t: VdomNode)
      case SvgTarget.LineTo(_, _, _, _)                                    => none

  /** Css and svg tag of the element TargetsOverlay renders as the target's marker. */
  private def marker(target: SvgTarget): (Css, String) =
    target match
      case SvgTarget.CircleTarget(css = css)             => (VisualizationStyles.CircleTarget |+| css, "circle")
      case SvgTarget.CrosshairTarget(css = css)          =>
        (VisualizationStyles.CrosshairTarget |+| css, "line")
      case SvgTarget.SkyPositionTarget(css = css)        =>
        (VisualizationStyles.SkyPositionTarget |+| css, "polygon")
      case SvgTarget.ScienceTarget(css = css)            =>
        (VisualizationStyles.CrosshairTarget |+| css, "circle")
      case SvgTarget.GuideStarCandidateTarget(css = css) =>
        (VisualizationStyles.GuideStarCandidateTarget |+| css, "circle")
      case SvgTarget.GuideStarTarget(css = css)          =>
        (VisualizationStyles.GuideStarCandidateTarget |+| VisualizationStyles.GuideStarTarget |+| css,
         "circle"
        )
      case SvgTarget.OffsetIndicator(css = css)          =>
        (VisualizationStyles.OffsetPosition |+| css, "rect")
      case SvgTarget.BlindOffsetTarget(css = css)        =>
        (VisualizationStyles.BlindOffsetTarget |+| css, "circle")
      case SvgTarget.LineTo(css = css)                   => (VisualizationStyles.ArrowBetweenTargets |+| css, "line")

  private def targetStyle(css: Css, tag: String): CanvasStyle =
    CssCanvasUtils.svgStyle(VisualizationStyles.TargetsSvg, TargetsParent, css, tag)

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
    val style = targetStyle(css, tag)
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

    val (css, tag) = marker(target)

    aladin
      .world2pixel(target.coordinates)
      .foreach: (x, y) =>
        target match
          case SvgTarget.CircleTarget(radius = radius) => circle(x, y, radius, css)

          case SvgTarget.CrosshairTarget(side = side) =>
            paint(ctx, css, tag):
              ctx.moveTo(x - side, y)
              ctx.lineTo(x + side, y)
              ctx.moveTo(x, y - side)
              ctx.lineTo(x, y + side)

          case SvgTarget.SkyPositionTarget(side = side) =>
            paint(ctx, css, tag):
              ctx.moveTo(x, y - side)
              ctx.lineTo(x + side, y)
              ctx.lineTo(x, y + side)
              ctx.lineTo(x - side, y)
              ctx.closePath()

          case SvgTarget.ScienceTarget(_, _, selectedCss, side, selected, _) =>
            if selected then circle(x, y, side + 3, selectedCss)
            circle(x, y, side, css)

          case SvgTarget.GuideStarCandidateTarget(radius = radius) => circle(x, y, radius, css)

          case SvgTarget.GuideStarTarget(radius = radius) => circle(x, y, radius, css)

          case SvgTarget.OffsetIndicator(radius = radius) =>
            val size = 2 * radius + 3
            paint(ctx, css, tag):
              ctx.rect(x - size / 2, y - size / 2, size, size)

          case SvgTarget.BlindOffsetTarget(_, _, selectedCss, radius, selected, _) =>
            if selected then circle(x, y, radius + 3, selectedCss)
            circle(x, y, radius, css)

          case SvgTarget.LineTo(to = to) =>
            aladin
              .world2pixel(to)
              .foreach: (toX, toY) =>
                paint(ctx, css, tag):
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
      val parent =
        if polygons.sizeIs > 1 then css |+| VisualizationStyles.JtsCollection else Css.Empty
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
