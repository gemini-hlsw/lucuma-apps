// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.ShapeInterpreter
import lucuma.react.common.Css
import lucuma.ui.aladin.facade.A
import lucuma.ui.aladin.facade.AladinOverlay
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.OverlayOptions

import scala.scalajs.js.JSConverters.*

/**
 * Creates Aladin GraphicOverlays with shapes converted to native polygons
 */
object JtsGraphicOverlay:

  /**
   * One overlay per non-empty shape, in drawing order, because Aladin's GraphicOverlay applies
   * styling uniformly to all shapes in the overlay. Aladin footprints have no holes or labels, so
   * holes and shape labels are dropped on this path.
   */
  def createOverlays(
    shapes:  NonEmptyList[(Css, ShapeExpression)],
    baseRa:  Double,
    baseDec: Double
  )(using interpreter: ShapeInterpreter): List[AladinOverlay] =
    // Only plain polygon data escapes the arena
    val evald = interpreter.withArena:
      shapes.toList.map((css, shape) => (css, shape.eval.polygons))

    evald.flatMap: (css, polygons) =>
      val footprints =
        JtsToAladinPolygon
          .toPolygonArrays(polygons, baseRa, baseDec)
          .toList
          .map(A.polygon)
          .widen[AladinOverlay.Shapes]

      Option.when(footprints.nonEmpty):
        val style   = CssCanvasUtils.extractStyle(css)
        val overlay =
          A.graphicOverlay(OverlayOptions(color = style.stroke, lineWidth = style.strokeWidth))
        overlay.addFootprints(footprints.toJSArray)
        overlay
