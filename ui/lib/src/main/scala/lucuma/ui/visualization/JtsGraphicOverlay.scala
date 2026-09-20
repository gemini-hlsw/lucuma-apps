// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.jts.JtsShape
import lucuma.core.geom.jts.interpreter.given
import lucuma.react.common.Css
import lucuma.ui.aladin.facade.A
import lucuma.ui.aladin.facade.AladinOverlay
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.OverlayOptions

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/**
 * Creates Aladin GraphicOverlay with JTS geometries converted to native polygons
 */
object JtsGraphicOverlay:

  /**
   * Create a GraphicOverlay from JTS shapes
   *
   * Creates one overlay per shape because Aladin's GraphicOverlay applies styling uniformly to all
   * shapes in the overlay. Aladin footprints have no holes or labels, so interior rings and shape
   * labels are dropped on this path.
   */
  def createOverlays(
    shapes:  NonEmptyList[(Css, ShapeExpression)],
    baseRa:  Double,
    baseDec: Double
  ): List[AladinOverlay] =
    shapes.foldLeft(List.empty[AladinOverlay]): (overlays, shapes) =>
      val (css, shapeExpr) = shapes

      shapeExpr.eval match
        case jts: JtsShape =>
          // Use unified CSS variable-based styling
          val style   = CssCanvasUtils.extractStyle(css)
          val overlay = A.graphicOverlay(
            OverlayOptions(
              color = style.stroke,
              lineWidth = style.strokeWidth
            )
          )

          // Convert JTS geometry to polygon coordinate arrays
          val polygonArrays = JtsToAladinPolygon.toPolygonArrays(jts, baseRa, baseDec)

          val footprints = polygonArrays.toList.map(A.polygon).widen[AladinOverlay.Shapes]

          if footprints.nonEmpty then
            overlay.addFootprints(footprints.toJSArray)
            (overlay :: overlays).reverse
          else overlays

        case _ =>
          overlays
