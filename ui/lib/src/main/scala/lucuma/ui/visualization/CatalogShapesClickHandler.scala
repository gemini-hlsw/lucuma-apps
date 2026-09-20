// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

// import cats.data.NonEmptyMap
// import cats.syntax.all.*
// import japgolly.scalajs.react.*
// import japgolly.scalajs.react.vdom.svg_<^.*
// import lucuma.core.geom.ShapeExpression
// import lucuma.core.geom.jts.JtsShape
// import lucuma.core.geom.jts.interpreter.given
// import lucuma.core.math.Offset
// import lucuma.react.common.Css
// import lucuma.react.common.ReactFnProps
// import lucuma.ui.aladin.Fov
// import lucuma.ui.syntax.all.given
// import org.locationtech.jts.geom.Geometry
// import org.locationtech.jts.geom.GeometryCollection
// import org.locationtech.jts.geom.Polygon
// import org.locationtech.jts.geom.util.PolygonExtracter
//
// import scala.jdk.CollectionConverters.*
//
object ClickHandler

// Add click and hover handlers for CatalogWithCustomDraw method
// val clickAndHoverHandlers =
//   shapes.map { shapes =>
//     val baseRa  = props.coordinates.ra.toAngle.toDoubleDegrees
//     val baseDec = props.coordinates.dec.toAngle.toSignedDoubleDegrees
//
//     // Click handler
//     val clickHandler = Callback {
//       v.on(
//         "click",
//         js.Any.fromFunction1 { (event: js.Dynamic) =>
//           val ra  = event.ra.asInstanceOf[Double]
//           val dec = event.dec.asInstanceOf[Double]
//
//           val clicked = JtsHitTesting.findShapeAtPoint(ra, dec, shapes, baseRa, baseDec)
//           props.clickedShape.set(clicked.map(_._1)).runNow()
//         }
//       )
//     }
//
//     // Hover handler (using mouse move)
//     val hoverHandler = Callback {
//       v.on(
//         "positionChanged",
//         js.Any.fromFunction1 { (event: js.Dynamic) =>
//           val ra  = event.ra.asInstanceOf[Double]
//           val dec = event.dec.asInstanceOf[Double]
//
//           val hovered = JtsHitTesting.findShapeAtPoint(ra, dec, shapes, baseRa, baseDec)
//           props.hoveredShape.set(hovered.map(_._1)).runNow()
//         }
//       )
//     }
//
//     clickHandler *> hoverHandler
//   }.getOrEmpty
//
