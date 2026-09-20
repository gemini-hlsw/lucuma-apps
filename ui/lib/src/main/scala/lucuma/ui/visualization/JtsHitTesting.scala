// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.jts.JtsShape
import lucuma.core.geom.jts.interpreter.given
import lucuma.react.common.Css
import lucuma.ui.aladin.facade.CoordinateTransform
import org.locationtech.jts.geom.Coordinate
import org.locationtech.jts.geom.GeometryFactory

/**
 * Utilities for hit testing JTS geometries with click/hover events
 */
object JtsHitTesting:

  private val geometryFactory = new GeometryFactory()

  /**
   * Convert RA/Dec coordinates to microarcsecond offsets relative to a base position. Uses the
   * common CoordinateTransform utility for consistency.
   */
  def raDecToOffset(
    clickRa:  Double,
    clickDec: Double,
    baseRa:   Double,
    baseDec:  Double
  ): (Double, Double) =
    CoordinateTransform.raDecToOffset(clickRa, clickDec, baseRa, baseDec)

  /**
   * Find which shape (if any) contains the given point
   *
   * @param ra
   *   Clicked/hovered RA in degrees
   * @param dec
   *   Clicked/hovered Dec in degrees
   * @param shapes
   *   Shapes with their CSS, in drawing order; the first hit wins
   * @param baseRa
   *   Base RA in degrees
   * @param baseDec
   *   Base Dec in degrees
   * @return
   *   Optional tuple of (CSS, JtsShape) for the shape containing the point
   */
  def findShapeAtPoint(
    ra:      Double,
    dec:     Double,
    shapes:  NonEmptyList[(Css, ShapeExpression)],
    baseRa:  Double,
    baseDec: Double
  ): Option[(Css, JtsShape)] =
    // Convert click position to microarcsecond offsets
    val (pOffset, qOffset) = raDecToOffset(ra, dec, baseRa, baseDec)

    // Create JTS point for hit testing
    val clickPoint = geometryFactory.createPoint(new Coordinate(pOffset, qOffset))

    shapes.collectFirstSome: (css, shapeExpr) =>
      shapeExpr.eval match
        case jts: JtsShape if jts.g.contains(clickPoint) => (css, jts).some
        case _                                           => none

  /**
   * Check if a point is contained within a specific shape
   *
   * @param ra
   *   Point RA in degrees
   * @param dec
   *   Point Dec in degrees
   * @param jts
   *   JTS shape to test
   * @param baseRa
   *   Base RA in degrees
   * @param baseDec
   *   Base Dec in degrees
   * @return
   *   True if the point is inside the shape
   */
  def containsPoint(
    ra:      Double,
    dec:     Double,
    jts:     JtsShape,
    baseRa:  Double,
    baseDec: Double
  ): Boolean =
    val (pOffset, qOffset) = raDecToOffset(ra, dec, baseRa, baseDec)
    jts.g.contains(geometryFactory.createPoint(new Coordinate(pOffset, qOffset)))
