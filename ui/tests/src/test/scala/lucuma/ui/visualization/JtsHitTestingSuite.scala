// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.data.NonEmptyMap
import lucuma.core.geom.ShapeExpression
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.react.common.Css
import lucuma.ui.aladin.facade.CoordinateTransform

class JtsHitTestingSuite extends munit.FunSuite:

  private val BaseRa  = 180.0
  private val BaseDec = 45.0

  // 1 arcsec, in microarcseconds
  private val ArcSec = 1000000.0

  // The JTS interpreter builds each vertex as Coordinate(-p, q), so a shape placed at JTS
  // x = v needs Offset.P = -v. Both the render path and JtsHitTesting feed JTS x straight
  // into CoordinateTransform as P, so JTS space is what the hit-test coordinates live in.
  private def atJtsPoint(x: Double, y: Double): Offset =
    Offset(
      Offset.P(Angle.fromMicroarcseconds(-x.toLong)),
      Offset.Q(Angle.fromMicroarcseconds(y.toLong))
    )

  /** A square of half-width `half` µas centered on the JTS point (x, y). */
  private def square(x: Double, y: Double, half: Double): ShapeExpression =
    ShapeExpression.Rectangle(atJtsPoint(x - half, y - half), atJtsPoint(x + half, y + half))

  // Two disjoint squares, 5 arcsec either side of the base position. Css ordering puts
  // `first` ahead of `second` in the NonEmptyMap.
  private val FirstCss  = Css("aaa-first")
  private val SecondCss = Css("zzz-second")

  private val shapes: NonEmptyMap[Css, ShapeExpression] =
    NonEmptyMap.of(
      FirstCss  -> square(-5 * ArcSec, -5 * ArcSec, ArcSec),
      SecondCss -> square(5 * ArcSec, 5 * ArcSec, ArcSec)
    )

  /** Resolve a P/Q point to RA/Dec, the way a click on the canvas would arrive. */
  private def hitAt(p: Double, q: Double): Option[Css] =
    val (ra, dec) = CoordinateTransform.offsetToRaDec(p, q, BaseRa, BaseDec)
    JtsHitTesting.findShapeAtPoint(ra, dec, shapes, BaseRa, BaseDec).map(_._1)

  test("finds a shape that is first in the map"):
    assertEquals(hitAt(-5 * ArcSec, -5 * ArcSec), Some(FirstCss))

  // Regression: `collectFirst` with a total pattern stopped at the first entry, so any
  // shape after the first was unreachable and this returned None.
  test("finds a shape that is not first in the map"):
    assertEquals(hitAt(5 * ArcSec, 5 * ArcSec), Some(SecondCss))

  test("returns None when no shape contains the point"):
    assertEquals(hitAt(20 * ArcSec, 20 * ArcSec), None)

  test("containsPoint agrees with findShapeAtPoint"):
    val (ra, dec) = CoordinateTransform.offsetToRaDec(5 * ArcSec, 5 * ArcSec, BaseRa, BaseDec)
    val second    = shapes.lookup(SecondCss).get

    JtsHitTesting.findShapeAtPoint(ra, dec, shapes, BaseRa, BaseDec) match
      case Some((css, jts)) =>
        assertEquals(css, SecondCss)
        assert(JtsHitTesting.containsPoint(ra, dec, jts, BaseRa, BaseDec))
      case None             =>
        fail(s"expected a hit for $second")
