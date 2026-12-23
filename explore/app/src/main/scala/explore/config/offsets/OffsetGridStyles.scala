// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import lucuma.react.common.Css

object OffsetGridStyles:
  val GridDisplay: Css  = Css("offset-grid-display")
  val Svg: Css          = Css("offset-grid-svg")
  val Background: Css   = Css("offset-grid-background")
  val GridLines: Css    = Css("offset-grid-lines")
  val Axes: Css         = Css("offset-grid-axes")
  val Labels: Css       = Css("offset-grid-labels")
  val OffsetPoints: Css = Css("offset-grid-points")
  val Arrows: Css       = Css("offset-grid-arrows")
  val Legend: Css       = Css("offset-grid-legend")

  val GroupColors: Int = 6

  /** The colour of a group of points, such as those of one segment. */
  def group(i: Int): Css = Css(s"offset-grid-group-${i % GroupColors}")
