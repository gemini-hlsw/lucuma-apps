// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import lucuma.react.common.Css

import scala.scalajs.js

/**
 * Data wrapper for target visualization in Aladin catalog sources. Contains all information needed
 * to render different target types (crosshairs, circles, guide stars, etc.) using canvas drawing.
 */
@js.native
trait TargetVizData extends js.Object:
  val targetType: String            = js.native // "crosshair", "circle", "science", "offset", etc.
  val ra: Double                    = js.native
  val dec: Double                   = js.native
  val css: Css                      = js.native
  val radius: js.UndefOr[Double]    = js.native // For circles, guide stars, blind offsets
  val side: js.UndefOr[Double]      = js.native // For crosshairs, science targets
  val selected: js.UndefOr[Boolean] = js.native // For science targets, blind offsets
  val selectedCss: js.UndefOr[Css]  = js.native // CSS for selected state
  val pos: js.UndefOr[Int]          = js.native // Position number for offset indicators
  val offsetP: js.UndefOr[Double]   = js.native // Offset P value for display text
  val offsetQ: js.UndefOr[Double]   = js.native // Offset Q value for display text
  val oType: js.UndefOr[String]     = js.native // "science" or "acquisition" for offset indicators
  val toRa: js.UndefOr[Double]      = js.native // Destination RA for LineTo arrows
  val toDec: js.UndefOr[Double]     = js.native // Destination Dec for LineTo arrows
  val title: js.UndefOr[String]     = js.native // Tooltip text (may not work in canvas)
  val pending: js.UndefOr[Boolean]  = js.native // Sky position whose save is in flight

object TargetVizData:
  def crosshair(ra: Double, dec: Double, side: Double, css: Css): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "crosshair",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        side = side
      )
      .asInstanceOf[TargetVizData]

  def circle(ra: Double, dec: Double, radius: Double, css: Css): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "circle",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        radius = radius
      )
      .asInstanceOf[TargetVizData]

  def science(
    ra:          Double,
    dec:         Double,
    side:        Double,
    css:         Css,
    selectedCss: Css,
    selected:    Boolean
  ): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "science",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        side = side,
        selectedCss = selectedCss.asInstanceOf[js.Any],
        selected = selected
      )
      .asInstanceOf[TargetVizData]

  def skyPosition(
    ra:      Double,
    dec:     Double,
    side:    Double,
    css:     Css,
    pending: Boolean
  ): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "sky-position",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        side = side,
        pending = pending
      )
      .asInstanceOf[TargetVizData]

  def offset(
    ra:      Double,
    dec:     Double,
    radius:  Double,
    pos:     Int,
    offsetP: Double,
    offsetQ: Double,
    oType:   String,
    css:     Css
  ): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "offset",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        radius = radius,
        pos = pos,
        offsetP = offsetP,
        offsetQ = offsetQ,
        oType = oType
      )
      .asInstanceOf[TargetVizData]

  def guidestar(ra: Double, dec: Double, radius: Double, css: Css): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "guidestar",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        radius = radius
      )
      .asInstanceOf[TargetVizData]

  def guidestarCandidate(ra: Double, dec: Double, radius: Double, css: Css): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "guidestar-candidate",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        radius = radius
      )
      .asInstanceOf[TargetVizData]

  def blindOffset(
    ra:          Double,
    dec:         Double,
    radius:      Double,
    css:         Css,
    selectedCss: Css,
    selected:    Boolean
  ): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "blind-offset",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        radius = radius,
        selectedCss = selectedCss.asInstanceOf[js.Any],
        selected = selected
      )
      .asInstanceOf[TargetVizData]

  def lineTo(ra: Double, dec: Double, toRa: Double, toDec: Double, css: Css): TargetVizData =
    js.Dynamic
      .literal(
        targetType = "line",
        ra = ra,
        dec = dec,
        css = css.asInstanceOf[js.Any],
        toRa = toRa,
        toDec = toDec
      )
      .asInstanceOf[TargetVizData]
