// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import eu.timepit.refined.types.numeric.NonNegInt
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.svg_<^.*
import lucuma.core.enums.SequenceType
import lucuma.core.math.Offset
import lucuma.react.common.Css
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.tooltip.*
import lucuma.ui.syntax.all.given

final case class OffsetSvg(
  x:        Double,
  y:        Double,
  radius:   Double,
  pointCss: Css,
  oType:    SequenceType,
  idx:      NonNegInt,
  offset:   Offset
) extends ReactFnProps(OffsetSvg)

object OffsetSvg
    extends ReactFnComponent[OffsetSvg](p =>
      val areaSize = 2 * p.radius + 3

      val tooltip = OffsetSvg.tooltip(p.oType, p.idx, p.offset)

      <.g(VisualizationStyles.VisualizationTooltipTarget)(
        <.rect( // add transparent area for the tooltip, hidden but gets events
          ^.x      := p.x - areaSize / 2,
          ^.width  := areaSize,
          ^.height := areaSize,
          ^.y      := p.y - areaSize / 2,
          ^.fill   := "transparent"
        ),
        <.rect( // mark the offsset pos with a square
          ^.x      := p.x - areaSize / 2,
          ^.width  := areaSize,
          ^.height := areaSize,
          ^.y      := p.y - areaSize / 2,
          p.pointCss
        )
      ).withTooltipOptions(content = tooltip)
    ):
  def tooltip(oType: SequenceType, idx: NonNegInt, offset: Offset): String =
    val (offP, offQ) = Offset.signedDecimalArcseconds.get(offset)
    val prefix       = oType match
      case SequenceType.Science     => "Sci. Offset"
      case SequenceType.Acquisition => "Acq. Offset"

    f"$prefix: ${idx}%s, p=${offP}%.2f, q=${offQ}%.2f"
