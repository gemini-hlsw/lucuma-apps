// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import crystal.react.hooks.*
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.utils.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.math.Offset
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Dialog
import lucuma.react.primereact.DialogPosition
import lucuma.react.primereact.Tooltip
import lucuma.react.primereact.TooltipOptions
import lucuma.ui.primereact.*

/**
 * A button that opens a dialog with the science and the sky positions.
 *
 * @param offsets
 *   `None` when there are too many to show
 * @param note
 *   a caveat shown under the plots
 */
final case class OffsetsButton(offsets: Option[SequenceOffsets], note: Option[String])
    extends ReactFnProps(OffsetsButton)

object OffsetsButton
    extends ReactFnComponent[OffsetsButton](props =>
      for show <- useStateView(false)
      yield
        def panel(name: String, positions: List[Offset]): Option[VdomNode] =
          Option.when(positions.nonEmpty):
            <.div(
              <.h4(s"$name (${positions.length})"),
              OffsetGridDisplay(positions, id = s"explore-imaging-offsets-${name.toLowerCase}")
            )

        React.Fragment(
          Button(
            onClick = show.set(true),
            icon = Icons.LocationDot,
            disabled = !props.offsets.exists(_.hasOffsets),
            tooltip = props.offsets.fold(
              s"Too many positions to show, the limit is ${SequenceOffsets.MaxPositions}"
            )(o => if o.hasOffsets then "Show the offset positions" else "There are no offsets"),
            tooltipOptions = TooltipOptions(position = Tooltip.Position.Top, showOnDisabled = true)
          ).mini.compact.withMods(
            testId       := "explore-imaging-offsets",
            ^.aria.label := "Show the offset positions"
          ),
          Dialog(
            visible = show.get,
            onHide = show.set(false),
            header = "Offsets",
            position = DialogPosition.Top,
            modal = true,
            resizable = false
          )(
            <.div(ExploreStyles.SequenceOffsets)(
              props.offsets.flatMap(o => panel("Science", o.science)),
              props.offsets.flatMap(o => panel("Sky", o.sky))
            ),
            props.note.map[VdomNode](<.div(_))
          )
        )
    )
