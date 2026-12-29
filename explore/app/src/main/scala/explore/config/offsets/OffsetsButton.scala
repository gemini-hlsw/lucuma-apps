// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.Eval
import cats.syntax.all.*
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
 * A button that opens a dialog that plots the science and the sky positions together.
 *
 * @param offsets
 *   the positions of the whole pattern, `None` when there are too many to show
 * @param note
 *   a caveat shown under the plot
 * @param segments
 *   the positions of each segment. They are costly, so they are only computed for an open dialog.
 * @param segment
 *   the number of the segment to show instead of the whole pattern
 * @param enabled
 *   whether the segment has positions to show, as its positions are not known yet
 */
final case class OffsetsButton(
  offsets:  Option[SequenceOffsets],
  note:     Option[String],
  segments: Eval[List[Option[SequenceOffsets]]] = Eval.now(Nil),
  segment:  Option[Int] = None,
  enabled:  Boolean = true
) extends ReactFnProps(OffsetsButton):
  val what: String = segment.fold("the offset positions")(n => s"the positions of segment $n")

  val hasOffsets: Boolean = segment.fold(offsets.exists(_.hasOffsets))(_ => enabled)

  def shown: Option[SequenceOffsets] =
    segment.fold(offsets)(n => segments.value.lift(n - 1).flatten)

object OffsetsButton
    extends ReactFnComponent[OffsetsButton](props =>
      for show <- useStateView(false)
      yield
        val tooMany: String =
          s"Too many positions to show, the limit is ${SequenceOffsets.MaxPositions}"

        def plot(shown: SequenceOffsets): VdomNode =
          val counts: String =
            List("Object" -> shown.science, "Sky" -> shown.sky)
              .collect { case (name, ps) if ps.nonEmpty => s"$name (${ps.length})" }
              .mkString(", ")

          // Without segments to tell apart, the colours only separate object from sky.
          val named: List[(String, List[Offset])] =
            if props.segment.isDefined then Nil
            else if props.segments.value.isEmpty then
              List("Object" -> shown.science, "Sky" -> shown.sky)
            else
              props.segments.value.zipWithIndex.map: (s, i) =>
                val purpose = if s.exists(_.sky.nonEmpty) then "Sky" else "Object"
                (s"Segment ${i + 1} ($purpose)", s.foldMap(_.all))

          val legend: List[OffsetGroup] =
            named.zipWithIndex
              .collect { case ((name, ps), i) if ps.nonEmpty => OffsetGroup(i, name, ps) }
              .some
              .filter(_.sizeIs > 1)
              .orEmpty

          <.div(
            <.h4(counts),
            OffsetGridDisplay(shown.visits, id = "explore-imaging-offsets", groups = legend),
            <.div(OffsetGridStyles.Legend)(
              legend.toTagMod(using
                g => <.span(<.span(OffsetGridStyles.group(g.index)), g.name)
              )
            )
          )

        React.Fragment(
          Button(
            onClick = show.set(true),
            icon = Icons.LocationDot,
            disabled = !props.hasOffsets,
            text = props.segment.isDefined,
            severity =
              if props.segment.isDefined then Button.Severity.Secondary
              else Button.Severity.Primary,
            tooltip =
              if props.hasOffsets then s"Show ${props.what}"
              else if props.segment.isEmpty && props.offsets.isEmpty then tooMany
              else "There are no offsets",
            tooltipOptions = TooltipOptions(position = Tooltip.Position.Top, showOnDisabled = true)
          ).mini.compact.withMods(
            testId       := props.segment.fold("explore-imaging-offsets")(_ =>
              "explore-imaging-segment-offsets"
            ),
            ^.aria.label := s"Show ${props.what}"
          ),
          Dialog(
            visible = show.get,
            onHide = show.set(false),
            header = props.segment.fold("Offsets")(n => s"Offsets of segment $n"),
            position = DialogPosition.Top,
            modal = true,
            dismissableMask = true,
            resizable = false
          )(
            // The dialog's content is built even while it is closed.
            if show.get then
              props.shown.fold[VdomNode](<.div(tooMany)): o =>
                <.div(ExploreStyles.SequenceOffsets)(plot(o))
            else EmptyVdom,
            props.note.map[VdomNode](<.div(_))
          )
        )
    )
