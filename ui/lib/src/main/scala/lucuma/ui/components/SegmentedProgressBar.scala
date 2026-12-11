// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.components

import cats.syntax.all.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.react.common.Css
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps

/**
 * A progress bar split in sections of equal width that fill in order, each with its own label, and
 * optionally one label for the whole bar. It is drawn as a row of PrimeReact progress bars, to look
 * like them.
 *
 * @param sections
 *   the label of each section
 * @param completed
 *   how many sections are complete
 * @param ongoing
 *   how far the section after the complete ones is, from 0 to 1
 * @param label
 *   a label centered on the whole bar, over the sections
 */
case class SegmentedProgressBar(
  sections:  List[String],
  completed: Int,
  ongoing:   Double,
  clazz:     Css = Css.Empty,
  label:     Option[String] = none
) extends ReactFnProps(SegmentedProgressBar)

object SegmentedProgressBar
    extends ReactFnComponent[SegmentedProgressBar](props =>
      def percentage(index: Int): Double =
        if index < props.completed then 100.0
        else if index === props.completed then 100.0 * props.ongoing.max(0.0).min(1.0)
        else 0.0

      <.div(SegmentedProgressBar.Bar |+| props.clazz)(
        props.sections.zipWithIndex
          .map: (label, index) =>
            <.div(
              ^.key := index,
              SegmentedProgressBar.Section
            )(
              <.div(SegmentedProgressBar.Value, ^.width := s"${percentage(index)}%"),
              <.div(SegmentedProgressBar.Label)(<.span(label))
            )
          .toTagMod,
        // A label cut short shows whole in its tooltip.
        props.label.map(label => <.div(SegmentedProgressBar.Label, ^.title := label)(<.span(label)))
      )
    ):
  private val Bar: Css     = Css("lucuma-segmented-progress-bar")
  private val Section: Css = Css("p-progressbar p-component lucuma-segmented-progress-bar-section")
  private val Value: Css   = Css("p-progressbar-value")
  private val Label: Css   = Css("lucuma-segmented-progress-bar-label")
