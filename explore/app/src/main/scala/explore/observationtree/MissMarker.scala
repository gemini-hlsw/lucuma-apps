// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.GroupProgressDisplay.missesText
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.react.common.*

/**
 * A muted clock with the number of a group's misses that its settings let pass and that aren't
 * acknowledged, shown after the waiver marker. It renders nothing when there are none.
 */
case class MissMarker(count: Int) extends ReactFnProps(MissMarker.component)

object MissMarker:
  private type Props = MissMarker

  private val component = ScalaFnComponent[Props]: props =>
    if props.count > 0 then
      <.span(
        ExploreStyles.GroupMissMarker,
        ^.role       := "img",
        ^.aria.label := missesText(props.count)
      )(Icons.Clock, props.count.toString): VdomNode
    else EmptyVdom
