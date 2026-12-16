// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.syntax.all.*
import explore.Icons
import explore.components.ui.ExploreStyles
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.react.common.*
import lucuma.react.fa.LayeredIcon
import lucuma.react.fa.TextLayer

/**
 * A shield with the number of a group's waivers in effect laid over it, with no other text. It
 * renders nothing when there are none.
 */
case class WaiverMarker(count: Int) extends ReactFnProps(WaiverMarker.component)

object WaiverMarker:
  private type Props = WaiverMarker

  private val component = ScalaFnComponent[Props]: props =>
    if props.count > 0 then
      val label =
        if props.count === 1 then "1 waiver in effect" else s"${props.count} waivers in effect"
      LayeredIcon(fixedWidth = true, clazz = ExploreStyles.GroupWaiverMarker)(
        ^.role       := "img",
        ^.aria.label := label,
        Icons.Shield,
        TextLayer(props.count.toString, inverse = false)
      ): VdomNode
    else EmptyVdom
