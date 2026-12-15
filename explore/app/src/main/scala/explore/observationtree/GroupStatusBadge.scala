// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.syntax.all.*
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.GroupProgressDisplay.*
import explore.model.display.given
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.GroupStatus
import lucuma.core.model.group.GroupProgress
import lucuma.core.syntax.display.*
import lucuma.react.common.*
import lucuma.react.fa.FontAwesomeIcon

/**
 * A group's progress status, as an icon and a label, followed by its count of complete out of
 * required elements when `showCount` is set and the group has one. It has no tooltip: callers add
 * their own, and may use the progress's `explanation`.
 */
case class GroupStatusBadge(
  progress:  GroupProgress,
  showCount: Boolean = true
) extends ReactFnProps(GroupStatusBadge.component)

object GroupStatusBadge:
  private type Props = GroupStatusBadge

  private def style(status: GroupStatus): (FontAwesomeIcon, Css) =
    status match
      case GroupStatus.Empty         => (Icons.Circle, ExploreStyles.GroupStatusEmpty)
      case GroupStatus.Pending       => (Icons.HourglassClock, ExploreStyles.GroupStatusPending)
      case GroupStatus.Ongoing       =>
        (Icons.CircleHalfStrokeSolid, ExploreStyles.GroupStatusOngoing)
      case GroupStatus.Complete      => (Icons.CircleCheck, ExploreStyles.GroupStatusComplete)
      case GroupStatus.Unschedulable => (Icons.Ban, ExploreStyles.GroupStatusUnschedulable)

  private val component = ScalaFnComponent[Props]: props =>
    val status        = props.progress.status
    val (icon, clazz) = style(status)

    <.span(ExploreStyles.GroupStatusBadge |+| clazz)(
      icon,
      status.shortName,
      props.progress.count
        .filter(_ => props.showCount)
        .map(c => <.span(ExploreStyles.GroupStatusBadgeCount, c))
    )
