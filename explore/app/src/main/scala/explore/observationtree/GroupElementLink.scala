// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.syntax.all.*
import crystal.react.hooks.*
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.Focused
import explore.model.Group
import explore.model.GroupList
import explore.model.Observation
import explore.model.ObservationList
import explore.model.enums.AppTab
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.Program
import lucuma.react.common.*
import lucuma.ui.utils.linkOverride

/**
 * An element of a group (a subgroup or an observation), as a link that selects it in the tree. An
 * observation is shown by its reference and title, a subgroup by its name. An element no longer in
 * the program is shown by its id, without a link.
 */
case class GroupElementLink(
  programId:    Program.Id,
  element:      Either[Group.Id, Observation.Id],
  observations: ObservationList,
  groups:       GroupList
) extends ReactFnProps(GroupElementLink.component)

object GroupElementLink:
  private type Props = GroupElementLink

  private def observationLabel(obs: Observation): String =
    s"${obs.reference.fold(obs.id.show)(_.label)} ${obs.title}"

  /** The element's name, as the link shows it. */
  def label(
    element:      Either[Group.Id, Observation.Id],
    observations: ObservationList,
    groups:       GroupList
  ): String =
    element.fold(
      gid => groups.get(gid).fold(gid.show)(groupLabel),
      oid => observations.get(oid).fold(oid.show)(observationLabel)
    )

  private val component = ScalaFnComponent[Props]: props =>
    for ctx <- useGivenContext(AppContext)
    yield
      def link(label: String, focused: Focused): VdomNode =
        val location = (AppTab.Observations, props.programId, focused).some
        <.a(
          ExploreStyles.GroupElementLink,
          ^.href := ctx.router.pageUrl(location),
          ^.onClick ==> linkOverride(ctx.router.pushPage(location))
        )(label)

      props.element match
        case Left(groupId) =>
          props.groups
            .get(groupId)
            .fold[VdomNode](groupId.show)(g => link(groupLabel(g), Focused.group(groupId)))
        case Right(obsId)  =>
          props.observations
            .get(obsId)
            .fold[VdomNode](obsId.show)(o => link(observationLabel(o), Focused.singleObs(obsId)))
