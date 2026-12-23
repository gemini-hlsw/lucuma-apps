// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import explore.model.Group
import explore.model.GroupList
import explore.model.Observation
import explore.model.ObservationList
import explore.observationtree.GroupElementLink
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.Program
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupViolationView

/** What the group panel's violations and waivers share. */
object GroupPanel:

  /**
   * The program's observations and groups, which a violation's message names, by link or by text.
   */
  case class Elements(
    programId:    Program.Id,
    observations: ObservationList,
    groups:       GroupList
  ):
    /** How to show `violation` of `group`. */
    def viewOf(group: Group, violation: GroupConstraintViolation): GroupViolationView =
      GroupViolationView.of(violation,
                            group.constraints,
                            oid => observations.get(oid).flatMap(_.qa.state)
      )

    /** The message, with its element as a link that selects it in the tree. */
    def message(v: GroupViolationView): VdomNode =
      <.span(
        v.before,
        v.element.map(e => GroupElementLink(programId, e, observations, groups)),
        v.after
      )

    /** The element's name, as text. */
    def label(e: Either[Group.Id, Observation.Id]): String =
      GroupElementLink.label(e, observations, groups)
