// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore

import cats.syntax.all.*
import explore.model.Group
import explore.model.GroupList
import explore.model.Observation
import explore.model.ObservationList
import lucuma.ui.undo.UndoSetter

trait ObsGroupHelper:
  protected def observations: UndoSetter[ObservationList]
  protected def groups: UndoSetter[GroupList]
  protected def focusedObsId: Option[Observation.Id]
  protected def focusedGroupId: Option[Group.Id]

  def activeGroupId: Option[Group.Id] =
    focusedGroupId.orElse:
      focusedObsId.flatMap(observations.get.get(_)).flatMap(_.groupId)

  def resolveGroupId(groupId: Option[Group.Id]): Option[Group.Id] =
    ObsGroupHelper.resolveGroupId(groups.get, groupId)

  def resolvedActiveGroupId: Option[Group.Id] =
    resolveGroupId(activeGroupId)

  /** The focused observation, unless it sits in a group that pasted observations don't go into. */
  def pasteAfterObsId: Option[Observation.Id] =
    focusedObsId.filter(id => observations.get.get(id).flatMap(_.groupId) === resolvedActiveGroupId)

object ObsGroupHelper:
  // If it's an observation calibration group, switch to its parent group.
  def resolveGroupId(groups: GroupList, groupId: Option[Group.Id]): Option[Group.Id] =
    val group: Option[Group] = groupId.flatMap(groups.get(_))
    group
      .filterNot(_.isObsCalibration)
      .map(_.id)
      .orElse(group.flatMap(_.parentId))
