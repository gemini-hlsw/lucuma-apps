// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.services

import cats.effect.Resource
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.Group
import explore.model.GroupClone
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.model.Program
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.schemas.ObservationDB.Types.*
import queries.common.ProgramQueriesGQL.GroupCalculationUpdateSubscription
import queries.common.ProgramQueriesGQL.GroupEditSubscription
import queries.common.ProgramSummaryQueriesGQL.GroupTimeRangeQuery

trait OdbGroupApi[F[_]]:
  /**
   * @param groupId
   *   Group to move
   * @param parentGroup
   *   New parent group, `None` to move to top level
   * @param parentGroupIndex
   *   New index in parent group, `None` to leave position unchanged (or let backend decide index
   *   when moving)
   */
  def moveGroup(
    groupId:          Group.Id,
    parentGroup:      Option[Group.Id],
    parentGroupIndex: NonNegShort
  ): F[Unit]
  def updateGroup(groupId:               Group.Id, set:        GroupPropertiesInput): F[Unit]
  def waiveGroupConstraint(
    groupId:   Group.Id,
    violation: GroupConstraintViolation.Waivable,
    reason:    Option[NonEmptyString]
  ): F[Unit]
  def revokeGroupConstraintWaiver(
    waiverId: GroupConstraintWaiver.Id,
    reason:   Option[NonEmptyString]
  ): F[Unit]
  def createGroup(programId:             Program.Id, parentId: Option[Group.Id]): F[Group]
  def deleteGroup(groupId:               Group.Id): F[Unit]
  def undeleteGroup(groupId:             Group.Id): F[Unit]
  def cloneGroup(
    groupId:      Group.Id,
    atIndex:      NonNegShort,
    sequenceCopy: CloneSequenceMode
  ): F[GroupClone]
  def deleteGroupWithContents(groupId:   Group.Id): F[Unit]
  def undeleteGroupWithContents(groupId: Group.Id): F[Unit]
  def groupTimeRange(groupId:            Group.Id): F[Option[GroupTimeRangeQuery.Data.Group]]
  def allProgramGroups(programId:        Program.Id): F[List[Group]]
  def programGroupsDeltaEdits(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, GroupEditSubscription.Data.GroupEdit]]
  def programGroupCalculationUpdates(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, GroupCalculationUpdateSubscription.Data.GroupCalculationUpdate]]
