// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.services

import cats.effect.Async
import cats.effect.Resource
import cats.effect.syntax.all.*
import cats.syntax.all.*
import clue.StreamingClient
import clue.data.syntax.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.Group
import explore.model.GroupClone
import lucuma.core.enums.CloneSequenceMode
import lucuma.core.model.Program
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.util.TimeSpan
import lucuma.odb.data.OdbError
import lucuma.schemas.ObservationDB
import lucuma.schemas.ObservationDB.Enums.Existence
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.odb.input.*
import queries.common.GroupQueriesGQL.*
import queries.common.ProgramQueriesGQL.GroupCalculationUpdateSubscription
import queries.common.ProgramQueriesGQL.GroupEditSubscription
import queries.common.ProgramQueriesGQL.ProgramGroupsQuery
import queries.common.ProgramSummaryQueriesGQL.GroupTimeRangeQuery

trait OdbGroupApiImpl[F[_]: Async](using StreamingClient[F, ObservationDB]):
  self: OdbApiHelper[F] & OdbObservationApiImpl[F] =>

  // How many observations of a cloned group are hydrated at once.
  private val HydrationParallelism: Int = 8

  def moveGroup(
    groupId:          Group.Id,
    parentGroup:      Option[Group.Id],
    parentGroupIndex: NonNegShort
  ): F[Unit] =
    UpdateGroupsMutation[F]
      .execute:
        UpdateGroupsInput(
          WHERE = WhereGroup(id = WhereOrderGroupId(EQ = groupId.assign).assign).assign,
          SET = GroupPropertiesInput(
            parentGroup = parentGroup.orUnassign,
            parentGroupIndex = parentGroupIndex.assign
          ),
          cascade = false
        )
      .processErrors
      .void

  def updateGroup(
    groupId: Group.Id,
    set:     GroupPropertiesInput
  ): F[Unit] =
    UpdateGroupsMutation[F]
      .execute:
        UpdateGroupsInput(
          WHERE = WhereGroup(id = WhereOrderGroupId(EQ = groupId.assign).assign).assign,
          SET = set,
          cascade = false
        )
      .processErrors
      .void

  // A violation that's gone, or a group the user may not edit, is reported to the user without
  // resetting the cache.
  def waiveGroupConstraint(
    groupId:   Group.Id,
    violation: GroupConstraintViolation.Waivable,
    reason:    Option[NonEmptyString]
  ): F[Unit] =
    WaiveGroupConstraintMutation[F]
      .execute:
        WaiveGroupConstraintInput(
          groupId = groupId,
          violation = violation.toInput,
          reason = reason.orIgnore
        )
      .processErrorsKeepingCache { case _: OdbError.InvalidArgument => }
      .void

  def revokeGroupConstraintWaiver(
    waiverId: GroupConstraintWaiver.Id,
    reason:   Option[NonEmptyString]
  ): F[Unit] =
    RevokeGroupConstraintWaiverMutation[F]
      .execute:
        RevokeGroupConstraintWaiverInput(waiverId = waiverId, reason = reason.orIgnore)
      .processErrorsKeepingCache { case _: OdbError.InvalidArgument => }
      .void

  def createGroup(programId: Program.Id, parentId: Option[Group.Id]): F[Group] =
    CreateGroupMutation[F]
      .execute:
        CreateGroupInput(
          programId = programId.assign,
          SET = GroupPropertiesInput(
            parentGroup = parentId.orIgnore,
            constraints = GroupConstraintsInput
              .And(
                AndGroupConstraintsInput(
                  minimumInterval = TimeSpan.Zero.toInput.assign,
                  maximumInterval = TimeSpan.Zero.toInput.assign
                )
              )
              .assign
          ).assign
        )
      .processErrors
      .map: result =>
        result.createGroup.group

  def deleteGroup(groupId: Group.Id): F[Unit] =
    updateGroup(groupId, GroupPropertiesInput(existence = Existence.Deleted.assign))

  def undeleteGroup(groupId: Group.Id): F[Unit] =
    updateGroup(groupId, GroupPropertiesInput(existence = Existence.Present.assign))

  def cloneGroup(
    groupId:      Group.Id,
    atIndex:      NonNegShort,
    sequenceCopy: CloneSequenceMode
  ): F[GroupClone] =
    CloneGroupMutation[F]
      .execute:
        CloneGroupInput(
          groupId = groupId,
          SET = GroupPropertiesInput(parentGroupIndex = atIndex.assign).assign,
          sequence = sequenceCopy
        )
      .processNoDataErrors
      .map(_.cloneGroup)
      .flatMap: result =>
        val elements: List[CloneGroupMutation.Data.CloneGroup.Contents.AllElements] =
          result.contents.allElements
        elements
          .flatMap(_.observation)
          .parTraverseN(HydrationParallelism)(hydrateObservingMode)
          .map: observations =>
            GroupClone(result.newGroup, elements.flatMap(_.group), observations)

  private def setExistenceWithContents(groupId: Group.Id, existence: Existence): F[Unit] =
    UpdateGroupsMutation[F]
      .execute:
        UpdateGroupsInput(
          WHERE = WhereGroup(id = WhereOrderGroupId(EQ = groupId.assign).assign).assign,
          SET = GroupPropertiesInput(existence = existence.assign),
          cascade = true
        )
      .processErrors
      .void

  def deleteGroupWithContents(groupId: Group.Id): F[Unit] =
    setExistenceWithContents(groupId, Existence.Deleted)

  def undeleteGroupWithContents(groupId: Group.Id): F[Unit] =
    setExistenceWithContents(groupId, Existence.Present)

  def groupTimeRange(groupId: Group.Id): F[Option[GroupTimeRangeQuery.Data.Group]] =
    GroupTimeRangeQuery[F]
      .query(groupId)
      .processErrors
      .map(_.group)

  def allProgramGroups(programId: Program.Id): F[List[Group]] =
    ProgramGroupsQuery[F]
      .query(programId)
      .processErrors
      .map(_.program.toList.flatMap(_.allGroupElements.map(_.group).flattenOption))

  def programGroupsDeltaEdits(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, GroupEditSubscription.Data.GroupEdit]] =
    GroupEditSubscription
      .subscribe[F](programId.toGroupEditInput)
      .processErrors("GroupEditSubscription")
      .map(_.map(_.groupEdit))

  def programGroupCalculationUpdates(
    programId: Program.Id
  ): Resource[F, fs2.Stream[F, GroupCalculationUpdateSubscription.Data.GroupCalculationUpdate]] =
    GroupCalculationUpdateSubscription
      .subscribe[F](GroupCalculationUpdateInput(programId = programId.assign))
      .processErrors("GroupCalculationUpdateSubscription")
      .map(_.map(_.groupCalculationUpdate))
