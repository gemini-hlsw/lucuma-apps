// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.cache

import cats.Order.given
import cats.syntax.all.*
import explore.model.ConfigurationRequest
import explore.model.GroupList
import explore.model.Observation
import explore.model.ProgramAttachments
import explore.model.ProgramSummaries
import explore.model.syntax.all.*
import lucuma.core.model.Group
import lucuma.schemas.ObservationDB.Enums.EditType
import lucuma.schemas.ObservationDB.Enums.EditType.*
import lucuma.schemas.ObservationDB.Enums.Existence
import queries.common.ObsQueriesGQL.ObsCalcSubscription.Data.ObscalcUpdate
import queries.common.ObsQueriesGQL.ProgramObservationsDelta.Data.ObservationEdit
import queries.common.ProgramQueriesGQL.GroupCalculationUpdateSubscription.Data.GroupCalculationUpdate
import queries.common.ProgramQueriesGQL.GroupEditSubscription.Data.GroupEdit
import queries.common.TargetQueriesGQL.ProgramTargetsDelta.Data.TargetEdit

/**
 * Functions to modify cache through subscription updates
 */
trait CacheModifierUpdaters {
  protected def modifyTargets(targetEdit: TargetEdit): ProgramSummaries => ProgramSummaries =
    ProgramSummaries.targets
      .modify: targets =>
        if (targetEdit.meta.exists(_.existence === Existence.Present))
          targetEdit.value
            .map(t => targets.updated(targetEdit.targetId, t))
            .getOrElse(targets.removed(targetEdit.targetId))
        else targets.removed(targetEdit.targetId)

  protected def modifyObservations(
    observationEdit: ObservationEdit
  ): ProgramSummaries => ProgramSummaries =
    val obsId: Observation.Id = observationEdit.observationId
    observationEdit.value // We ignore updates on deleted groups.
      .map: value =>
        val isPresentInServer: Boolean =
          observationEdit.meta.exists(_.existence === Existence.Present)

        // The server sends updates for deleted observations. We want to filter those out,
        // but still process deletions for observations we already have.
        def ifPresentInServerOrLocally(
          mod: ProgramSummaries => ProgramSummaries
        ): ProgramSummaries => ProgramSummaries =
          programSummaries =>
            val isPresentLocally: Boolean = programSummaries.observations.contains(obsId)
            if isPresentInServer || isPresentLocally then mod(programSummaries)
            else programSummaries

        val obsUpdate: ProgramSummaries => ProgramSummaries = ps =>
          if (isPresentInServer)
            ps.upsertObs(value)
          else
            ps.removeObs(obsId)

        ifPresentInServerOrLocally(obsUpdate)
      .getOrElse:
        if (observationEdit.editType === EditType.HardDelete)
          _.removeObs(obsId)
        else identity

  protected def modifyObservationCalculatedValues(
    obscalcUpdate: ObscalcUpdate
  ): ProgramSummaries => ProgramSummaries =
    // `Execution.digest` and `workflow` will be made non-optional in the future.
    // In practice, both should be defined.
    obscalcUpdate.value
      .flatMap(value => (value.execution.digest, value.workflow).tupled)
      .fold(identity[ProgramSummaries]) { case (digest, workflow) =>
        val obsId: Observation.Id = obscalcUpdate.observationId
        (ps: ProgramSummaries) => ps.updateCalculatedValues(obsId, workflow, digest)
      }

  // Replaces only the recalculated progress and standing of a group already in the cache.
  protected def modifyGroupCalculatedValues(
    update: GroupCalculationUpdate
  ): ProgramSummaries => ProgramSummaries =
    update.value.fold(identity[ProgramSummaries]): value =>
      ProgramSummaries.groups.modify:
        _.updatedWith(update.groupId):
          _.map(_.copy(progress = value.progress, standing = value.standing))

  protected def modifyGroups(groupEdit: GroupEdit): ProgramSummaries => ProgramSummaries =
    groupEdit.value
      // 24 October 2024 - scalafix failing to parse with fewer braces
      .map { group =>
        val groupId: Group.Id          = group.id
        val isPresentInServer: Boolean =
          groupEdit.meta.exists(_.existence === Existence.Present)

        // The server sends updates for deleted groups. We want to filter those out,
        // but still process deletions for groups we already have.
        def ifPresentInServerOrLocally(
          mod: ProgramSummaries => ProgramSummaries
        ): ProgramSummaries => ProgramSummaries =
          programSummaries =>
            val isPresentLocally: Boolean = programSummaries.groups.contains(groupId)
            if isPresentInServer || isPresentLocally then mod(programSummaries)
            else programSummaries

        val updateGroup: ProgramSummaries => ProgramSummaries =
          ProgramSummaries.groups.modify: groupList =>
            val mod: GroupList => GroupList =
              if (!isPresentInServer)
                _.removed(groupId)
              else
                groupEdit.editType match
                  case HardDelete => _ - groupId
                  case _          => _ + (groupId -> group)
            mod(groupList)

        ifPresentInServerOrLocally(updateGroup)
      }
      .getOrElse:
        // HardDelete contains a null value but we have the groupId
        groupEdit match
          case GroupEdit(groupId = Some(gid), editType = EditType.HardDelete) =>
            ProgramSummaries.groups.modify(_ - gid)
          case _                                                              =>
            identity

  protected def modifyAttachments(
    attachments: ProgramAttachments
  ): ProgramSummaries => ProgramSummaries =
    ProgramSummaries.attachments
      .replace(attachments.attachments.toSortedMap(_.id))
      .andThen(ProgramSummaries.summaryGeneration.replace(attachments.proposalSummaryGeneration))

  protected def modifyConfigurationRequests(
    cr: ConfigurationRequest
  ): ProgramSummaries => ProgramSummaries =
    ProgramSummaries.configurationRequests.modify: crs =>
      crs.updated(cr.id, cr)

}
