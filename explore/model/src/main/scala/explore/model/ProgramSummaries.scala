// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.data.NonEmptyList
import cats.data.NonEmptySet
import cats.derived.*
import cats.implicits.*
import eu.timepit.refined.cats.given
import explore.model.enums.GroupWarning
import explore.model.syntax.all.*
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ProgramType
import lucuma.core.enums.ProposalStatus
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.ScienceBand
import lucuma.core.enums.Site
import lucuma.core.enums.TooActivation
import lucuma.core.model.Configuration
import lucuma.core.model.ObservationWorkflow
import lucuma.core.model.PartnerLink
import lucuma.core.model.ProgramReference
import lucuma.core.model.ProposalReference
import lucuma.core.model.SourceProfile
import lucuma.core.model.Target
import lucuma.core.model.UnnormalizedSED
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.DateInterval
import lucuma.schemas.model.TargetWithId
import monocle.Focus
import monocle.Lens
import monocle.Optional

import java.time.LocalDate
import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

case class ProgramSummaries(
  optProgramDetails:      Option[ProgramDetails],
  targets:                TargetList,
  observations:           ObservationList,
  groups:                 GroupList,
  attachments:            AttachmentList,
  summaryGeneration:      ProposalSummaryGeneration,
  configurationRequests:  ConfigurationRequestList,
  calculatedValueOrphans: CalculatedValueOrphanMap = Map.empty
) derives Eq:
  lazy val proposalStatus: Option[ProposalStatus] = optProgramDetails.map(_.proposalStatus)
  lazy val proposalIsSubmitted: Boolean           = proposalStatus.exists(_ === ProposalStatus.Submitted)
  lazy val proposalIsAccepted: Boolean            = proposalStatus.exists(_ === ProposalStatus.Accepted)
  lazy val proposalIsNotAccepted: Boolean         = proposalStatus.exists(_ === ProposalStatus.NotAccepted)
  lazy val programIsReadonly: Boolean             = proposalIsSubmitted || proposalIsNotAccepted
  lazy val programType: Option[ProgramType]       = optProgramDetails.map(_.programType)

  /**
   * Whether the program's groups show their progress, which is only expected once the program can
   * be observed: for a science program once its proposal is accepted, and always for calibration,
   * commissioning, engineering and monitoring programs, which have no proposal. Otherwise each
   * group shows how many elements it has instead.
   */
  lazy val showsGroupProgress: Boolean =
    optProgramDetails.exists(d =>
      ProgramSummaries.showsGroupProgress(d.programType, d.proposalStatus)
    )

  lazy val proposalId: Option[ProposalReference] =
    optProgramDetails.flatMap(_.proposal.flatMap(_.reference))

  /** The program's active period, when its proposal has a call for proposals. */
  lazy val activePeriod: Option[DateInterval] =
    optProgramDetails.filter(_.proposal.flatMap(_.call).isDefined).map(_.active)

  lazy val cfpDate: Option[LocalDate] =
    optProgramDetails
      .flatMap(_.proposal)
      .flatMap(_.call)
      .map(_.middleDate)

  lazy val asterismGroups: AsterismGroupList =
    SortedMap.from:
      observations.view
        .mapValues(_.scienceTargetIds)
        .groupMap(_._2)(_._1)
        .map: (targets, observations) =>
          ObsIdSet(NonEmptySet.of(observations.head, observations.tail.toList*)) -> SortedSet
            .from(targets)

  lazy val targetObservations: Map[Target.Id, SortedSet[Observation.Id]] =
    observations.toList
      .flatMap: (obsId, obs) =>
        obs.scienceTargetIds.map(targetId => targetId -> obsId) ++
          obs.blindOffset.blindOffsetTargetId.map(targetId => targetId -> obsId)
      .groupMap(_._1)(_._2)
      .view
      .mapValues(obsIds => SortedSet.from(obsIds))
      .toMap

  lazy val obsTargets: Map[Observation.Id, TargetList] =
    observations.view
      .mapValues: obs =>
        SortedMap.from:
          obs.scienceTargetIds.toList
            .map(tid => targets.get(tid).map(t => tid -> t))
            .flattenOption
      .toMap

  lazy val hasUndefinedObservations: Boolean =
    observations.values.exists(_.workflow.value.state === ObservationWorkflowState.Undefined)

  lazy val hasDefinedObservations: Boolean =
    observations.values.exists(_.workflow.value.state === ObservationWorkflowState.Defined)

  // Instruments an AEON/multi-facility proposal may declare required instruments.
  lazy val aeonEligibleInstruments: Map[Instrument, Site] =
    Map.from:
      observations.values
        .filterNot(_.isCalibration)
        .filter(_.workflow.value.state >= ObservationWorkflowState.Defined)
        .flatMap: obs =>
          obs.basicConfiguration.flatMap(bc => (bc.instrument, bc.siteFor).tupled)

  // Mirrors the ODB's Program.maxTooActivation, which also counts Inactive and Undefined.
  lazy val maxTooActivation: TooActivation =
    observations.values
      .filterNot(_.isCalibration)
      .map(_.tooActivation)
      .maxOption
      .getOrElse(TooActivation.None)

  // Mirrors the ODB's Program.maxSchedulingMode.
  lazy val maxSchedulingMode: SchedulingMode =
    observations.values
      .filterNot(_.isCalibration)
      .map(_.schedulingConstraints.schedulingMode)
      .maxOption
      .getOrElse(SchedulingMode.Unconstrained)

  lazy val obsAttachmentAssignments: ObsAttachmentAssignmentMap =
    observations.toList
      .flatMap((obsId, obs) => obs.attachmentIds.map(_ -> obsId))
      .groupMap(_._1)(_._2)
      .view
      .mapValues(obsIds => SortedSet.from(obsIds))
      .toMap

  lazy val targetAttachmentAssignments: TargetAttachmentAssignmentMap =
    targets.toList
      .map((targetId, targetWithId) =>
        SourceProfile.unnormalizedSED.some
          .andThen(UnnormalizedSED.userDefinedAttachment)
          .getOption(targetWithId.target.sourceProfile)
          .map(u => u.attachmentId -> targetId)
      )
      .flattenOption
      .groupMap(_._1)(_._2)
      .view
      .mapValues(SortedSet.from)
      .toMap

  // Every target used by at least one observation and only by calibration observations.
  lazy val calibrationOnlyTargets: Set[Target.Id] = observations.calibrationOnlyTargets

  lazy val targetsWithObs: TargetWithObsList =
    targets.map((targetId, target) =>
      targetId -> TargetWithObs(target.target, targetObservations.get(targetId).orEmpty)
    )

  lazy val nonCalibrationObservations: List[Observation] =
    observations.values.filterNot(_.isCalibration).toList

  lazy val constraintGroups: ConstraintGroupList =
    SortedMap.from:
      nonCalibrationObservations
        .map(obs => obs.constraints -> obs.id)
        .groupMap(_._1)(_._2)
        .map((c, obsIds) => ObsIdSet.of(obsIds.head, obsIds.tail.toList*) -> c)

  lazy val schedulingGroups: SchedulingGroupList =
    SortedMap.from:
      nonCalibrationObservations
        .map(obs => obs.schedulingConstraints -> obs.id)
        .groupMap(_._1)(_._2)
        .map((sc, obsIds) => ObsIdSet.of(obsIds.head, obsIds.tail.toList*) -> sc)

  lazy val observingModeGroups: ObservingModeGroupList =
    SortedMap.from:
      nonCalibrationObservations
        .map(obs => obs.observingModeSummary -> obs.id)
        .groupMap(_._1)(_._2)
        .map((mode, obsIds) => ObsIdSet.of(obsIds.head, obsIds.tail.toList*) -> mode)

  lazy val programOrProposalReference: Option[String] =
    ProgramSummaries.programReference
      .getOption(this)
      .map(_.label)
      .orElse(ProgramSummaries.proposalReference.getOption(this).map(_.label))

  lazy val allocatedScienceBands: SortedSet[ScienceBand] =
    optProgramDetails.foldMap(_.allocations.scienceBands)

  // Warning codes the program has dismissed. Empty until the program details load, so warnings
  // briefly render as non-dismissed on first paint.
  lazy val dismissedWarnings: DismissedWarnings =
    optProgramDetails.foldMap(_.dismissedWarnings)

  lazy val obs4ConfigRequests: Map[ConfigurationRequest.Id, List[Observation]] =
    observations.values.toList
      .filterNot(_.isCalibration)
      .foldRight(Map.empty[ConfigurationRequest.Id, List[Observation]]): (obs, accum) =>
        obs.configurationRequestIds.foldRight(accum): (crId, innerAccum) =>
          innerAccum.updatedWith(crId)(_.fold(List(obs))(_ :+ obs).some)

  lazy val configsWithoutRequests: Map[Configuration, NonEmptyList[Observation]] =
    val l = observations.values.toList
      .filter: o =>
        o.workflow.value.state =!= ObservationWorkflowState.Inactive &&
          o.calibrationRole.isEmpty &&
          o.configuration.fold(false): config =>
            o.hasNotRequestedCode ||
              // Not explicitly denied
              (o.hasDeniedValidationCode &&
                configurationRequests.forall((_, v) => v.configuration =!= config))
    l.foldRight(Map.empty[Configuration, NonEmptyList[Observation]])((o, m) =>
      m.updatedWith(o.configuration.get)(_.fold(NonEmptyList.one(o))(nel => nel :+ o).some)
    )

  def upsertObs(observation: Observation): ProgramSummaries =
    ProgramSummaries.obsAndOrphans.modify { (obs, orphans) =>
      val newObs     = obs.updatedWith(observation.id): existing =>
        existing
          .map(o =>
            // if it exists, we want to keep the existing calculated values
            val modeReplace: Observation => Observation =
              if (o.basicConfiguration === observation.basicConfiguration)
                Observation.observingMode.replace(o.observingMode)
              else identity
            Observation.calculatedValues
              .replace(Observation.calculatedValues.get(o))
              .andThen(Observation.selectedGuideStar.replace(o.selectedGuideStar))
              .andThen(modeReplace)(observation)
          )
          .orElse(
            // if it doesn't exist, insert it but apply any orphaned calculated values
            orphans
              .get(observation.id)
              .fold(observation): (workflow, digest) =>
                Observation.calculatedValues.replace((workflow, digest))(observation)
              .some
          )
      val newOrphans = orphans - observation.id
      (newObs, newOrphans)
    }(this)

  def removeObs(obsId: Observation.Id): ProgramSummaries =
    ProgramSummaries.obsAndOrphans.modify((obs, orphans) => (obs - obsId, orphans - obsId))(this)

  def updateCalculatedValues(
    obsId:    Observation.Id,
    workflow: CalculatedValue[ObservationWorkflow],
    digest:   CalculatedValue[Option[ObservationDigest]]
  ): ProgramSummaries =
    ProgramSummaries.obsAndOrphans.modify { (obs, orphans) =>
      // if the observation is not present, we may be getting the obsCalc event before we
      // get the actual observation, so we store it in the orphans to be applied later
      // when the observation arrives.
      val newOrphans =
        if (obs.contains(obsId)) orphans - obsId // shouldn't be there in the first place...
        else orphans.updated(obsId, (workflow, digest))
      val newObs = obs.updatedWith(obsId)(
        _.map(Observation.calculatedValues.replace((workflow, digest)))
      )
      (newObs, newOrphans)
    }(this)

  def cloneTargetForObservations(
    originalId: Target.Id,
    clone:      TargetWithId,
    obsIds:     ObsIdSet
  ): ProgramSummaries =
    val obs: ObservationList = obsIds.idSet.foldLeft(observations): (map, obsId) =>
      map.updatedWith(obsId)(_.map(Observation.scienceTargetIds.modify(_ - originalId + clone.id)))
    val ts: TargetList       = targets + (clone.id -> clone)
    copy(observations = obs, targets = ts)

  def unCloneTargetForObservations(
    originalId: Target.Id,
    cloneId:    Target.Id,
    obsIds:     ObsIdSet
  ): ProgramSummaries =
    val obs: ObservationList = obsIds.idSet.foldLeft(observations): (map, obsId) =>
      map.updatedWith(obsId)(_.map(Observation.scienceTargetIds.modify(_ + originalId - cloneId)))
    val ts: TargetList       = targets - cloneId
    copy(observations = obs, targets = ts)

  def parentGroups(id: Either[Observation.Id, Group.Id]): List[Group.Id] =
    id.fold(
      observations.get(_).flatMap(_.groupId),
      groups.get(_).flatMap(_.parentId)
    ).map: groupId =>
      groupId +: parentGroups(groupId.asRight)
    .orEmpty

  lazy val groupsChildren: Map[Option[Group.Id], List[Either[Observation, Group]]] =
    val groupsByParent: List[(Option[Group.Id], Either[Observation, Group])] =
      groups.values.toList
        .map: group =>
          group.parentId -> group.asRight

    val obsByParent: List[(Option[Group.Id], Either[Observation, Group])] =
      observations.values.toList
        .map: obs =>
          obs.groupId -> obs.asLeft

    (groupsByParent ++ obsByParent)
      .groupMap(_._1)(_._2)
      .view
      .mapValues:
        _.sortBy:
          _.fold(_.groupIndex, _.parentIndex)
      .toMap
  end groupsChildren

  // Observation calibration groups don't count, since they're allowed in a group with
  // observations-per-night limits.
  def hasSubgroups(groupId: Group.Id): Boolean =
    groupsChildren.get(groupId.some).orEmpty.exists(_.exists(!_.isObsCalibration))

  // Inactive, Undefined and Suspended observations won't be scheduled, so they don't count towards
  // the elements an OR group can choose from. Subgroups always count.
  def schedulableChildrenCount(groupId: Option[Group.Id]): Int =
    groupsChildren
      .get(groupId)
      .orEmpty
      .count(
        _.fold(o => !ProgramSummaries.nonSchedulableStates.contains(o.workflow.value.state),
               _ => true
        )
      )

  // Limit how deep we check group warnings. At some point the odb will probably need to limit tree depth,
  // but it currently doesn not do so. Deep trees will kill time calculation and scheduling...
  private val maxGroupCheckDepth = 10

  private def allObservationsForGroup(groupId: Group.Id, depth: Int = 0): List[Observation] =
    groupsChildren
      .get(groupId.some)
      .fold(List.empty): children =>
        children.flatMap {
          case Left(obs)    => List(obs)
          case Right(group) =>
            if (depth < maxGroupCheckDepth) allObservationsForGroup(group.id, depth + 1)
            else List.empty
        }

  /** The site of every observation in the group's tree that has one, if they all share it. */
  def groupSite(groupId: Group.Id): Option[Site] =
    allObservationsForGroup(groupId).flatMap(_.site).distinct match
      case List(site) => site.some
      case _          => none

  lazy val allObservationsForGroups: List[(Group, List[Observation])] =
    groups.values
      .filterNot(_.system)
      .map(group => (group, allObservationsForGroup(group.id)))
      .toList

  lazy val groupWarnings: Map[Group.Id, NonEmptySet[GroupWarning]] =
    extension (b:   Boolean)
      def mkSet(gw: GroupWarning): Set[GroupWarning] = if (b) Set(gw) else Set.empty

    allObservationsForGroups
      .map: (group, obses) =>
        val undefWarning =
          obses
            .exists(_.workflow.value.state === ObservationWorkflowState.Undefined)
            .mkSet(GroupWarning.UndefinedObservations)
        val unapproved   =
          obses
            .exists(_.workflow.value.state === ObservationWorkflowState.Unapproved)
            .mkSet(GroupWarning.UnapprovedObservations)

        val obs2Check =
          NonEmptyList.fromList(
            obses.filterNot(o =>
              ProgramSummaries.nonSchedulableStates.contains(o.workflow.value.state)
            )
          )

        val moreWarnings = obs2Check.fold(Set.empty): nel =>
          val bandMismatch = // for all AND groups
            (group.isAnd && nel.tail.exists(_.scienceBand =!= nel.head.scienceBand))
              .mkSet(GroupWarning.BandMismatch)
          val siteMismatch = // for AND groups if there are both GN and GS sites
            (group.isAnd && nel.tail.exists(_.site =!= nel.head.site))
              .mkSet(GroupWarning.SiteMismatch)
          bandMismatch ++ siteMismatch

        NonEmptySet
          .fromSet(SortedSet.from(undefWarning ++ unapproved ++ moreWarnings))
          .map(nes => (group.id, nes))
      .flattenOption
      .toMap

  /**
   * The group warnings listed in the Program Overview: `groupWarnings`, plus `Unschedulable` for
   * every group whose last calculated progress is unschedulable. `groupWarnings` leaves it out
   * because the observation tree and the group editor already show the group's status. System
   * groups are left out, as they are of `groupWarnings`.
   */
  lazy val overviewGroupWarnings: Map[Group.Id, NonEmptySet[GroupWarning]] =
    val unschedulable: Map[Group.Id, NonEmptySet[GroupWarning]] =
      groups.values
        .filterNot(_.system)
        .collect:
          case g if g.progress.flatMap(_.value).exists(_.status === GroupStatus.Unschedulable) =>
            g.id -> NonEmptySet.one[GroupWarning](GroupWarning.Unschedulable)
        .toMap
    groupWarnings |+| unschedulable

object ProgramSummaries:
  /** Whether groups show their progress in a program of this type and proposal status. */
  def showsGroupProgress(programType: ProgramType, proposalStatus: ProposalStatus): Boolean =
    programType match
      case ProgramType.Science => proposalStatus === ProposalStatus.Accepted
      case ProgramType.Calibration | ProgramType.Commissioning | ProgramType.Engineering |
          ProgramType.Monitoring =>
        true
      case _                   => false

  // Suspended observations are set aside, like inactive ones, until resumed.
  private val nonSchedulableStates: Set[ObservationWorkflowState] =
    Set(
      ObservationWorkflowState.Inactive,
      ObservationWorkflowState.Undefined,
      ObservationWorkflowState.Suspended
    )

  val optProgramDetails: Lens[ProgramSummaries, Option[ProgramDetails]]        =
    Focus[ProgramSummaries](_.optProgramDetails)
  val proposal: Optional[ProgramSummaries, Option[Proposal]]                   =
    optProgramDetails.some.andThen(ProgramDetails.proposal)
  val targets: Lens[ProgramSummaries, TargetList]                              = Focus[ProgramSummaries](_.targets)
  val observations: Lens[ProgramSummaries, ObservationList]                    =
    Focus[ProgramSummaries](_.observations)
  val groups: Lens[ProgramSummaries, GroupList]                                = Focus[ProgramSummaries](_.groups)
  val attachments: Lens[ProgramSummaries, AttachmentList]                      = Focus[ProgramSummaries](_.attachments)
  val summaryGeneration: Lens[ProgramSummaries, ProposalSummaryGeneration]     =
    Focus[ProgramSummaries](_.summaryGeneration)
  val configurationRequests: Lens[ProgramSummaries, ConfigurationRequestList]  =
    Focus[ProgramSummaries](_.configurationRequests)
  val calculatedValueOrphans: Lens[ProgramSummaries, CalculatedValueOrphanMap] =
    Focus[ProgramSummaries](_.calculatedValueOrphans)

  val observationsAndGroups: Lens[ProgramSummaries, ObservationsAndGroups] =
    (observations, groups).disjointZip.andThen(ObservationsAndGroups.tupled.reverse)

  val obsAndOrphans: Lens[ProgramSummaries, (ObservationList, CalculatedValueOrphanMap)] =
    (observations, calculatedValueOrphans).disjointZip

  val programReference: Optional[ProgramSummaries, ProgramReference] =
    optProgramDetails.some.andThen(ProgramDetails.reference.some)

  val proposalReference: Optional[ProgramSummaries, ProposalReference] =
    optProgramDetails.some.andThen:
      ProgramDetails.proposal.some.andThen(Proposal.reference.some)

  val piPartner: Optional[ProgramSummaries, PartnerLink] =
    ProgramSummaries.optProgramDetails.some
      .andThen(ProgramDetails.piPartner)

  def fromLists(
    optProgramDetails: Option[ProgramDetails],
    targetList:        List[TargetWithId],
    obsList:           List[Observation],
    groupList:         List[Group],
    attachments:       ProgramAttachments,
    configRequests:    List[ConfigurationRequest]
  ): ProgramSummaries =
    ProgramSummaries(
      optProgramDetails,
      targetList.toSortedMap(_.id, identity),
      obsList.toSortedMap(_.id),
      groupList.toSortedMap(_.id),
      attachments.attachments.toSortedMap(_.id),
      attachments.proposalSummaryGeneration,
      configRequests.toSortedMap(_.id)
    )
