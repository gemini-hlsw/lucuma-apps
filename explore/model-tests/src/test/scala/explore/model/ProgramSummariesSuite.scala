// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Order.given
import cats.data.NonEmptyList
import cats.data.NonEmptySet
import cats.syntax.all.*
import crystal.Pot
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.numeric.PosShort
import explore.model.arb.ArbExecution.given
import explore.model.arb.ArbObservation.given
import explore.model.enums.GroupWarning
import explore.model.syntax.all.*
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.enums.ProgramType
import lucuma.core.enums.ProposalStatus
import lucuma.core.enums.SchedulingMode
import lucuma.core.enums.TargetDisposition
import lucuma.core.enums.TooActivation
import lucuma.core.model.ObservationWorkflow
import lucuma.core.model.Target
import lucuma.core.model.arb.ArbObservationWorkflow.given
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupProgress
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.arb.ArbCalculatedValue.given
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.core.util.arb.ArbGid.given
import lucuma.schemas.model.BasicConfiguration
import lucuma.schemas.model.TargetWithId
import lucuma.schemas.model.arb.ArbBasicConfiguration.given
import lucuma.schemas.model.arb.ArbTargetWithId.given
import munit.Location
import munit.ScalaCheckSuite
import org.scalacheck.Prop.*

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

class ProgramSummariesSuite extends ScalaCheckSuite:
  val emptyPS = ProgramSummaries(
    none,
    SortedMap.empty,
    SortedMap.empty,
    SortedMap.empty,
    SortedMap.empty,
    ProposalSummaryGeneration.Idle,
    SortedMap.empty
  )

  def obsCalcValues(obs: Observation)                           = Observation.calculatedValues.get(obs)
  def psCalcValues(ps: ProgramSummaries, obsId: Observation.Id) =
    obsCalcValues(ps.observations(obsId))

  def assertSameExceptCalculatedValues(ps: ProgramSummaries, obs: Observation)(using
    loc: Location
  ): Unit =
    val cached    = ps.observations(obs.id)
    val predicate = Observation.calculatedValues
      .replace(Observation.calculatedValues.get(obs))
      .andThen(Observation.observingMode.replace(obs.observingMode))(cached)
    assertEquals(predicate, obs)

  test("inserting observation with no orphan"):
    forAll: (obs: Observation) =>
      val ps = emptyPS.upsertObs(obs)
      assertEquals(ps.observations(obs.id), obs)

  test("inserting observation with an orphan"):
    forAll:
      (
        obs:      Observation,
        workflow: CalculatedValue[ObservationWorkflow],
        digest:   CalculatedValue[Option[ObservationDigest]]
      ) =>
        val ps  = emptyPS.updateCalculatedValues(obs.id, workflow, digest)
        assertEquals(1, ps.calculatedValueOrphans.size)
        val ps1 = ps.upsertObs(obs)
        // it should have applied the orphan values to the observation
        assertEquals(psCalcValues(ps1, obs.id), (workflow, digest))
        assertEquals(0, ps1.calculatedValueOrphans.size)
        assertSameExceptCalculatedValues(ps1, obs)

  test("Updating observation preserves old calculated values and guide target name"):
    forAll: (obs1: Observation, obs2: Observation) =>
      val obs2as1 = Observation.id.replace(obs1.id)(obs2)
      val ps      = emptyPS.upsertObs(obs1)
      assertEquals(psCalcValues(ps, obs1.id), obsCalcValues(obs1))
      val ps1     = ps.upsertObs(obs2as1)
      assertEquals(psCalcValues(ps1, obs1.id), obsCalcValues(obs1))
      assertEquals(ps1.observations(obs1.id).selectedGuideStar, obs1.selectedGuideStar)
      assertSameExceptCalculatedValues(
        ps1,
        Observation.selectedGuideStar.replace(obs1.selectedGuideStar)(obs2as1)
      )

  test("Update observation calculated values"):
    forAll:
      (
        obs:      Observation,
        workflow: CalculatedValue[ObservationWorkflow],
        digest:   CalculatedValue[Option[ObservationDigest]]
      ) =>
        val ps = emptyPS.upsertObs(obs).updateCalculatedValues(obs.id, workflow, digest)
        assertEquals(psCalcValues(ps, obs.id), (workflow, digest))
        assertSameExceptCalculatedValues(ps, obs)

  private def obsWith(
    obs:           Observation,
    config:        Option[BasicConfiguration],
    state:         ObservationWorkflowState,
    isCalibration: Boolean
  ): Observation =
    // The effective basic configuration derives from the full observing mode once that is
    // hydrated, so the summary only decides it while the mode is still pending.
    Observation.basicConfigSummary
      .replace(config)
      .andThen(Observation.observingMode.replace(Pot.Pending))
      .andThen(Observation.workflowState.replace(state))
      .andThen(
        Observation.calibrationRole.replace(Option.when(isCalibration)(CalibrationRole.Twilight))
      )(obs)

  test("aeonEligibleInstruments: a defined-or-higher observation contributes its instrument"):
    forAll: (obs: Observation, config: BasicConfiguration, state: ObservationWorkflowState) =>
      val ps       = emptyPS.upsertObs(obsWith(obs, config.some, state, isCalibration = false))
      val expected =
        if state >= ObservationWorkflowState.Defined then
          (config.instrument, config.siteFor).tupled.toList.toMap
        else Map.empty
      assertEquals(ps.aeonEligibleInstruments, expected)

  test("aeonEligibleInstruments: calibrations never contribute"):
    forAll: (obs: Observation, config: BasicConfiguration) =>
      val ps = emptyPS.upsertObs(
        obsWith(obs, config.some, ObservationWorkflowState.Ready, isCalibration = true)
      )
      assert(ps.aeonEligibleInstruments.isEmpty)

  test("aeonEligibleInstruments: an observation with no configuration contributes nothing"):
    forAll: (obs: Observation) =>
      val ps =
        emptyPS.upsertObs(obsWith(obs, none, ObservationWorkflowState.Ready, isCalibration = false))
      assert(ps.aeonEligibleInstruments.isEmpty)

  test("schedulableChildrenCount: inactive, undefined and suspended observations don't count"):
    forAll: (obs: Observation, state: ObservationWorkflowState) =>
      val ps       = emptyPS.upsertObs(
        Observation.groupId.replace(none).andThen(Observation.workflowState.replace(state))(obs)
      )
      val excluded = Set(
        ObservationWorkflowState.Inactive,
        ObservationWorkflowState.Undefined,
        ObservationWorkflowState.Suspended
      )
      assertEquals(ps.schedulableChildrenCount(none), if excluded.contains(state) then 0 else 1)

  def obsWithToo(obs: Observation, too: TooActivation, isCalibration: Boolean): Observation =
    Observation.tooActivation
      .replace(too)
      .andThen(
        Observation.calibrationRole.replace(Option.when(isCalibration)(CalibrationRole.Twilight))
      )(obs)

  test("maxTooActivation: an empty program is None"):
    assertEquals(emptyPS.maxTooActivation, TooActivation.None)

  test("maxTooActivation: every non-calibration observation counts, whatever its state"):
    forAll: (obs: Observation, too: TooActivation, state: ObservationWorkflowState) =>
      val ps = emptyPS.upsertObs(
        Observation.workflowState.replace(state)(obsWithToo(obs, too, isCalibration = false))
      )
      assertEquals(ps.maxTooActivation, too)

  test("maxTooActivation: calibrations never contribute"):
    forAll: (obs: Observation, too: TooActivation) =>
      val ps = emptyPS.upsertObs(obsWithToo(obs, too, isCalibration = true))
      assertEquals(ps.maxTooActivation, TooActivation.None)

  test("maxTooActivation: the most disruptive activation wins"):
    forAll: (obs1: Observation, obs2: Observation, too1: TooActivation, too2: TooActivation) =>
      (obs1.id =!= obs2.id) ==> {
        val ps = emptyPS
          .upsertObs(obsWithToo(obs1, too1, isCalibration = false))
          .upsertObs(obsWithToo(obs2, too2, isCalibration = false))
        assertEquals(ps.maxTooActivation, too1.max(too2))
      }

  test("maxTooActivation: Interrupting is above Rapid, which is above None"):
    assert(TooActivation.None < TooActivation.Rapid)
    assert(TooActivation.Rapid < TooActivation.Interrupting)

  def obsWithMode(obs: Observation, mode: SchedulingMode, isCalibration: Boolean): Observation =
    Observation.schedulingConstraints
      .andThen(SchedulingConstraints.schedulingMode)
      .replace(mode)
      .andThen(
        Observation.calibrationRole.replace(Option.when(isCalibration)(CalibrationRole.Twilight))
      )(obs)

  test("maxSchedulingMode: an empty program is Unconstrained"):
    assertEquals(emptyPS.maxSchedulingMode, SchedulingMode.Unconstrained)

  test("maxSchedulingMode: every non-calibration observation counts, whatever its state"):
    forAll: (obs: Observation, mode: SchedulingMode, state: ObservationWorkflowState) =>
      val ps = emptyPS.upsertObs(
        Observation.workflowState.replace(state)(obsWithMode(obs, mode, isCalibration = false))
      )
      assertEquals(ps.maxSchedulingMode, mode)

  test("maxSchedulingMode: calibrations never contribute"):
    forAll: (obs: Observation, mode: SchedulingMode) =>
      val ps = emptyPS.upsertObs(obsWithMode(obs, mode, isCalibration = true))
      assertEquals(ps.maxSchedulingMode, SchedulingMode.Unconstrained)

  test("maxSchedulingMode: the most restrictive mode wins"):
    forAll: (obs1: Observation, obs2: Observation, m1: SchedulingMode, m2: SchedulingMode) =>
      (obs1.id =!= obs2.id) ==> {
        val ps = emptyPS
          .upsertObs(obsWithMode(obs1, m1, isCalibration = false))
          .upsertObs(obsWithMode(obs2, m2, isCalibration = false))
        assertEquals(ps.maxSchedulingMode, m1.max(m2))
      }

  test("maxSchedulingMode: Uninterruptible is above NoSplitting, which is above Unconstrained"):
    assert(SchedulingMode.Unconstrained < SchedulingMode.NoSplitting)
    assert(SchedulingMode.NoSplitting < SchedulingMode.Uninterruptible)

  def obsUsing(obs: Observation, targetId: Target.Id, isCalibration: Boolean): Observation =
    Observation.scienceTargetIds
      .replace(SortedSet(targetId))
      .andThen(
        Observation.calibrationRole.replace(Option.when(isCalibration)(CalibrationRole.Telluric))
      )(obs)

  test("calibrationOnlyTargets: a target used only by a calibration"):
    forAll: (obs: Observation, targetId: Target.Id) =>
      val ps = emptyPS.upsertObs(obsUsing(obs, targetId, isCalibration = true))
      assertEquals(ps.calibrationOnlyTargets, Set(targetId))

  test("calibrationOnlyTargets: a target shared with a science observation does not count"):
    forAll: (obs1: Observation, obs2: Observation, targetId: Target.Id) =>
      (obs1.id =!= obs2.id) ==> {
        val ps = emptyPS
          .upsertObs(obsUsing(obs1, targetId, isCalibration = true))
          .upsertObs(obsUsing(obs2, targetId, isCalibration = false))
        assert(ps.calibrationOnlyTargets.isEmpty)
      }

  test("displayDisposition: only a science target used by calibrations alone changes"):
    forAll: (twid: TargetWithId) =>
      val science = twid.copy(disposition = TargetDisposition.Science)
      val blind   = twid.copy(disposition = TargetDisposition.BlindOffset)
      assertEquals(science.displayDisposition(Set(twid.id)), TargetDisposition.Calibration)
      assertEquals(science.displayDisposition(Set.empty), TargetDisposition.Science)
      assertEquals(blind.displayDisposition(Set(twid.id)), TargetDisposition.BlindOffset)

  private def groupWith(
    id:          Long,
    progress:    GroupProgress,
    system:      Boolean = false,
    constraints: GroupConstraints = GroupConstraints.Default
  ): Group =
    Group(
      Group.Id.fromLong(id).get,
      none,
      constraints,
      system,
      Nil,
      none,
      NonNegShort.unsafeFrom(0),
      none,
      CalculatedValue(CalculationState.Ready, progress.some).some,
      none,
      Nil
    )

  private val unschedulable: GroupProgress =
    GroupProgress.Unschedulable(
      NonNegInt.unsafeFrom(0),
      PosInt.unsafeFrom(2),
      NonEmptyList.one(GroupConstraintViolation.Unwaivable.InsufficientElements)
    )

  private def withGroups(gs: Group*): ProgramSummaries =
    emptyPS.copy(groups = SortedMap.from(gs.map(g => g.id -> g)))

  test("overviewGroupWarnings: an unschedulable group is listed only in the overview"):
    val group = groupWith(1, unschedulable)
    val ps    = withGroups(group)
    assertEquals(
      ps.overviewGroupWarnings,
      Map(group.id -> NonEmptySet.one[GroupWarning](GroupWarning.Unschedulable))
    )
    assertEquals(ps.groupWarnings, Map.empty)

  test("overviewGroupWarnings: groups that can complete, and system groups, aren't listed"):
    val ongoing =
      groupWith(1, GroupProgress.Ongoing(NonNegInt.unsafeFrom(1), PosInt.unsafeFrom(2), none))
    val system  = groupWith(2, unschedulable, system = true)
    assertEquals(withGroups(ongoing, system).overviewGroupWarnings, Map.empty)

  test("showsGroupProgress: a science program once accepted, and programs without proposals"):
    val always = Set(
      ProgramType.Calibration,
      ProgramType.Commissioning,
      ProgramType.Engineering,
      ProgramType.Monitoring
    )
    ProgramType.values.foreach: t =>
      ProposalStatus.values.foreach: s =>
        val expected =
          always.contains(t) || (t === ProgramType.Science && s === ProposalStatus.Accepted)
        assertEquals(ProgramSummaries.showsGroupProgress(t, s), expected, s"$t, $s")
    assertEquals(emptyPS.showsGroupProgress, false)

  test("elementCount: an AND group gives its elements, an OR group how many it requires of them"):
    val ongoing = GroupProgress.Ongoing(NonNegInt.unsafeFrom(0), PosInt.unsafeFrom(2), none)
    assertEquals(groupWith(1, ongoing).elementCount(2), "(2)")
    assertEquals(
      groupWith(2, ongoing, constraints = GroupConstraints.Or(PosShort.unsafeFrom(2)))
        .elementCount(3),
      "(2/3)"
    )
