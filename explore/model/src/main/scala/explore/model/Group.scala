// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.derived.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Decoder
import io.circe.refined.given
import lucuma.core.enums.CalibrationRole
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupConstraints
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.CalculatedValue
import lucuma.odb.json.groupconstraints.decoder.given
import lucuma.odb.json.groupprogress.given
import lucuma.schemas.decoders.given
import monocle.Focus
import monocle.Lens

case class Group(
  id:                Group.Id,
  name:              Option[NonEmptyString],
  constraints:       GroupConstraints,
  system:            Boolean,
  calibrationRoles:  List[CalibrationRole],
  parentId:          Option[Group.Id],
  parentIndex:       NonNegShort,
  timeEstimateRange: Option[CalculatedValue[Option[ProgramTimeRange]]],
  progress:          Option[CalculatedValue[Option[GroupProgress]]],
  standing:          Option[CalculatedValue[GroupStanding]],
  waivers:           List[GroupConstraintWaiver]
) derives Eq,
      Decoder:
  def isAnd: Boolean = constraints.isAnd

  /** An AND group's constraints, or None for an OR group. */
  def andConstraints: Option[GroupConstraints.And] = GroupConstraints.and.getOption(constraints)

  /** How many elements an OR group requires, or None for an AND group, which requires them all. */
  def minimumRequired: Option[PosShort] =
    GroupConstraints.or.getOption(constraints).map(_.minimumRequired)

  /**
   * How many elements the group has, shown in place of its progress when progress isn't expected:
   * "(n)" for an AND group, which requires all of them, or "(m/n)" for an OR group, which requires
   * m of them.
   */
  def elementCount(elements: Int): String =
    minimumRequired.fold(s"($elements)")(m => s"(${m.value}/$elements)")

  /** Whether interval violations make the group unschedulable. An OR group has no intervals. */
  def strictIntervals: Boolean = andConstraints.exists(_.strictIntervals)

  // The ODB only allows observations and observation calibration groups in a group with either
  // limit.
  def hasObsPerNightLimits: Boolean =
    andConstraints.exists: a =>
      a.minimumObservationsPerNight.isDefined || a.maximumObservationsPerNight.isDefined

  // Observations that need telluric calibration are placed by the ODB in an auto-generated AND
  // group (an "observation calibration group") together with their calibration observations.
  def isObsCalibration: Boolean =
    system && calibrationRoles.exists(_.isPerObservation)

object Group:
  type Id = lucuma.core.model.Group.Id
  val Id = lucuma.core.model.Group.Id

  val id: Lens[Group, Group.Id]                                                         = Focus[Group](_.id)
  val name: Lens[Group, Option[NonEmptyString]]                                         = Focus[Group](_.name)
  val constraints: Lens[Group, GroupConstraints]                                        = Focus[Group](_.constraints)
  val system: Lens[Group, Boolean]                                                      = Focus[Group](_.system)
  val parentId: Lens[Group, Option[Group.Id]]                                           = Focus[Group](_.parentId)
  val parentIndex: Lens[Group, NonNegShort]                                             = Focus[Group](_.parentIndex)
  val timeEstimateRange: Lens[Group, Option[CalculatedValue[Option[ProgramTimeRange]]]] =
    Focus[Group](_.timeEstimateRange)
  val progress: Lens[Group, Option[CalculatedValue[Option[GroupProgress]]]]             =
    Focus[Group](_.progress)
  val standing: Lens[Group, Option[CalculatedValue[GroupStanding]]]                     =
    Focus[Group](_.standing)
  val waivers: Lens[Group, List[GroupConstraintWaiver]]                                 =
    Focus[Group](_.waivers)

  val parentInfo: Lens[Group, (Option[Group.Id], NonNegShort)] =
    (parentId, parentIndex).disjointZip
