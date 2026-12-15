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
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.TimeSpan
import lucuma.odb.json.groupprogress.given
import lucuma.odb.json.time.decoder.given
import lucuma.schemas.decoders.given
import monocle.Focus
import monocle.Lens

case class Group(
  id:                          Group.Id,
  name:                        Option[NonEmptyString],
  minimumRequired:             Option[NonNegShort],
  minimumInterval:             Option[TimeSpan],
  maximumInterval:             Option[TimeSpan],
  strictIntervals:             Boolean,
  ordered:                     Boolean,
  sameNight:                   Boolean,
  minimumObservationsPerNight: Option[PosShort],
  maximumObservationsPerNight: Option[PosShort],
  system:                      Boolean,
  calibrationRoles:            List[CalibrationRole],
  parentId:                    Option[Group.Id],
  parentIndex:                 NonNegShort,
  timeEstimateRange:           Option[CalculatedValue[Option[ProgramTimeRange]]],
  progress:                    Option[CalculatedValue[Option[GroupProgress]]],
  standing:                    Option[CalculatedValue[GroupStanding]]
) derives Eq,
      Decoder:
  def isAnd: Boolean = minimumRequired.isEmpty

  // The ODB only allows observations and observation calibration groups in a group with either
  // limit.
  def hasObsPerNightLimits: Boolean =
    minimumObservationsPerNight.isDefined || maximumObservationsPerNight.isDefined

  // Observations that need telluric calibration are placed by the ODB in an auto-generated AND
  // group (an "observation calibration group") together with their calibration observations.
  def isObsCalibration: Boolean =
    system && calibrationRoles.exists(_.isPerObservation)

object Group:
  type Id = lucuma.core.model.Group.Id
  val Id = lucuma.core.model.Group.Id

  val id: Lens[Group, Group.Id]                                                         = Focus[Group](_.id)
  val name: Lens[Group, Option[NonEmptyString]]                                         = Focus[Group](_.name)
  val minimumInterval: Lens[Group, Option[TimeSpan]]                                    = Focus[Group](_.minimumInterval)
  val maximumInterval: Lens[Group, Option[TimeSpan]]                                    = Focus[Group](_.maximumInterval)
  val strictIntervals: Lens[Group, Boolean]                                             = Focus[Group](_.strictIntervals)
  val minimumRequired: Lens[Group, Option[NonNegShort]]                                 = Focus[Group](_.minimumRequired)
  val ordered: Lens[Group, Boolean]                                                     = Focus[Group](_.ordered)
  val sameNight: Lens[Group, Boolean]                                                   = Focus[Group](_.sameNight)
  val minimumObservationsPerNight: Lens[Group, Option[PosShort]]                        =
    Focus[Group](_.minimumObservationsPerNight)
  val maximumObservationsPerNight: Lens[Group, Option[PosShort]]                        =
    Focus[Group](_.maximumObservationsPerNight)
  val system: Lens[Group, Boolean]                                                      = Focus[Group](_.system)
  val parentId: Lens[Group, Option[Group.Id]]                                           = Focus[Group](_.parentId)
  val parentIndex: Lens[Group, NonNegShort]                                             = Focus[Group](_.parentIndex)
  val timeEstimateRange: Lens[Group, Option[CalculatedValue[Option[ProgramTimeRange]]]] =
    Focus[Group](_.timeEstimateRange)
  val progress: Lens[Group, Option[CalculatedValue[Option[GroupProgress]]]]             =
    Focus[Group](_.progress)
  val standing: Lens[Group, Option[CalculatedValue[GroupStanding]]]                     =
    Focus[Group](_.standing)

  val parentInfo: Lens[Group, (Option[Group.Id], NonNegShort)] =
    (parentId, parentIndex).disjointZip
