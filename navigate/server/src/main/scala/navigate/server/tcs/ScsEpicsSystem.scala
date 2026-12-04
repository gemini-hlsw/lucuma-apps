// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.MonadThrow
import cats.effect.Resource
import cats.effect.Temporal
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import navigate.epics.*
import navigate.epics.VerifiedEpics.VerifiedEpics
import navigate.model.enums.CentralBafflePosition
import navigate.model.enums.DeployableBafflePosition
import navigate.model.enums.FollowStatus
import navigate.model.enums.FollowStatus.*
import navigate.server.acm.CadDirective

import encoders.*

trait ScsEpicsSystem[F[_]] {
  def getFollowingState: VerifiedEpics[F, F, FollowStatus]
  def getCentralBaffleState: VerifiedEpics[F, F, CentralBafflePosition]
  def getDeployableBaffleState: VerifiedEpics[F, F, DeployableBafflePosition]

  /**
   * Set the XY deadband of M2, the distance in microns that the demand must change before M2 moves.
   * It is a CAD record without a completion status, so it does not wait for the change.
   */
  def setDeadband(microns: Double): VerifiedEpics[F, F, Unit]
}

object ScsEpicsSystem {
  private[tcs] def buildSystem[F[_]: MonadThrow](channels: ScsChannels[F]): ScsEpicsSystem[F] =
    new ScsEpicsSystem[F] {
      override def getFollowingState: VerifiedEpics[F, F, FollowStatus] =
        VerifiedEpics
          .readChannel(channels.telltale, channels.follow)
          .map {
            case "YES" => Following
            case _     => NotFollowing
          }

      override def getCentralBaffleState: VerifiedEpics[F, F, CentralBafflePosition] = VerifiedEpics
        .readChannel(channels.telltale, channels.centralBaffle)
        .map(
          _.decode[CentralBafflePosition].getOrElse(CentralBafflePosition.Open)
        )

      override def getDeployableBaffleState: VerifiedEpics[F, F, DeployableBafflePosition] =
        VerifiedEpics
          .readChannel(channels.telltale, channels.deployableBaffle)
          .map(
            _.decode[DeployableBafflePosition].getOrElse(DeployableBafflePosition.Visible)
          )

      override def setDeadband(microns: Double): VerifiedEpics[F, F, Unit] =
        VerifiedEpics.writeChannel(channels.telltale, channels.deadband)(
          microns.toString.pure[F]
        ) *>
          VerifiedEpics.writeChannel(channels.telltale, channels.deadbandDir)(
            CadDirective.MARK.pure[F]
          ) *>
          VerifiedEpics.writeChannel(channels.telltale, channels.deadbandDir)(
            CadDirective.START.pure[F]
          )
    }

  def build[F[_]: Temporal](
    service: EpicsService[F],
    top:     NonEmptyString
  ): Resource[F, ScsEpicsSystem[F]] =
    ScsChannels.build(service, top).map(buildSystem)
}
