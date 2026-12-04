// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.Resource
import eu.timepit.refined.types.string.NonEmptyString
import navigate.epics.Channel
import navigate.epics.EpicsService
import navigate.epics.EpicsSystem.TelltaleChannel
import navigate.epics.given
import navigate.server.acm.CadDirective

case class ScsChannels[F[_]](
  telltale:         TelltaleChannel[F],
  follow:           Channel[F, String],
  centralBaffle:    Channel[F, String],
  deployableBaffle: Channel[F, String],
  deadband:         Channel[F, String],
  deadbandDir:      Channel[F, CadDirective]
)

object ScsChannels {
  val sysName: String = "SCS"

  def build[F[_]](
    service: EpicsService[F],
    top:     NonEmptyString
  ): Resource[F, ScsChannels[F]] = for {
    t  <- service.getChannel[String](top, "health.VAL").map(TelltaleChannel(sysName, _))
    f  <- service.getChannel[String](top, "followS.VAL")
    cb <- service.getChannel[String](top, "CentralBafflePos.VAL")
    db <- service.getChannel[String](top, "DeployBafflePos.VAL")
    dd <- service.getChannel[String](top, "tolerance.F")
    ds <- service.getChannel[CadDirective](top, "tolerance.DIR")
  } yield ScsChannels(t, f, cb, db, dd, ds)
}
