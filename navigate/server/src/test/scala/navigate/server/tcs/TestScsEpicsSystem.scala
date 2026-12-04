// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.Ref
import cats.effect.Temporal
import monocle.Focus
import navigate.epics.EpicsSystem.TelltaleChannel
import navigate.epics.TestChannel
import navigate.server.acm.CadDirective

object TestScsEpicsSystem {

  case class State(
    telltale:         TestChannel.State[String],
    follow:           TestChannel.State[String],
    centralBaffle:    TestChannel.State[String],
    deployableBaffle: TestChannel.State[String],
    deadband:         TestChannel.State[String],
    deadbandDir:      TestChannel.State[CadDirective]
  )

  val defaultState: State = State(
    TestChannel.State.of(""),
    TestChannel.State.of(""),
    TestChannel.State.of("Open"),
    TestChannel.State.of("Visible"),
    TestChannel.State.default,
    TestChannel.State.default
  )

  def buildChannels[F[_]: Temporal](
    s: Ref[F, State]
  ): ScsChannels[F] = new ScsChannels[F](
    telltale =
      TelltaleChannel[F]("SCS", new TestChannel[F, State, String](s, Focus[State](_.telltale))),
    follow = new TestChannel[F, State, String](s, Focus[State](_.follow)),
    centralBaffle = new TestChannel[F, State, String](s, Focus[State](_.centralBaffle)),
    deployableBaffle = new TestChannel[F, State, String](s, Focus[State](_.deployableBaffle)),
    deadband = new TestChannel[F, State, String](s, Focus[State](_.deadband)),
    deadbandDir = new TestChannel[F, State, CadDirective](s, Focus[State](_.deadbandDir))
  )

  def build[F[_]: Temporal](
    s: Ref[F, State]
  ): ScsEpicsSystem[F] = ScsEpicsSystem.buildSystem(buildChannels(s))
}
