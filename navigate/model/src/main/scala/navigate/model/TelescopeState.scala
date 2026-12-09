// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.model

import cats.Eq
import cats.derived.*

case class TelescopeState(
  mount:     MechSystemState,
  scs:       MechSystemState,
  crcs:      MechSystemState,
  pwfs1:     MechSystemState,
  pwfs2:     MechSystemState,
  oiwfs:     MechSystemState,
  altair:    MechSystemState,
  enclosure: EnclosureState
) derives Eq

object TelescopeState {
  val default: TelescopeState = TelescopeState(
    mount = MechSystemState.default,
    scs = MechSystemState.default,
    crcs = MechSystemState.default,
    pwfs1 = MechSystemState.default,
    pwfs2 = MechSystemState.default,
    oiwfs = MechSystemState.default,
    altair = MechSystemState.default,
    enclosure = EnclosureState.default
  )
}
