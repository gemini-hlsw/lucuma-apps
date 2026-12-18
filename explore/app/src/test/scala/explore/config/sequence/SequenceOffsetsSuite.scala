// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.sequence

import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.math.syntax.int.*
import lucuma.core.model.sequence.TelescopeConfig

class SequenceOffsetsSuite extends munit.FunSuite:
  private def offset(p: Int, q: Int): Offset = Offset(p.arcsec.p, q.arcsec.q)

  private def obj(p: Int, q: Int): TelescopeConfig =
    TelescopeConfig(offset(p, q), StepGuideState.Enabled, OffsetPurpose.Object)

  private def sky(p: Int, q: Int): TelescopeConfig =
    TelescopeConfig(offset(p, q), StepGuideState.Disabled, OffsetPurpose.Sky)

  test("science and sky are split, each position once, in visiting order"):
    val configs = List(sky(60, 0), obj(1, 1), obj(1, 1), obj(2, 2), sky(60, 0), sky(70, 0), obj(1, 1))
    assertEquals(
      SequenceOffsets.fromTelescopeConfigs(configs, hasMore = true),
      SequenceOffsets(
        science = List(offset(1, 1), offset(2, 2)),
        sky = List(offset(60, 0), offset(70, 0)),
        hasMore = true
      )
    )

  test("a sequence at the base position has no offsets"):
    assert(!SequenceOffsets.fromTelescopeConfigs(List(obj(0, 0), obj(0, 0)), false).hasOffsets)
    assert(SequenceOffsets.fromTelescopeConfigs(List(obj(0, 0), sky(60, 0)), false).hasOffsets)
