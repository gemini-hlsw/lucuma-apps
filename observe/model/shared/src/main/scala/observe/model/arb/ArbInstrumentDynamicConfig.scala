// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.model.arb

import lucuma.core.enums.ScorpioFpu
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.arb.ArbFlamingos2DynamicConfig.given
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.ghost.arb.ArbGhostDynamicConfig.given
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gmos.arb.ArbDynamicConfig.given
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.arb.ArbGnirsDynamicConfig.given
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.igrins2.arb.ArbIgrins2DynamicConfig.given
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.arb.ArbScorpioDynamicConfig.given
import lucuma.core.util.arb.ArbEnumerated.given
import observe.model.InstrumentDynamicConfig
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbInstrumentDynamicConfig:
  given Arbitrary[InstrumentDynamicConfig] = Arbitrary:
    Gen.oneOf(
      arbitrary[gmos.DynamicConfig.GmosNorth].map(InstrumentDynamicConfig.GmosNorth(_)),
      arbitrary[gmos.DynamicConfig.GmosSouth].map(InstrumentDynamicConfig.GmosSouth(_)),
      arbitrary[Flamingos2DynamicConfig].map(InstrumentDynamicConfig.Flamingos2(_)),
      arbitrary[Igrins2DynamicConfig].map(InstrumentDynamicConfig.Igrins2(_)),
      arbitrary[GnirsDynamicConfig].map(InstrumentDynamicConfig.Gnirs(_)),
      arbitrary[GhostDynamicConfig].map(InstrumentDynamicConfig.Ghost(_)),
      // The ODB json codec only carries the visible channels and the long slit
      for
        c   <- arbitrary[ScorpioDynamicConfig]
        fpu <- arbitrary[ScorpioFpu]
      yield InstrumentDynamicConfig.Scorpio(
        c.copy(y = None, j = None, h = None, ks = None, fpu = ScorpioFpuMask.LongSlit(fpu))
      )
    )

  given Cogen[InstrumentDynamicConfig] =
    Cogen[
      Either[
        Either[gmos.DynamicConfig.GmosNorth, gmos.DynamicConfig.GmosSouth],
        Either[Flamingos2DynamicConfig, Either[Igrins2DynamicConfig, Either[
          GnirsDynamicConfig,
          Either[GhostDynamicConfig, ScorpioDynamicConfig]
        ]]]
      ]
    ].contramap:
      case InstrumentDynamicConfig.GmosNorth(c)  => Left(Left(c))
      case InstrumentDynamicConfig.GmosSouth(c)  => Left(Right(c))
      case InstrumentDynamicConfig.Flamingos2(c) => Right(Left(c))
      case InstrumentDynamicConfig.Igrins2(c)    => Right(Right(Left(c)))
      case InstrumentDynamicConfig.Gnirs(c)      => Right(Right(Right(Left(c))))
      case InstrumentDynamicConfig.Ghost(c)      => Right(Right(Right(Right(Left(c)))))
      case InstrumentDynamicConfig.Scorpio(c)    => Right(Right(Right(Right(Right(c)))))

object ArbInstrumentDynamicConfig extends ArbInstrumentDynamicConfig
