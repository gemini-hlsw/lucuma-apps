// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.gmos

import cats.Id
import cats.data.NonEmptySet
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.GcalArc
import lucuma.core.enums.GcalDiffuser
import lucuma.core.enums.GcalFilter
import lucuma.core.enums.GcalShutter
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.UseElectronicOffsetting
import lucuma.core.math.Offset
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gmos.StaticConfig
import lucuma.core.syntax.all.*
import lucuma.core.util.TimeSpan
import observe.model.GmosParameters.NsCycles
import observe.model.GmosParameters.NsRows
import observe.model.enums.Guiding
import observe.model.enums.NodAndShuffleStage
import observe.server.CustomMasks
import observe.server.ObserveFailure
import observe.server.StepKind
import observe.server.TestCommon.*
import observe.server.gmos.GmosController.Config.NSPosition
import observe.server.gmos.GmosController.Config.NsConfig
import observe.server.gmos.GmosController.Config.StandardCCConfig
import observe.server.gmos.GmosController.GmosConfig
import observe.server.gmos.GmosController.GmosSite
import observe.server.gmos.GmosNorth.given

/** Which steps of a nod and shuffle sequence nod and shuffle, and how they are configured. */
class GmosNodAndShuffleSuite extends munit.FunSuite:

  private val offsetA: Offset = Offset(0.arcsec.p, 0.arcsec.q)
  private val offsetB: Offset = Offset(0.arcsec.p, 15.arcsec.q)

  // Nod to sky: guided on the object, frozen on sky.
  private val nodToSky: GmosNodAndShuffle =
    GmosNodAndShuffle(
      TelescopeConfig(offsetA, StepGuideState.Enabled, OffsetPurpose.Object),
      TelescopeConfig(offsetB, StepGuideState.Disabled, OffsetPurpose.Sky),
      UseElectronicOffsetting.True,
      PosInt.unsafeFrom(1392),
      PosInt.unsafeFrom(7)
    )

  private val nodAndShuffleStatic: StaticConfig.GmosNorth =
    staticCfg1.copy(nodAndShuffle = nodToSky.some)

  private val arc: StepConfig =
    StepConfig.Gcal(
      StepConfig.Gcal.Lamp.fromArcs(NonEmptySet.one(GcalArc.CuArArc)),
      GcalFilter.None,
      GcalDiffuser.Visible,
      GcalShutter.Closed
    )

  private val halfExposure: TimeSpan =
    TimeSpan.unsafeFromMicroseconds(dynamicCfg1.exposure.toMicroseconds / 2)

  private def kindOf(
    stepConfig:   StepConfig,
    observeClass: ObserveClass
  ): Either[ObserveFailure, StepKind] =
    StepKind.classify(Instrument.GmosNorth, stepConfig, observeClass, none, isNodAndShuffle = true)

  private def configOf(kind: StepKind): GmosConfig[GmosSite.North.type] =
    Gmos
      .buildConfig[Id, GmosSite.North.type](
        kind,
        nodAndShuffleStatic,
        dynamicCfg1,
        CustomMasks.Empty
      )
      .toOption
      .get

  private def electronicOffsetting(
    config: GmosConfig[GmosSite.North.type]
  ): Option[UseElectronicOffsetting] =
    config.cc match
      case StandardCCConfig(useElectronicOffset = electronicOffset) => electronicOffset.some
      case _                                                        => none

  test("science and dark steps of a nod and shuffle sequence nod and shuffle"):
    assertEquals(
      kindOf(StepConfig.Science, ObserveClass.Science),
      StepKind.NodAndShuffle(Instrument.GmosNorth).asRight
    )
    assertEquals(
      kindOf(StepConfig.Dark, ObserveClass.NightCal),
      StepKind.DarkOrBiasNS(Instrument.GmosNorth).asRight
    )

  test("the other steps of a nod and shuffle sequence are plain exposures"):
    assertEquals(
      kindOf(StepConfig.Science, ObserveClass.Acquisition),
      StepKind.CelestialObject(Instrument.GmosNorth).asRight
    )
    assertEquals(
      kindOf(StepConfig.Bias, ObserveClass.DayCal),
      StepKind.DarkOrBias(Instrument.GmosNorth).asRight
    )
    assertEquals(
      kindOf(arc, ObserveClass.NightCal),
      StepKind.classify(Instrument.GmosNorth, arc, ObserveClass.NightCal, none, false)
    )
    assert(kindOf(arc, ObserveClass.NightCal).isRight)

  test("a step that nods and shuffles takes the setup of its sequence"):
    val config: GmosConfig[GmosSite.North.type] =
      configOf(StepKind.NodAndShuffle(Instrument.GmosNorth))
    assertEquals(
      config.ns,
      NsConfig.NodAndShuffle(
        NsCycles(7),
        NsRows(1392),
        Vector(
          NSPosition(NodAndShuffleStage.StageA, offsetA, Guiding.Guide),
          NSPosition(NodAndShuffleStage.StageB, offsetB, Guiding.Freeze)
        ),
        dynamicCfg1.exposure
      )
    )
    // Each of the four nods of a cycle exposes for half the exposure time of the step.
    assertEquals(config.dc.t, halfExposure)
    assertEquals(electronicOffsetting(config), UseElectronicOffsetting.True.some)

  test("a plain exposure of a nod and shuffle sequence does not take its setup"):
    val config: GmosConfig[GmosSite.North.type] =
      configOf(StepKind.CelestialObject(Instrument.GmosNorth))
    assertEquals(config.ns, NsConfig.NoNodAndShuffle)
    assertEquals(config.dc.t, dynamicCfg1.exposure)
    assertEquals(electronicOffsetting(config), UseElectronicOffsetting.False.some)

  test("a nod and shuffle dark shuffles as the science does"):
    val config: GmosConfig[GmosSite.North.type] =
      configOf(StepKind.DarkOrBiasNS(Instrument.GmosNorth))
    assertEquals(config.ns.nsPairs.value, 14)
    assertEquals(config.dc.t, halfExposure)

  test("only a step that nods and shuffles writes the nod and shuffle keywords"):
    def reader(kind: StepKind): GmosObsKeywordsReader[Either[Throwable, *], GmosSite.North.type] =
      GmosObsKeywordsReader(
        nodAndShuffleStatic,
        dynamicCfg1,
        Gmos.stepNodAndShuffle[GmosSite.North.type](kind, nodAndShuffleStatic)
      )
    assertEquals(reader(StepKind.NodAndShuffle(Instrument.GmosNorth)).isNS, true.asRight)
    assertEquals(reader(StepKind.NodAndShuffle(Instrument.GmosNorth)).nodCount, 7.asRight)
    assertEquals(reader(StepKind.CelestialObject(Instrument.GmosNorth)).isNS, false.asRight)
