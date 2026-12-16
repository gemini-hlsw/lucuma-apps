// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import giapi.client.commands.Configuration
import lucuma.core.enums.Breakpoint
import lucuma.core.enums.ExecutionEnvironment
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.ScorpioChannelSelection
import lucuma.core.enums.ScorpioDisperser
import lucuma.core.enums.ScorpioFpu
import lucuma.core.enums.ScorpioVisReadoutMode
import lucuma.core.enums.SequenceType
import lucuma.core.enums.Site
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.ExecutionConfig
import lucuma.core.model.sequence.ExecutionSequence
import lucuma.core.model.sequence.InstrumentExecutionConfig
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.scorpio.ScorpioChannelConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import observe.common.ObsQueriesGql.ObsQuery.Data.Observation as ODBObservation
import observe.model.CurrentConditions
import observe.server.TestCommon.*
import observe.server.odb.OdbObservationData
import observe.server.scorpio.ScorpioConfig

class ScorpioSuite extends TestCommon {

  private def vis(seconds: Int, count: Int): ScorpioChannelConfig.Vis =
    ScorpioChannelConfig.Vis(
      TimeSpan.unsafeFromMicroseconds(seconds * 1_000_000L),
      PosInt.unsafeFrom(count),
      ScorpioVisReadoutMode.LowNoise
    )

  private val scorpioStaticCfg: ScorpioStaticConfig =
    ScorpioStaticConfig(ScorpioChannelSelection.VisOnly)

  private val scorpioDynamicCfg: ScorpioDynamicConfig =
    ScorpioDynamicConfig(
      g = vis(5, 1).some,
      r = vis(10, 2).some,
      i = none,
      z = none,
      y = none,
      j = none,
      h = none,
      ks = none,
      fpu = ScorpioFpuMask.LongSlit(ScorpioFpu.LongSlit_0_54),
      disperser = ScorpioDisperser.Vph
    )

  private val repeats: PosInt = PosInt.unsafeFrom(3)

  private def scorpioOdbData: OdbObservationData = {
    val step: Step[ScorpioDynamicConfig] =
      Step(
        stepId1,
        scorpioDynamicCfg,
        StepConfig.Science,
        telescopeCfg1,
        StepEstimate.Zero,
        ObserveClass.Science,
        Breakpoint.Disabled
      )
    val atom: Atom[ScorpioDynamicConfig] = Atom(atomId1, none, NonEmptyList.one(step))
    OdbObservationData(
      odbObservation(seqObsId1).copy(
        observationTime = Timestamp.Min.some,
        observingMode = ODBObservation
          .ObservingMode(ODBObservation.ObservingMode.ScorpioLongSlit(repeats).some)
          .some
      ),
      InstrumentExecutionConfig.Scorpio(
        ExecutionConfig(scorpioStaticCfg, none, ExecutionSequence(atom, List.empty, false).some)
      )
    )
  }

  test("each planned channel writes a file for each exposure of its pair") {
    def files(d: ScorpioDynamicConfig): Option[Int] =
      ScorpioConfig(d, repeats.some).toOption.map(_.fileCount)
    val off                                         = scorpioDynamicCfg.copy(g = none, r = none)

    // g and r share a controller, which takes the count of g
    assertEquals(files(scorpioDynamicCfg), 2.some)
    assertEquals(files(off.copy(r = vis(10, 2).some)), 2.some)
    assertEquals(files(off.copy(g = vis(5, 3).some, z = vis(5, 4).some)), 7.some)
    assertEquals(files(off.copy(g = vis(5, 3).some, r = vis(5, 3).some, i = vis(5, 1).some)),
                 7.some
    )
    assertEquals(files(off), 0.some)
  }

  test("SeqTranslate builds a Scorpio step from a Scorpio execution config") {
    for {
      services <- defaultServices
      c        <- Ref.of[IO, CurrentConditions](CurrentConditions.Default)
      st       <- SeqTranslate(Site.GS, services, c, ExecutionEnvironment.Development)
    } yield {
      val (errors, sg) = st.nextStep(scorpioOdbData, SequenceType.Science.asLeft)
      assertEquals(errors, Nil)
      assert(sg.exists(_.isInstanceOf[StepGen.Scorpio[IO]]), "expected a StepGen.Scorpio")
      assert(sg.exists(_.subsystems.contains(Instrument.Scorpio)), "expected Scorpio in subsystems")
    }
  }

  test("A Scorpio observation loads as a science sequence in the Scorpio slot") {
    val state: EngineState[IO] =
      ODBSequencesLoader.loadSequenceMod[IO](
        None,
        scorpioOdbData,
        EngineState.instrumentLoaded(Instrument.Scorpio)
      )(EngineState.default[IO])

    val loaded: Option[SequenceData[IO]] = state.selected.scorpio
    assert(loaded.exists(_.isInstanceOf[SequenceData.Scorpio[IO]]), "expected SequenceData.Scorpio")
    assertEquals(loaded.map(_.currentSequenceType), SequenceType.Science.some)
    assertEquals(state.sequencesByInstrument.keySet, Set[Instrument](Instrument.Scorpio))
  }

  test("The Scorpio step time is the longest total exposure of its channels") {
    assertEquals(
      ScorpioConfig(scorpioDynamicCfg, repeats.some).map(_.exposureTime.toMicroseconds),
      20_000_000L.asRight
    )
  }

  test("A long slit step selects the slit and sets up nod and read") {
    assertEquals(
      ScorpioConfig(scorpioDynamicCfg, repeats.some).map(_.configuration),
      (Configuration.single("SCO:CC:FP.arrayEnabled", "true") |+|
        Configuration.single("SCO:CC:FP.slitArray", "0.54") |+|
        Configuration.single("SCO:DC.obsMode", "Spectroscopy") |+|
        Configuration.single("SCO:DC.obsStrategy", "Nod-and-Read") |+|
        Configuration.single("SCO:DC.nABBAsequences", "3") |+|
        Configuration.single("SCO:DC:VIS_gr.enabled", "true") |+|
        Configuration.single("SCO:DC:VIS_gr.intTime", "5000") |+|
        Configuration.single("SCO:DC:VIS_gr.integrationCount", "1") |+|
        Configuration.single("SCO:DC:VIS_zi.enabled", "false")).asRight
    )
  }

  test("A long slit step without repeats is rejected") {
    assert(ScorpioConfig(scorpioDynamicCfg, none).isLeft)
  }

  test("The z and i detector takes the exposure of whichever channel is on") {
    val config = ScorpioConfig(scorpioDynamicCfg.copy(i = vis(7, 4).some), repeats.some)
    val zi     = config.map(_.configuration.config.filter((k, _) => k.getName.contains("VIS_zi")))
    assertEquals(
      zi.map(_.map((k, v) => k.getName -> v)),
      Map(
        "SCO:DC:VIS_zi.enabled"          -> "true",
        "SCO:DC:VIS_zi.intTime"          -> "7000",
        "SCO:DC:VIS_zi.integrationCount" -> "4"
      ).asRight
    )
  }

  test("An imaging step disables the slit array and selects no slit") {
    assertEquals(
      ScorpioConfig(scorpioDynamicCfg.copy(fpu = ScorpioFpuMask.Imaging), none)
        .map(_.configuration),
      (Configuration.single("SCO:CC:FP.arrayEnabled", "false") |+|
        Configuration.single("SCO:DC:VIS_gr.enabled", "true") |+|
        Configuration.single("SCO:DC:VIS_gr.intTime", "5000") |+|
        Configuration.single("SCO:DC:VIS_gr.integrationCount", "1") |+|
        Configuration.single("SCO:DC:VIS_zi.enabled", "false")).asRight
    )
  }
}
