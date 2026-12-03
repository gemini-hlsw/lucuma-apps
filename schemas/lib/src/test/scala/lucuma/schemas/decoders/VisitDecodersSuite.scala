// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.decoders

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Json
import lucuma.core.enums.GhostBinning
import lucuma.core.enums.GhostIfu1FiberAgitator
import lucuma.core.enums.GhostIfu2FiberAgitator
import lucuma.core.enums.GhostReadMode
import lucuma.core.enums.GmosAmpCount
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GmosDtax
import lucuma.core.enums.GmosNorthFilter
import lucuma.core.enums.GmosRoi
import lucuma.core.enums.GmosSouthFilter
import lucuma.core.enums.GmosXBinning
import lucuma.core.enums.GmosYBinning
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Offset
import lucuma.core.model.sequence.*
import lucuma.core.model.sequence.ghost.GhostDetector
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos.*
import lucuma.core.refined.auto.*
import lucuma.core.syntax.timespan.*
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.schemas.model.AtomRecord
import lucuma.schemas.model.Dataset
import lucuma.schemas.model.ExecutionVisits
import lucuma.schemas.model.StepRecord
import lucuma.schemas.model.Visit
import lucuma.schemas.model.enums.AtomExecutionState
import lucuma.schemas.model.enums.StepExecutionState

import java.time.LocalDateTime
import java.util.UUID

class VisitDecodersSuite extends InputStreamSuite {
  val expectedVisitsGmosNorth: ExecutionVisits = ExecutionVisits.GmosNorth(
    NonEmptyList.of(
      Visit.GmosNorth(
        id = Visit.Id(457L.refined),
        effectiveTime =
          Timestamp.unsafeFromLocalDateTime(LocalDateTime.of(2024, 2, 12, 17, 22, 6, 372335000)),
        interval = TimestampInterval
          .between(
            Timestamp.unsafeFromLocalDateTime(
              LocalDateTime.of(2024, 2, 12, 17, 22, 6, 937281000)
            ),
            Timestamp.unsafeFromLocalDateTime(LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000))
          )
          .some,
        atoms = List(
          AtomRecord.GmosNorth(
            id = Atom.Id.fromUuid(UUID.fromString("03e40772-09c1-443d-b4c8-b952995ad109")),
            description = NonEmptyString.unsafeFrom("Initial Acquisition").some,
            executionState = AtomExecutionState.NotStarted,
            interval = TimestampInterval
              .between(
                Timestamp.unsafeFromLocalDateTime(
                  LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                ),
                Timestamp.unsafeFromLocalDateTime(
                  LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                )
              )
              .some,
            sequenceType = SequenceType.Acquisition,
            steps = List(
              StepRecord.GmosNorth(
                id = Step.Id.fromUuid(UUID.fromString("7adfa674-3753-4158-8dd8-cd08eddbb802")),
                executionState = StepExecutionState.NotStarted,
                interval = TimestampInterval
                  .between(
                    Timestamp.unsafeFromLocalDateTime(
                      LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                    ),
                    Timestamp.unsafeFromLocalDateTime(
                      LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                    )
                  )
                  .some,
                instrumentConfig = DynamicConfig.GmosNorth(
                  exposure = 1000000.µsTimeSpan,
                  readout = GmosCcdMode(
                    xBin = GmosXBinning.Two,
                    yBin = GmosYBinning.Two,
                    ampCount = GmosAmpCount.Twelve,
                    ampGain = GmosAmpGain.Low,
                    ampReadMode = GmosAmpReadMode.Fast
                  ),
                  dtax = GmosDtax.Zero,
                  roi = GmosRoi.Ccd2,
                  gratingConfig = none,
                  filter = Some(GmosNorthFilter.RPrime),
                  fpu = none
                ),
                stepConfig = StepConfig.Science,
                telescopeConfig = TelescopeConfig(
                  offset = Offset(Offset.P.Zero, Offset.Q.Zero),
                  guiding = StepGuideState.Enabled,
                  purpose = OffsetPurpose.Object
                ),
                observeClass = ObserveClass.Science,
                qaState = none,
                datasets = Nil
              )
            )
          )
        )
      )
    )
  )

  val expectedVisitsGmosSouth: ExecutionVisits = ExecutionVisits.GmosSouth(
    NonEmptyList.of(
      Visit.GmosSouth(
        id = Visit.Id(457L.refined),
        effectiveTime =
          Timestamp.unsafeFromLocalDateTime(LocalDateTime.of(2024, 2, 12, 17, 22, 6, 372335000)),
        interval = TimestampInterval
          .between(
            Timestamp.unsafeFromLocalDateTime(
              LocalDateTime.of(2024, 2, 12, 17, 22, 6, 937281000)
            ),
            Timestamp.unsafeFromLocalDateTime(LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000))
          )
          .some,
        atoms = List(
          AtomRecord.GmosSouth(
            id = Atom.Id.fromUuid(UUID.fromString("03e40772-09c1-443d-b4c8-b952995ad109")),
            description = NonEmptyString.unsafeFrom("Initial Acquisition").some,
            executionState = AtomExecutionState.NotStarted,
            interval = TimestampInterval
              .between(
                Timestamp.unsafeFromLocalDateTime(
                  LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                ),
                Timestamp.unsafeFromLocalDateTime(
                  LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                )
              )
              .some,
            sequenceType = SequenceType.Acquisition,
            steps = List(
              StepRecord.GmosSouth(
                id = Step.Id.fromUuid(UUID.fromString("7adfa674-3753-4158-8dd8-cd08eddbb802")),
                executionState = StepExecutionState.NotStarted,
                interval = TimestampInterval
                  .between(
                    Timestamp.unsafeFromLocalDateTime(
                      LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                    ),
                    Timestamp.unsafeFromLocalDateTime(
                      LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                    )
                  )
                  .some,
                instrumentConfig = DynamicConfig.GmosSouth(
                  exposure = 1000000.µsTimeSpan,
                  readout = GmosCcdMode(
                    xBin = GmosXBinning.Two,
                    yBin = GmosYBinning.Two,
                    ampCount = GmosAmpCount.Twelve,
                    ampGain = GmosAmpGain.Low,
                    ampReadMode = GmosAmpReadMode.Fast
                  ),
                  dtax = GmosDtax.Zero,
                  roi = GmosRoi.Ccd2,
                  gratingConfig = none,
                  filter = Some(GmosSouthFilter.RPrime),
                  fpu = none
                ),
                stepConfig = StepConfig.Science,
                telescopeConfig = TelescopeConfig(
                  offset = Offset(Offset.P.Zero, Offset.Q.Zero),
                  guiding = StepGuideState.Enabled,
                  purpose = OffsetPurpose.Object
                ),
                observeClass = ObserveClass.Science,
                qaState = none,
                datasets = Nil
              )
            )
          )
        )
      )
    )
  )

  test("Visits Gmos North decoder") {
    jsonResult("/visitGmosNorth.json")
      .map(_.hcursor.downField("observation").downField("execution"))
      .map(_.as[Option[ExecutionVisits]])
      .flatMap(IO.fromEither)
      .map(visits => assertEquals(visits, Some(expectedVisitsGmosNorth)))
  }

  test("Visits Gmos South decoder") {
    jsonResult("/visitGmosSouth.json")
      .map(_.hcursor.downField("observation").downField("execution"))
      .map(_.as[Option[ExecutionVisits]])
      .flatMap(IO.fromEither)
      .map(visits => assertEquals(visits, Some(expectedVisitsGmosSouth)))
  }

  test("Visits no sequence decoder") {
    jsonResult("/visitNoSequence.json")
      .map(_.hcursor.downField("observation").downField("execution"))
      .map(_.as[Option[ExecutionVisits]])
      .flatMap(IO.fromEither)
      .map(visits => assertEquals(visits, None))
  }

  val expectedVisitsGhost: ExecutionVisits = ExecutionVisits.Ghost(
    cats.data.NonEmptyList.of(
      Visit.Ghost(
        id = Visit.Id(457L.refined),
        effectiveTime =
          Timestamp.unsafeFromLocalDateTime(LocalDateTime.of(2024, 2, 12, 17, 22, 6, 372335000)),
        interval = TimestampInterval
          .between(
            Timestamp.unsafeFromLocalDateTime(
              LocalDateTime.of(2024, 2, 12, 17, 22, 6, 937281000)
            ),
            Timestamp.unsafeFromLocalDateTime(LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000))
          )
          .some,
        atoms = List(
          AtomRecord.Ghost(
            id = Atom.Id.fromUuid(UUID.fromString("03e40772-09c1-443d-b4c8-b952995ad109")),
            description = NonEmptyString.unsafeFrom("Initial Acquisition").some,
            executionState = AtomExecutionState.NotStarted,
            interval = TimestampInterval
              .between(
                Timestamp.unsafeFromLocalDateTime(
                  LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                ),
                Timestamp.unsafeFromLocalDateTime(
                  LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                )
              )
              .some,
            sequenceType = SequenceType.Science,
            steps = List(
              StepRecord.Ghost(
                id = Step.Id.fromUuid(UUID.fromString("7adfa674-3753-4158-8dd8-cd08eddbb802")),
                executionState = StepExecutionState.NotStarted,
                interval = TimestampInterval
                  .between(
                    Timestamp.unsafeFromLocalDateTime(
                      LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                    ),
                    Timestamp.unsafeFromLocalDateTime(
                      LocalDateTime.of(2024, 2, 12, 17, 22, 7, 761573000)
                    )
                  )
                  .some,
                instrumentConfig = GhostDynamicConfig(
                  red = GhostDetector.Red(
                    GhostDetector(1000000.µsTimeSpan,
                                  1.refined,
                                  GhostBinning.OneByOne,
                                  GhostReadMode.Medium
                    )
                  ),
                  blue = GhostDetector.Blue(
                    GhostDetector(2000000.µsTimeSpan,
                                  1.refined,
                                  GhostBinning.OneByOne,
                                  GhostReadMode.Slow
                    )
                  ),
                  ifu1FiberAgitator = GhostIfu1FiberAgitator.Disabled,
                  ifu2FiberAgitator = GhostIfu2FiberAgitator.Disabled
                ),
                stepConfig = StepConfig.Science,
                telescopeConfig = TelescopeConfig(
                  offset = Offset(Offset.P.Zero, Offset.Q.Zero),
                  guiding = StepGuideState.Enabled,
                  purpose = OffsetPurpose.Object
                ),
                observeClass = ObserveClass.Science,
                qaState = none,
                datasets = Nil
              )
            )
          )
        )
      )
    )
  )

  test("Visits Ghost decoder") {
    jsonResult("/visitGhost.json")
      .map(_.hcursor.downField("observation").downField("execution"))
      .map(_.as[Option[ExecutionVisits]])
      .flatMap(IO.fromEither)
      .map(visits => assertEquals(visits, Some(expectedVisitsGhost)))
  }

  private def datasetJson(filename: String): Json =
    Json.obj(
      "id"        -> Json.fromString("d-1"),
      "index"     -> Json.fromInt(1),
      "filename"  -> Json.fromString(filename),
      "qaState"   -> Json.Null,
      "comment"   -> Json.Null,
      "interval"  -> Json.Null,
      "isWritten" -> Json.False
    )

  test("Dataset decoder keeps the file suffix") {
    List("S20270501S0001.fits", "S20270501S0001_001.fits", "S20270501S0001_12345.fits").foreach:
      filename =>
        assertEquals(datasetJson(filename).as[Dataset].map(_.filename.format), filename.asRight)
  }
}
