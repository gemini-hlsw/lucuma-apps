// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.data.NonEmptyList
import cats.data.NonEmptyMap
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.ScorpioFilter
import lucuma.core.enums.ScorpioVisReadoutMode
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.schemas.model.ObservingMode

/**
 * The science steps of one SCORPIO block, laid out on a shared clock that starts at zero. Every
 * step starts at the same time on all channels, when the slowest channel of the previous step ends.
 * Telescope offsets between steps take no time here.
 */
final case class ScorpioBlockTimeline(steps: NonEmptyList[ScorpioBlockTimeline.Step]) derives Eq:
  val duration: TimeSpan = steps.last.end

  def segments(channel: ScorpioFilter): List[ScorpioBlockTimeline.Segment] =
    steps.toList.flatMap(_.segments.filter(_.channel === channel))

object ScorpioBlockTimeline:
  // Mirrors the placeholder `scorpio_write` time estimate of the ODB (lucuma-odb#3389).
  val WriteTime: TimeSpan = TimeSpan.fromSecondsBounded(10)

  val ReadoutTime: TimeSpan = ScorpioVisReadoutMode.Default.longSlitReadoutTime

  enum SegmentKind(val tag: String) derives Enumerated:
    case Science extends SegmentKind("science")
    case Readout extends SegmentKind("readout")
    case Write   extends SegmentKind("write")

  /** Exposure time and number of exposures a channel takes in every step. */
  final case class Exposures(time: TimeSpan, count: PosInt) derives Eq:
    def duration(readout: TimeSpan, write: TimeSpan): TimeSpan =
      (time +| readout +| write) *| count.value

  object Exposures:
    def fromExposureTimeMode(etm: ExposureTimeMode): Option[Exposures] =
      ExposureTimeMode.timeAndCount.getOption(etm).map(tc => Exposures(tc.time, tc.count))

  /** One piece of an exposure. `exposureIndex` is zero based, out of `exposureCount`. */
  final case class Segment(
    channel:       ScorpioFilter,
    stepIndex:     Int,
    exposureIndex: Int,
    exposureCount: PosInt,
    kind:          SegmentKind,
    start:         TimeSpan,
    end:           TimeSpan
  ) derives Eq:
    val duration: TimeSpan = end -| start

  final case class Step(
    index:    Int,
    start:    TimeSpan,
    end:      TimeSpan,
    segments: List[Segment]
  ) derives Eq:
    val duration: TimeSpan = end -| start

  def apply(
    exposures: NonEmptyMap[ScorpioFilter, Exposures],
    stepCount: PosInt,
    readout:   TimeSpan = ReadoutTime,
    write:     TimeSpan = WriteTime
  ): ScorpioBlockTimeline =
    val channels: List[(ScorpioFilter, Exposures)] = exposures.toSortedMap.toList

    val stepDuration: TimeSpan =
      channels.map(_._2.duration(readout, write)).maximumOption.orEmpty

    ScorpioBlockTimeline:
      NonEmptyList(0, List.range(1, stepCount.value)).map: index =>
        val start: TimeSpan = stepDuration *| index
        Step(
          index,
          start,
          start +| stepDuration,
          channels.flatMap: (channel, exp) =>
            channelSegments(channel, exp, index, start, readout, write)
        )

  /** None when a channel is not in time and count mode, as its exposures are then unknown. */
  def fromExposureTimeModes(
    g:         ExposureTimeMode,
    r:         ExposureTimeMode,
    i:         ExposureTimeMode,
    z:         ExposureTimeMode,
    stepCount: PosInt
  ): Option[ScorpioBlockTimeline] =
    (Exposures.fromExposureTimeMode(g),
     Exposures.fromExposureTimeMode(r),
     Exposures.fromExposureTimeMode(i),
     Exposures.fromExposureTimeMode(z)
    ).mapN: (g, r, i, z) =>
      ScorpioBlockTimeline(
        NonEmptyMap.of(
          ScorpioFilter.G -> g,
          ScorpioFilter.R -> r,
          ScorpioFilter.I -> i,
          ScorpioFilter.Z -> z
        ),
        stepCount
      )

  def fromMode(mode: ObservingMode.ScorpioLongSlit): Option[ScorpioBlockTimeline] =
    fromExposureTimeModes(
      mode.g,
      mode.r,
      mode.i,
      mode.z,
      PosInt.unsafeFrom(mode.telescopeConfigs.specs.length)
    )

  /** One step: imaging offset positions are not counted. */
  def fromMode(mode: ObservingMode.ScorpioImaging): Option[ScorpioBlockTimeline] =
    fromExposureTimeModes(mode.g, mode.r, mode.i, mode.z, PosInt.unsafeFrom(1))

  private def channelSegments(
    channel:   ScorpioFilter,
    exposures: Exposures,
    stepIndex: Int,
    stepStart: TimeSpan,
    readout:   TimeSpan,
    write:     TimeSpan
  ): List[Segment] =
    val kinds: List[(SegmentKind, TimeSpan)] =
      List(
        SegmentKind.Science -> exposures.time,
        SegmentKind.Readout -> readout,
        SegmentKind.Write   -> write
      )

    List
      .range(0, exposures.count.value)
      .flatMap(exposureIndex => kinds.map(exposureIndex -> _))
      .mapAccumulate(stepStart):
        case (start, (exposureIndex, (kind, duration))) =>
          val end: TimeSpan = start +| duration
          end -> Segment(channel, stepIndex, exposureIndex, exposures.count, kind, start, end)
      ._2
