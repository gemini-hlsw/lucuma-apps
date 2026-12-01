// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.TimingWindowInclusion
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp

import java.time.LocalDateTime

trait TimingWindowTestHelpers:
  val Include = TimingWindowInclusion.Include
  val Exclude = TimingWindowInclusion.Exclude

  def ts(s: String): Timestamp =
    Timestamp.unsafeFromLocalDateTime(LocalDateTime.parse(s.replace(' ', 'T')))

  def seconds(s: BigDecimal): TimeSpan = TimeSpan.fromSeconds(s).get

  def hours(h: BigDecimal): TimeSpan = seconds(h * 3600)

  def minutes(m: BigDecimal): TimeSpan = seconds(m * 60)

  val Sidereal: TimeSpan = seconds(BigDecimal("86164.09"))

  def forever(start: String, inclusion: TimingWindowInclusion = Include): TimingWindow =
    TimingWindow(inclusion, ts(start), none)

  def through(
    start:     String,
    end:       String,
    inclusion: TimingWindowInclusion = Include
  ): TimingWindow =
    TimingWindow(inclusion, ts(start), TimingWindowEnd.At(ts(end)).some)

  def single(
    start:     String,
    duration:  TimeSpan,
    inclusion: TimingWindowInclusion = Include
  ): TimingWindow =
    TimingWindow(inclusion, ts(start), TimingWindowEnd.After(duration, none).some)

  def repeating(
    start:     String,
    duration:  TimeSpan,
    times:     Option[Int],
    period:    TimeSpan,
    inclusion: TimingWindowInclusion = Include
  ): TimingWindow =
    TimingWindow(
      inclusion,
      ts(start),
      TimingWindowEnd
        .After(duration, TimingWindowRepeat(period, times.map(PosInt.unsafeFrom)).some)
        .some
    )
