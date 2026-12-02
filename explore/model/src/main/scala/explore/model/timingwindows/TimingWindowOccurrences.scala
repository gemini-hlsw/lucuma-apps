// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.syntax.all.*
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp

import java.time.Instant

/**
 * The windows a repeating timing window generates. `count` and `last` are `None` when they are
 * unbounded. When `limitedBy` is set, the window repeats forever and only the windows starting
 * before that time are counted.
 */
final case class TimingWindowOccurrences(
  count:     Option[Long],
  first:     Timestamp,
  last:      Option[Timestamp],
  limitedBy: Option[Timestamp]
)

object TimingWindowOccurrences:
  private val MicrosPerSecond: BigInt = BigInt(1_000_000)

  // `start` plus `micros`, if the result is a valid Timestamp.
  private def plusMicros(start: Timestamp, micros: BigInt): Option[Timestamp] =
    val total   = BigInt(start.epochSecond) * MicrosPerSecond + start.µs + micros
    val (s, µs) = total /% MicrosPerSecond
    Option
      .when(s.isValidLong)(s.toLong)
      .flatMap(s => Either.catchNonFatal(Instant.ofEpochSecond(s, (µs * 1000).toLong)).toOption)
      .flatMap(Timestamp.fromInstant)

  /**
   * The occurrences of a repeating window, or `None` for a window that does not repeat. A window
   * that repeats forever is counted up to `limit`, exclusive, when one is given.
   */
  def of(tw: TimingWindow, limit: Option[Timestamp]): Option[TimingWindowOccurrences] =
    tw.end match
      case Some(TimingWindowEnd.After(_, Some(TimingWindowRepeat(period, times)))) =>
        val p = BigInt(period.toMicroseconds)
        times match
          case Some(n) =>
            TimingWindowOccurrences(
              (n.value.toLong + 1).some,
              tw.start,
              plusMicros(tw.start, p * n.value),
              none
            ).some
          case None    =>
            limit match
              case Some(l) if l > tw.start =>
                val k = (BigInt(TimeSpan.between(tw.start, l).toMicroseconds) - 1) / p
                TimingWindowOccurrences((k + 1).toLong.some,
                                        tw.start,
                                        plusMicros(tw.start, p * k),
                                        l.some
                ).some
              case Some(l)                 =>
                TimingWindowOccurrences(0L.some, tw.start, none, l.some).some
              case None                    =>
                TimingWindowOccurrences(none, tw.start, none, none).some
      case _                                                                       => none
