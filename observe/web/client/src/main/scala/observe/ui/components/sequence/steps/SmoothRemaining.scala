// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.steps

import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import japgolly.scalajs.react.*
import lucuma.core.util.TimeSpan
import lucuma.ui.reusability.given

import scala.concurrent.duration.*

/**
 * The time left of an exposure, counted down between the reports of the instrument so that it is
 * right at every moment.
 *
 * @param remaining
 *   the time left
 * @param total
 *   the time the exposure takes, which grows if the instrument reports more time left than expected
 */
case class SmoothRemaining(remaining: TimeSpan, total: TimeSpan):
  /** How far the exposure is, from 0 to 1. */
  val fraction: Double =
    if total.toMicroseconds > 0 then
      ((total -| remaining).toMicroseconds.toDouble / total.toMicroseconds).max(0.0).min(1.0)
    else 0.0

object SmoothRemaining:
  private val UpdatePeriodMicros: Long     = 50000 // Smoothing parameter
  private val UpdatePeriod: FiniteDuration = FiniteDuration(UpdatePeriodMicros, MICROSECONDS)
  private val UpdateTimeSpan: TimeSpan     = TimeSpan.unsafeFromMicroseconds(UpdatePeriodMicros)

  /**
   * @param total
   *   the time the exposure is expected to take
   * @param reported
   *   the time left as last reported by the instrument
   * @param isStatic
   *   whether the time is not running, as when paused
   * @param holdShown
   *   whether to keep what is shown when a report arrives
   */
  def useSmoothRemaining(
    total:     TimeSpan,
    reported:  Option[TimeSpan],
    isStatic:  Boolean,
    holdShown: Boolean
  ): HookResult[SmoothRemaining] =
    for
      remainingShown  <- useState(total)
      // If less than remainingShown, we keep the shown value until this one catches up
      remainingActual <- useRef(total)
      // In case the instrument reports a larger remaining time than the maximum, we adjust it.
      maxTime         <- useRef(total)
      _               <- // Smoothing effect
        useEffectStreamWithDeps(isStatic): isStatic =>
          Option
            .unless(isStatic):
              fs2.Stream
                .awakeEvery[IO](UpdatePeriod)
                .evalMap: _ =>
                  val newRemaining: TimeSpan = remainingActual.value -| UpdateTimeSpan
                  val newMaxTime: TimeSpan   =
                    if (remainingActual.value > maxTime.value) remainingActual.value
                    else maxTime.value
                  maxTime.setAsync(newMaxTime) >>
                    remainingActual.setAsync(newRemaining) >>
                    Option
                      .when(newRemaining < remainingShown.value):
                        remainingShown.setStateAsync(newRemaining)
                      .orEmpty
            .orEmpty
      _               <-
        useEffectWithDeps(reported):
          _.map: reportedRemaining =>
            remainingActual.setAsync(reportedRemaining) >>
              Option
                .when(reportedRemaining < remainingShown.value && !holdShown):
                  remainingShown.setStateAsync(reportedRemaining)
                .orEmpty
          .orEmpty
    yield SmoothRemaining(remainingShown.value, maxTime.value)
