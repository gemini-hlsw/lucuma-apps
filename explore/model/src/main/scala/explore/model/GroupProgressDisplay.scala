// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.model.ObservingNight
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress

import java.time.LocalDate
import java.time.format.DateTimeFormatter

/**
 * How a group's progress, waivers and nights are described wherever they are shown, so that they
 * read the same in every component. The status labels are the `Display[GroupStatus]` in `display`.
 */
object GroupProgressDisplay:

  private val YearMonthDay: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy MMM d")
  private val MonthDay: DateTimeFormatter     = DateTimeFormatter.ofPattern("MMM d")

  extension (progress: GroupProgress)

    /** The number of elements the group requires, for every status but empty. */
    def required: Option[PosInt] =
      progress match
        case GroupProgress.Empty            => None
        case p: GroupProgress.Pending       => Some(p.required)
        case p: GroupProgress.Ongoing       => Some(p.required)
        case p: GroupProgress.Complete      => Some(p.required)
        case p: GroupProgress.Unschedulable => Some(p.required)

    /** Complete out of required, as "2 / 3". None for an empty group, which has no count. */
    def count: Option[String] =
      required.map(r => s"${progress.completed.value} / ${r.value}")

    /** What the status means for this group. */
    def explanation: String =
      progress match
        case GroupProgress.Empty            =>
          "Nothing to observe. Inactive observations, daytime calibrations and empty subgroups don't count."
        case _: GroupProgress.Pending       =>
          "Nothing has started executing yet."
        case p: GroupProgress.Ongoing       =>
          s"${p.completed.value} of ${p.required.value} complete."
        case _: GroupProgress.Complete      =>
          "Enough elements are complete and every constraint is met. Remaining observations are no longer needed."
        case _: GroupProgress.Unschedulable =>
          "This group can't be completed without action. See the violations below."

  /**
   * Whether a waiver only acknowledges a miss that the group's own settings already let pass: an
   * interval miss in a group whose intervals aren't strict. Making the group strict turns it into a
   * real waiver.
   */
  def isAcknowledgement(waiver: GroupConstraintWaiver, strictIntervals: Boolean): Boolean =
    !strictIntervals && isIntervalMiss(waiver.violation)

  private def isIntervalMiss(violation: GroupConstraintViolation.Waivable): Boolean =
    violation match
      case GroupConstraintViolation.Waivable.MinimumInterval(_) => true
      case GroupConstraintViolation.Waivable.MaximumInterval(_) => true
      case _                                                    => false

  /** The group's waivers in effect, leaving out acknowledgements. */
  def waiversInEffect(
    progress:        GroupProgress,
    strictIntervals: Boolean
  ): List[GroupConstraintWaiver] =
    progress.waived.filterNot(isAcknowledgement(_, strictIntervals))

  extension (group: Group)

    /** The group's latest calculated progress, if the ODB has calculated it. */
    def currentProgress: Option[GroupProgress] =
      group.progress.flatMap(_.value)

    /** The group's waivers in effect, leaving out acknowledgements. */
    def waiversInEffect: List[GroupConstraintWaiver] =
      currentProgress.foldMap(GroupProgressDisplay.waiversInEffect(_, group.strictIntervals))

  /**
   * A night as its site and its two dates, for example "Gemini North, night of 2026 Nov 20–21". The
   * night's date is the one on which it ends.
   */
  def formatNight(night: ObservingNight): String =
    val end: LocalDate   = night.toLocalDate
    val start: LocalDate = end.minusDays(1)
    val endText: String  =
      if start.getYear =!= end.getYear then end.format(YearMonthDay)
      else if start.getMonthValue =!= end.getMonthValue then end.format(MonthDay)
      else end.getDayOfMonth.toString
    s"${night.site.longName}, night of ${start.format(YearMonthDay)}–$endText"
