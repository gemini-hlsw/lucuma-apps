// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import explore.model.display.given
import lucuma.core.enums.GroupStandingStatus
import lucuma.core.enums.GroupStatus
import lucuma.core.enums.ObservationQaState
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.Site
import lucuma.core.model.ObservingNight
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.core.model.group.GroupStanding
import lucuma.core.model.group.GroupWindow
import lucuma.core.syntax.display.*
import lucuma.core.util.Timestamp

import java.time.Duration
import java.time.Instant
import java.time.LocalDate
import java.time.ZoneOffset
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
        case _: GroupProgress.Empty         => None
        case p: GroupProgress.Pending       => Some(p.required)
        case p: GroupProgress.Ongoing       => Some(p.required)
        case p: GroupProgress.Complete      => Some(p.required)
        case p: GroupProgress.Unschedulable => Some(p.required)

    /** Complete out of required, as "2 / 3". None for an empty group, which has no count. */
    def count: Option[String] =
      required.map(r => s"${progress.completed.value} / ${r.value}")

    /** The status and its count in words, as "Can't complete · 2 of 3 complete". */
    def statusInWords: String =
      progress.status.shortName +
        required.foldMap(r => s" · ${progress.completed.value} of ${r.value} complete")

    /** What the status means for this group. */
    def explanation: String =
      progress match
        case p: GroupProgress.Empty         =>
          if p.waived.isEmpty then
            "Nothing to observe. Inactive observations, daytime calibrations and empty subgroups don't count."
          else
            "Nothing left to observe. Every element was rejected in QA, and the rejections are waived."
        case _: GroupProgress.Pending       =>
          "Nothing has started executing yet."
        case p: GroupProgress.Ongoing       =>
          s"${p.completed.value} of ${p.required.value} complete."
        case _: GroupProgress.Complete      =>
          "Enough elements are complete and every constraint is met. Remaining observations are no longer needed."
        case _: GroupProgress.Unschedulable =>
          "This group can't be completed without action."

  /** A number of violations, as "1 violation" or "2 violations". */
  def violationsText(n: Int): String =
    if n === 1 then "1 violation" else s"$n violations"

  /** A number of waivers in effect, as "1 waiver in effect" or "2 waivers in effect". */
  def waiversInEffectText(n: Int): String =
    if n === 1 then "1 waiver in effect" else s"$n waivers in effect"

  /**
   * A number of misses the group's settings let pass, as "1 interval miss recorded, not blocking".
   * For now only interval misses can be.
   */
  def missesText(n: Int): String =
    if n === 1 then "1 interval miss recorded, not blocking"
    else s"$n interval misses recorded, not blocking"

  /**
   * A group's standing when an enclosing group decides it, as text with that group shown between
   * `before` and `after`, so that it can be a link.
   *
   * @param complete
   *   whether the deciding group is complete, rather than unschedulable
   */
  case class AncestorStanding(
    before:   String,
    groupId:  Group.Id,
    after:    String,
    complete: Boolean
  )

  /**
   * What `standing` says about `group` when a group enclosing it decides it, for example "No longer
   * needed: parent group Pairs is complete." None when it's viable, or when the group decides it
   * itself: its own progress already says so.
   */
  def ancestorStanding(group: Group, standing: GroupStanding): Option[AncestorStanding] =
    standing.decidingGroup
      .filterNot(_ === group.id)
      .map: deciding =>
        val kind     = if group.parentId.contains_(deciding) then "parent" else "enclosing"
        val complete = standing.status === GroupStandingStatus.Complete
        if complete then
          AncestorStanding(s"No longer needed: $kind group ", deciding, " is complete.", true)
        else
          AncestorStanding(
            s"No longer schedulable: $kind group ",
            deciding,
            " can't be completed.",
            false
          )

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

  private val UtcDateTime: DateTimeFormatter   = DateTimeFormatter.ofPattern("yyyy MMM d HH:mm")
  private val LocalDateTime: DateTimeFormatter = DateTimeFormatter.ofPattern("MMM d HH:mm")

  /**
   * A duration by its two largest units, for example "8 d 3 h", "3 h 20 min" or "45 min", leaving
   * out a second unit that is zero. Less than a minute is "< 1 min".
   */
  def formatDuration(duration: Duration): String =
    val minutes = duration.toMinutes
    if minutes < 1 then "< 1 min"
    else
      List(minutes / 1440 -> "d", (minutes % 1440) / 60 -> "h", minutes % 60 -> "min")
        .dropWhile(_._1 === 0L)
        .take(2)
        .filter(_._1 > 0L)
        .map((n, unit) => s"$n $unit")
        .mkString(" ")

  /**
   * The site's time zone abbreviation at an instant: HST for Gemini North, which has no daylight
   * saving time, and CLT or CLST for Gemini South. They are spelled out because the zone names
   * available to Scala.js aren't reliable.
   */
  def zoneAbbreviation(site: Site, instant: Instant): String =
    site match
      case Site.GN => "HST"
      case Site.GS =>
        if site.timezone.getRules.isDaylightSavings(instant) then "CLST" else "CLT"

  /**
   * A time in UTC, followed by the site's local time when there is a site, for example "2026 Nov 22
   * 06:30 UTC (Nov 21 20:30 HST)".
   */
  def formatTimestamp(timestamp: Timestamp, site: Option[Site]): String =
    val instant = timestamp.toInstant
    val utc     = s"${instant.atZone(ZoneOffset.UTC).format(UtcDateTime)} UTC"
    site.fold(utc): s =>
      s"$utc (${instant.atZone(s.timezone).format(LocalDateTime)} ${zoneAbbreviation(s, instant)})"

  /** How long until a time, as "in 3 h 20 min", or None if it has already passed. */
  def relativeHint(timestamp: Timestamp, now: Timestamp): Option[String] =
    Option.when(timestamp > now)(
      s"in ${formatDuration(Duration.between(now.toInstant, timestamp.toInstant))}"
    )

  /** A window's end, or None when nothing limits it. */
  private def windowEnd(end: Timestamp): Option[Timestamp] =
    Option.unless(end === Timestamp.Max)(end)

  /** What to say about when the next element of an ongoing group may be observed. */
  enum NextWindowView:

    /**
     * The element should start after `start` and finish by `end`, if there is one. When the window
     * is `notStrict`, observing outside it records a miss but doesn't block the group.
     */
    case Target(start: Timestamp, end: Option[Timestamp], notStrict: Boolean)

    /**
     * The target window ended `by` ago. The element can still be observed, until `until` if
     * something limits it.
     */
    case Overdue(by: Duration, until: Option[Timestamp])

    /**
     * There is no target window, because the element must finish by `end`, sooner than the minimum
     * interval allows.
     */
    case DueBy(end: Timestamp)

    /**
     * There is no target window, because the element can't start before `start`, later than the
     * maximum interval allows.
     */
    case PossibleFrom(start: Timestamp)

    /** The time left before the window ends, when that's less than a day. */
    def endsIn(now: Timestamp): Option[Duration] =
      val end = this match
        case NextWindowView.Target(_, end, _) => end
        case NextWindowView.DueBy(end)        => end.some
        case NextWindowView.Overdue(_, until) => until
        case _                                => none
      end
        .map(e => Duration.between(now.toInstant, e.toInstant))
        .filter(d => !d.isNegative && d.compareTo(Duration.ofDays(1)) < 0)

  object NextWindowView:

    /** What to say about a group's next window at `now`. */
    def apply(window: GroupWindow, now: Timestamp): NextWindowView =
      window.preferred match
        case Some(preferred) =>
          windowEnd(preferred.end) match
            case Some(end) if now > end =>
              Overdue(
                Duration.between(end.toInstant, now.toInstant),
                windowEnd(window.allowed.end)
              )
            case end                    =>
              Target(preferred.start, end, preferred =!= window.allowed)
        case None            =>
          windowEnd(window.allowed.end).fold(PossibleFrom(window.allowed.start))(DueBy(_))

  /**
   * Why the number of complete elements a user sees among a group's children differs from the
   * number that count toward the group.
   *
   * @param visible
   *   the children that look complete: completed observations, other than daytime calibrations, and
   *   complete subgroups
   * @param completed
   *   the number that count toward the group
   * @param rejected
   *   the completed observations that don't count because they were rejected in QA
   * @param waived
   *   those of the rejected observations whose rejection is waived, so that the group no longer
   *   needs them
   * @param other
   *   whether QA rejections don't account for the whole difference: completions out of order, after
   *   the group was complete, or of observations marked complete without being observed, don't
   *   count either
   */
  case class CountExplanation(
    visible:   Int,
    completed: Int,
    rejected:  List[(Observation, ObservationQaState)],
    waived:    Set[Observation.Id],
    other:     Boolean
  ):
    def lines: List[String] =
      val summary       = s"$visible complete; $completed count toward the group."
      val rejectedLines = rejected.map: (obs, state) =>
        val name   = obs.reference.fold(obs.id.show)(_.label)
        val reason = s"rejected in QA (${state.name})"
        if waived.contains(obs.id) then
          s"$name doesn't count: $reason, and waived, so the group no longer needs it."
        else s"$name doesn't count: $reason."
      val otherLine     =
        Option.when(other)(
          "Some completions don't count: out of order, after the group was complete, or marked complete without being observed."
        )
      (summary :: rejectedLines) ++ otherLine.toList

  // The ODB leaves daytime calibrations out of their group, since they may be taken on another day.
  private def isDayCalibration(obs: Observation): Boolean =
    obs.calibrationRole.exists(_.observeClass === ObserveClass.DayCal)

  private val RejectedQaStates: Set[ObservationQaState] =
    Set(ObservationQaState.Usable, ObservationQaState.Fail)

  /**
   * Why the count of a group's complete elements differs from what its children show, if it does.
   */
  def countExplanation(
    progress: GroupProgress,
    children: List[Either[Observation, Group]]
  ): Option[CountExplanation] =
    val completedObs: List[Observation] = children.collect:
      case Left(obs) if obs.isCompleted && !isDayCalibration(obs) => obs
    val completeSubgroups: Int          = children.count:
      case Right(g) => g.currentProgress.exists(_.status === GroupStatus.Complete)
      case Left(_)  => false
    val rejected                        =
      completedObs.flatMap(obs => obs.qa.state.filter(RejectedQaStates.contains).map(obs -> _))
    val waived: Set[Observation.Id]     = progress.waived
      .map(_.violation)
      .collect:
        case GroupConstraintViolation.Waivable.RejectedElement(Right(oid)) => oid
      .toSet
    val visible                         = completedObs.size + completeSubgroups
    val completed                       = progress.completed.value
    Option.when(visible =!= completed || rejected.nonEmpty)(
      CountExplanation(visible, completed, rejected, waived, visible - rejected.size =!= completed)
    )
