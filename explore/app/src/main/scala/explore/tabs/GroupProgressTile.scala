// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.effect.IO
import cats.syntax.all.*
import crystal.react.hooks.*
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.Group
import explore.model.GroupList
import explore.model.GroupProgressDisplay.*
import explore.model.Observation
import explore.model.ObservationList
import explore.model.syntax.all.*
import explore.observationtree.GroupElementLink
import explore.observationtree.GroupStatusBadge
import explore.observationtree.MissMarker
import explore.observationtree.WaiverMarker
import explore.syntax.ui.*
import fs2.Stream
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.Site
import lucuma.core.model.Program
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupProgress
import lucuma.core.util.CalculatedValue
import lucuma.core.util.Timestamp
import lucuma.react.common.*
import lucuma.react.floatingui.syntax.*
import lucuma.react.primereact.ProgressBar

import scala.concurrent.duration.*

/** The status badge, waiver marker and miss marker of a group's Progress tile. */
case class GroupProgressTitle(group: Group) extends ReactFnProps(GroupProgressTitle)

object GroupProgressTitle
    extends ReactFnComponent[GroupProgressTitle](props =>
      props.group.progress
        .flatMap: calculated =>
          calculated.value.map: progress =>
            val badge = <.span(calculated.staleClass)(GroupStatusBadge(progress, showCount = false))
            <.span(ExploreStyles.GroupProgressTitle)(
              calculated.staleTooltip.fold[VdomNode](badge)(badge.withTooltip(_)),
              WaiverMarker(props.group.waiversInEffect.size),
              MissMarker(progress.permitted.size)
            ): VdomNode
        .getOrElse(EmptyVdom)
    )

/**
 * A group's progress: what its status means, whether an enclosing group makes it no longer needed
 * or schedulable, how many of its elements are complete, when the next one may be observed, the
 * violations that block it and the misses that don't, and its waivers.
 */
case class GroupProgressBody(
  group:        Group,
  progress:     CalculatedValue[Option[GroupProgress]],
  children:     List[Either[Observation, Group]],
  site:         Option[Site],
  programId:    Program.Id,
  observations: ObservationList,
  groups:       GroupList,
  canEdit:      Boolean
) extends ReactFnProps(GroupProgressBody.component)

object GroupProgressBody:
  // Keeps the countdown and the overdue time current.
  private val clock: Stream[IO, Timestamp] =
    Stream
      .fixedRateStartImmediately[IO](30.seconds)
      .evalMap(_ => IO.realTime.map(d => Timestamp.ofEpochMilli(d.toMillis)))
      .unNone

  private val TimingNote: String =
    "Observation timing windows and the program's active period also apply."

  private def countRow(progress: GroupProgress, children: List[Either[Observation, Group]]) =
    (progress.required, progress.count).mapN: (required, count) =>
      val completed = progress.completed.value
      val explained = countExplanation(progress, children)
      <.div(ExploreStyles.GroupProgressCount)(
        ProgressBar(
          value = 100.0 * completed.min(required.value) / required.value,
          showValue = false
        ),
        <.span(s"$count complete"),
        explained.map: e =>
          <.span(Icons.Info)
            .withTooltip(<.div(e.lines.toTagMod(using l => <.div(l))))
      )

  private def windowText(view: NextWindowView, site: Option[Site], now: Timestamp): String =
    def withHint(t: Timestamp): String =
      formatTimestamp(t, site) + relativeHint(t, now).foldMap(h => s", $h")

    view match
      case NextWindowView.Target(start, end, notStrict) =>
        val range = end.fold(s"after ${withHint(start)}")(e =>
          s"${withHint(start)} – ${formatTimestamp(e, site)}"
        )
        s"Target window: $range${if notStrict then " (not strict)" else ""}"
      case NextWindowView.Overdue(by, until)            =>
        val overdue = s"Overdue by ${formatDuration(by)}"
        until match
          case None               => s"$overdue (can still be observed)"
          case Some(u) if u > now => s"$overdue (can still be observed until ${withHint(u)})"
          case Some(_)            => overdue
      case NextWindowView.DueBy(end)                    =>
        s"Next observation due by ${withHint(end)}, sooner than the requested minimum interval."
      case NextWindowView.PossibleFrom(start)           =>
        s"Next observation possible from ${withHint(start)}, later than the requested maximum interval."

  private def nextWindow(
    progress: GroupProgress,
    site:     Option[Site],
    now:      Timestamp
  ): Option[VdomNode] =
    progress match
      case GroupProgress.Ongoing(_, _, Some(window), _, _) =>
        val view   = NextWindowView(window, now)
        val endsIn = view.endsIn(now)
        <.div(
          ExploreStyles.GroupNextWindow |+|
            ExploreStyles.GroupNextWindowWarning.when_(endsIn.isDefined)
        )(
          Icons.Clock,
          <.div(
            <.div(
              windowText(view, site, now),
              endsIn.map(d => <.strong(s" · ends in ${formatDuration(d)}"))
            ),
            <.div(ExploreStyles.GroupNextWindowNote, TimingNote)
          )
        ).some
      case _                                               => none

  private val component =
    ScalaFnComponent[GroupProgressBody]: props =>
      for now <- useStreamOnMount(clock)
      yield props.progress.value
        .map: progress =>
          val elements                                 = GroupPanel.Elements(props.programId, props.observations, props.groups)
          val blocking: List[GroupConstraintViolation] = progress match
            case p: GroupProgress.Unschedulable => p.violations.toList
            case _                              => Nil
          val violations: VdomNode                     =
            if blocking.isEmpty && progress.permitted.isEmpty then EmptyVdom
            else
              GroupViolations(
                props.group,
                blocking,
                progress.permitted,
                elements,
                props.canEdit,
                props.progress.isStale
              )
          // Informational only: while the standing is being recalculated it's dimmed, never shown
          // as disagreeing with the progress, which stays authoritative for the group itself.
          val standing: Option[VdomNode]               =
            props.group.standing.flatMap: cv =>
              ancestorStanding(props.group, cv.value).map: a =>
                <.div(
                  ExploreStyles.GroupAncestorStanding,
                  if a.complete then ExploreStyles.GroupAncestorStandingComplete
                  else ExploreStyles.GroupAncestorStandingUnschedulable,
                  cv.staleClass
                )(
                  if a.complete then Icons.CircleCheck else Icons.Ban,
                  <.span(
                    a.before,
                    GroupElementLink(
                      props.programId,
                      a.groupId.asLeft,
                      props.observations,
                      props.groups
                    ),
                    a.after
                  )
                ).withOptionalTooltip(cv.staleTooltip)
          <.div(ExploreStyles.GroupProgressTile, props.progress.staleClass)(
            <.div(
              progress.explanation,
              progress match
                case _: GroupProgress.Unschedulable => " See the violations below."
                case _                              => ""
            ),
            standing,
            countRow(progress, props.children),
            now.toOption.flatMap(nextWindow(progress, props.site, _)),
            violations,
            Option
              .when(props.group.waivers.nonEmpty):
                GroupWaivers(
                  props.group,
                  progress,
                  elements,
                  props.canEdit,
                  props.progress.isStale
                ).withKey(props.group.id.toString).toUnmounted
              .whenDefined
          ): VdomNode
        .getOrElse(EmptyVdom)
