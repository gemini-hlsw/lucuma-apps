// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.data.NonEmptySet
import cats.syntax.all.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.Group
import explore.model.GroupProgressDisplay.*
import explore.model.enums.GroupWarning
import explore.syntax.ui.*
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.group.GroupProgress
import lucuma.core.util.CalculatedValue
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Tooltip
import lucuma.react.primereact.tooltip.*
import lucuma.ui.primereact.*

/**
 * A group's node in the observation tree: its kind and name, then its progress status, waivers in
 * effect and misses that don't block it, with its warnings and actions on the right.
 *
 * @param progress
 *   the group's calculated progress, or None for a system group, one not calculated yet, or one
 *   whose progress isn't expected yet
 * @param firstViolation
 *   the message of the first violation, for an unschedulable group
 * @param elements
 *   how many elements the group has, shown after its kind in place of its progress, or None when
 *   its progress is shown
 */
case class GroupBadge(
  group:          Group,
  warnings:       Option[NonEmptySet[GroupWarning]],
  selected:       Boolean,
  onClickCB:      ReactMouseEvent => Callback,
  href:           String,
  deleteCB:       Callback,
  cloneCB:        Option[Callback] = none,
  isEmpty:        Boolean,
  readonly:       Boolean,
  progress:       Option[CalculatedValue[GroupProgress]] = none,
  firstViolation: Option[String] = none,
  elements:       Option[Int] = none
) extends ReactFnProps(GroupBadge.component):
  val isDisabled: Boolean = readonly || group.system

object GroupBadge:
  private type Props = GroupBadge

  private def progressTooltip(
    calculated:      CalculatedValue[GroupProgress],
    waiversInEffect: Int,
    firstViolation:  Option[String]
  ): VdomNode =
    val progress                     = calculated.value
    val violations: Option[VdomNode] =
      progress match
        case p: GroupProgress.Unschedulable =>
          <.div(
            <.strong(violationsText(p.violations.length)),
            firstViolation.map(m => <.div(ExploreStyles.GroupBadgeTooltipDetail, m))
          ).some
        case _                              => none
    <.div(ExploreStyles.GroupBadgeTooltip)(
      <.strong(progress.statusInWords),
      violations.whenDefined,
      <.div(ExploreStyles.GroupBadgeTooltipDetail, waiversInEffectText(waiversInEffect))
        .when(waiversInEffect > 0),
      <.div(ExploreStyles.GroupBadgeTooltipDetail, missesText(progress.permitted.size))
        .when(progress.permitted.nonEmpty),
      calculated.staleTooltip.map(<.div(ExploreStyles.GroupBadgeTooltipDetail, _)).whenDefined
    )

  private val component = ScalaFnComponent[Props]: props =>
    val group = props.group
    val name  = group.name.foldMap(_.value.toLowerCase())

    val warningIcon = props.warnings.map(nes =>
      <.span(Icons.MissingInfoIcon)
        .withTooltip(
          content =
            if (nes.length === 1) nes.head.shortMsg
            else
              <.ul(nes.toList.toTagMod(using w => <.li(w.shortMsg))),
          position = Tooltip.Position.Top
        )
    )

    val deleteButton =
      <.span(
        Button(
          text = true,
          clazz = ExploreStyles.DeleteButton,
          icon = Icons.Trash,
          tooltip = "Delete",
          onClickE = e => e.preventDefaultCB *> e.stopPropagationCB *> props.deleteCB,
          disabled = !props.isEmpty
        ).small
          // Tooltip is shown only if the group is not empty
      ).withTooltipUnless(props.isEmpty, "Empty group before deleting", Tooltip.Position.Right.some)
        // Completely hidden when disabled
        .unless(props.isDisabled)

    val duplicateButton: TagMod =
      Button(
        text = true,
        clazz = ExploreStyles.ObsCloneButton,
        icon = Icons.Clone,
        tooltip = "Duplicate",
        onClickE = e => e.preventDefaultCB *> e.stopPropagationCB *> props.cloneCB.getOrEmpty
      ).withMods(testId := "explore-group-badge-duplicate").small.unless(props.isDisabled)

    val status: Option[VdomNode] =
      props.progress.map: calculated =>
        val waiversInEffect = group.waiversInEffect.size
        <.span(ExploreStyles.GroupBadgeStatus, calculated.staleClass)(
          GroupStatusBadge(calculated.value),
          WaiverMarker(waiversInEffect),
          MissMarker(calculated.value.permitted.size)
        ).withTooltip(
          content = progressTooltip(calculated, waiversInEffect, props.firstViolation),
          position = Tooltip.Position.Right,
          clazz = ExploreStyles.GroupBadgeTooltipPanel
        )

    <.a(
      ExploreStyles.ObsTreeGroupLeaf |+| ExploreStyles.SelectedGroupItem.when_(props.selected),
      ^.id        := show"obs-group-${group.id}",
      ^.draggable := false,
      ^.onClick ==> props.onClickCB,
      ^.href      := props.href
    )(
      <.div(ExploreStyles.GroupBadgeLeft)(
        <.div(ExploreStyles.GroupBadgeTitle)(
          <.span(
            if group.system then "" else if group.isAnd then "AND" else "OR",
            props.elements.map(n => <.span(ExploreStyles.GroupBadgeCount, group.elementCount(n)))
          ),
          group.name.map(n => <.em(n.value))
        ).withTooltip(content = group.id.show, position = Tooltip.Position.Right),
        status
      ),
      <.div(
        ExploreStyles.GroupBadgeRight,
        warningIcon,
        props.cloneCB.whenDefined(using _ => duplicateButton),
        deleteButton,
        NonEmptyString
          .from(s"groups/system-$name.md")
          .toOption
          .map(HelpIcon(_))
          .when(group.system)
      )
    )
