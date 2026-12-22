// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.Group
import explore.model.GroupViolationDisplay.*
import explore.services.OdbAdaptedError
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.core.model.group.GroupViolationView
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Dialog
import lucuma.react.primereact.Message
import lucuma.refined.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given

/**
 * The violations that block a group, then the misses its settings let pass (`permitted`), each in
 * the order the ODB gives them. A violation offers Waive… when it can be waived and the user may
 * edit the group, or How to fix when it can't be waived. A permitted miss offers Acknowledge…,
 * which waives it in the dialog's acknowledge form. A waivable violation's hint, which is advice on
 * waiving, is shown only to users who may edit the group. Waive… and Acknowledge…, and the dialog's
 * confirm button, are disabled while the list is stale, since the violation they show may already
 * be gone.
 */
case class GroupViolations(
  group:      Group,
  violations: List[GroupConstraintViolation],
  permitted:  List[Waivable],
  elements:   GroupPanel.Elements,
  canEdit:    Boolean,
  stale:      Boolean
) extends ReactFnProps(GroupViolations.component)

object GroupViolations:
  private type Props = GroupViolations

  private case class Row(
    list:        Props,
    view:        GroupViolationView,
    acknowledge: Boolean,
    onWaive:     Waivable => Callback
  ) extends ReactFnProps(Row.component)

  private object Row:
    val component = ScalaFnComponent[Row]: p =>
      for showFix <- useStateView(false)
      yield
        val action: TagMod =
          p.view.waivable match
            case Some(w) =>
              Button(
                label = if p.acknowledge then "Acknowledge…" else "Waive…",
                icon = if p.acknowledge then Icons.Eye else Icons.Shield,
                disabled = p.list.stale,
                onClick = p.onWaive(w)
              ).small.compact.when(p.list.canEdit)
            case None    =>
              p.view.howToFix
                .map: _ =>
                  Button(
                    label = "How to fix",
                    icon = if showFix.get then Icons.ChevronDown else Icons.ChevronRight,
                    text = true,
                    onClick = showFix.mod(!_)
                  ).small.compact
                .whenDefined

        <.li(ExploreStyles.GroupViolation)(
          <.div(ExploreStyles.GroupViolationMessage)(p.list.elements.message(p.view), action),
          p.view.hint
            .filter(_ => p.list.canEdit)
            .map(h => <.div(ExploreStyles.GroupViolationNote, h)),
          p.view.howToFix
            .filter(_ => showFix.get)
            .map(f => <.div(ExploreStyles.GroupViolationNote, f))
        )

  /** The Waive dialog, in its acknowledge form for a permitted miss. */
  private case class WaiveDialog(
    list:        Props,
    view:        GroupViolationView,
    waivable:    Waivable,
    acknowledge: Boolean,
    onClose:     Callback
  ) extends ReactFnProps(WaiveDialog.component)

  private object WaiveDialog:
    val component = ScalaFnComponent[WaiveDialog]: p =>
      for
        ctx    <- useGivenContext(AppContext)
        reason <- useStateView("")
        error  <- useStateView(none[String])
        busy   <- useStateView(false)
      yield
        import ctx.given

        val waive: Callback =
          (busy.async.set(true) >> error.async.set(none) >>
            ctx.odbApi
              .waiveGroupConstraint(
                p.list.group.id,
                p.waivable,
                NonEmptyString.from(reason.get.trim).toOption
              )
              .flatMap(_ => p.onClose.to[IO])
              .handleErrorWith(t =>
                error.async.set(
                  OdbAdaptedError
                    .message(t)
                    .getOrElse(
                      if p.acknowledge then "The miss couldn't be acknowledged."
                      else "The violation couldn't be waived."
                    )
                    .some
                )
              )
              .guarantee(busy.async.set(false))).runAsync

        val element: String =
          p.view.element.foldMap(p.list.elements.label)

        val footer = React.Fragment(
          Button(
            label = "Cancel",
            icon = Icons.Close,
            severity = Button.Severity.Secondary,
            disabled = busy.get,
            onClick = p.onClose
          ).small,
          Button(
            label = if p.acknowledge then "Acknowledge" else "Waive violation",
            icon = if p.acknowledge then Icons.Eye else Icons.Shield,
            loading = busy.get,
            disabled = busy.get || p.list.stale,
            onClick = waive
          ).small
        )

        Dialog(
          visible = true,
          onHide = p.onClose,
          closable = !busy.get,
          closeOnEscape = !busy.get,
          resizable = true,
          clazz = LucumaPrimeStyles.Dialog.Small |+| ExploreStyles.GroupWaiveDialog,
          header =
            if p.acknowledge then "Acknowledge miss"
            else s"Waive a violation of ${p.list.group.name.fold("this group")(_.value)}",
          footer = footer
        )(
          <.div(ExploreStyles.GroupWaiveDialogBody)(
            <.div(p.view.message(p.list.elements.label)),
            <.label(^.htmlFor := "waive-reason", "Reason (optional)"),
            FormInputTextAreaView(
              id = "waive-reason".refined,
              value = reason,
              modifiers = Seq(^.rows := 4)
            ),
            <.div(
              ExploreStyles.GroupViolationNote,
              if p.acknowledge then AcknowledgeConsequence
              else waiveConsequence(p.waivable, element)
            ),
            error.get.map(e => Message(text = e, severity = Message.Severity.Error))
          )
        )

  private val component = ScalaFnComponent[Props]: props =>
    for waiving <- useStateView(none[(GroupViolationView, Waivable, Boolean)])
    yield
      def rows(
        violations:  List[GroupConstraintViolation],
        acknowledge: Boolean,
        keyPrefix:   String
      ): TagMod =
        violations.toTagMod(using
          violation =>
            val v = props.elements.viewOf(props.group, violation)
            Row(props, v, acknowledge, w => waiving.set((v, w, acknowledge).some))
              .withKey(s"$keyPrefix-$violation")
              .toUnmounted
        )

      React.Fragment(
        <.div(ExploreStyles.GroupViolations)(
          React
            .Fragment(
              <.h4(s"Violations (${props.violations.size})"),
              <.ul(rows(props.violations, acknowledge = false, "violation"))
            )
            .when(props.violations.nonEmpty),
          React
            .Fragment(
              <.h4(s"Recorded, not blocking (${props.permitted.size})"),
              <.ul(rows(props.permitted, acknowledge = true, "permitted"))
            )
            .when(props.permitted.nonEmpty)
        ),
        waiving.get.map((v, w, a) => WaiveDialog(props, v, w, a, waiving.set(none)))
      )
