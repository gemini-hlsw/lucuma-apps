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
import explore.model.GroupList
import explore.model.GroupViolationDisplay.*
import explore.model.Observation
import explore.model.ObservationList
import explore.observationtree.GroupElementLink
import explore.services.OdbAdaptedError
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.Program
import lucuma.core.model.group.GroupConstraintViolation
import lucuma.core.model.group.GroupConstraintViolation.Waivable
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Dialog
import lucuma.react.primereact.Message
import lucuma.refined.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given

/**
 * The violations that block a group, in the order the ODB gives them. Each offers Waive… when it
 * can be waived and the user may edit the group, or How to fix when it can't be waived. A waivable
 * violation's hint, which is advice on waiving, is shown only to users who may edit the group.
 * Waive…, and the Waive dialog's confirm button, are disabled while the list is stale, since the
 * violation they show may already be gone.
 */
case class GroupViolations(
  group:        Group,
  violations:   List[GroupConstraintViolation],
  programId:    Program.Id,
  observations: ObservationList,
  groups:       GroupList,
  canEdit:      Boolean,
  stale:        Boolean
) extends ReactFnProps(GroupViolations.component):
  def viewOf(violation: GroupConstraintViolation): ViolationView =
    view(violation, group.constraints, oid => observations.get(oid).flatMap(_.qa.state))

  def message(v: ViolationView): VdomNode =
    <.span(
      v.before,
      v.element.map(e => GroupElementLink(programId, e, observations, groups)),
      v.after
    )

  def label(e: Either[Group.Id, Observation.Id]): String =
    GroupElementLink.label(e, observations, groups)

object GroupViolations:
  private type Props = GroupViolations

  private case class Row(
    list:    Props,
    view:    ViolationView,
    onWaive: Waivable => Callback
  ) extends ReactFnProps(Row.component)

  private object Row:
    val component = ScalaFnComponent[Row]: p =>
      for showFix <- useStateView(false)
      yield
        val action: TagMod =
          p.view.waivable match
            case Some(w) =>
              Button(
                label = "Waive…",
                icon = Icons.Shield,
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
          <.div(ExploreStyles.GroupViolationMessage)(p.list.message(p.view), action),
          p.view.hint
            .filter(_ => p.list.canEdit)
            .map(h => <.div(ExploreStyles.GroupViolationNote, h)),
          p.view.howToFix
            .filter(_ => showFix.get)
            .map(f => <.div(ExploreStyles.GroupViolationNote, f))
        )

  private case class WaiveDialog(
    list:     Props,
    view:     ViolationView,
    waivable: Waivable,
    onClose:  Callback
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
                  OdbAdaptedError.message(t).getOrElse("The violation couldn't be waived.").some
                )
              )
              .guarantee(busy.async.set(false))).runAsync

        val element: String =
          p.view.element.foldMap(p.list.label)

        val footer = React.Fragment(
          Button(
            label = "Cancel",
            icon = Icons.Close,
            severity = Button.Severity.Secondary,
            disabled = busy.get,
            onClick = p.onClose
          ).small,
          Button(
            label = "Waive violation",
            icon = Icons.Shield,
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
          header = s"Waive a violation of ${p.list.group.name.fold("this group")(_.value)}",
          footer = footer
        )(
          <.div(ExploreStyles.GroupWaiveDialogBody)(
            <.div(p.view.message(p.list.label)),
            <.label(^.htmlFor := "waive-reason", "Reason (optional)"),
            FormInputTextAreaView(
              id = "waive-reason".refined,
              value = reason,
              modifiers = Seq(^.rows := 4)
            ),
            <.div(ExploreStyles.GroupViolationNote, waiveConsequence(p.waivable, element)),
            error.get.map(e => Message(text = e, severity = Message.Severity.Error))
          )
        )

  private val component = ScalaFnComponent[Props]: props =>
    for waiving <- useStateView(none[(ViolationView, Waivable)])
    yield React.Fragment(
      <.div(ExploreStyles.GroupViolations)(
        <.h4(s"Violations (${props.violations.size})"),
        <.ul(
          props.violations.toTagMod(using
            violation =>
              val v = props.viewOf(violation)
              Row(props, v, w => waiving.set((v, w).some)).withKey(violation.toString).toUnmounted
          )
        )
      ),
      waiving.get.map((v, w) => WaiveDialog(props, v, w, waiving.set(none)))
    )
