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
import explore.model.GroupWaiverDisplay.*
import explore.services.OdbAdaptedError
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.group.GroupProgress
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Dialog
import lucuma.react.primereact.Message
import lucuma.react.primereact.tooltip.*
import lucuma.refined.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given

/**
 * A group's waivers, with the state of each: In effect, Acknowledged, Not applying or Revoked.
 * Revoked waivers are listed only on request. The section starts collapsed when no waiver is in
 * effect. Revoke… is offered to users who may edit the group. It, and the Revoke dialog's confirm
 * button, are disabled while the progress is stale.
 */
case class GroupWaivers(
  group:    Group,
  progress: GroupProgress,
  elements: GroupPanel.Elements,
  canEdit:  Boolean,
  stale:    Boolean
) extends ReactFnProps(GroupWaivers.component):
  def message(waiver: GroupConstraintWaiver): VdomNode =
    elements.message(elements.viewOf(group, waiver.violation))

  def messageText(waiver: GroupConstraintWaiver): String =
    elements.viewOf(group, waiver.violation).message(elements.label)

object GroupWaivers:
  private type Props = GroupWaivers

  private def stateClass(state: WaiverState): Css =
    state match
      case WaiverState.InEffect     => ExploreStyles.GroupWaiverInEffect
      case WaiverState.Acknowledged => ExploreStyles.GroupWaiverAcknowledged
      case WaiverState.NotApplying  => ExploreStyles.GroupWaiverNotApplying
      case WaiverState.Updating     => ExploreStyles.GroupWaiverUpdating
      case WaiverState.Revoked      => ExploreStyles.GroupWaiverRevoked

  private def entry(
    props:    Props,
    waiver:   GroupConstraintWaiver,
    state:    WaiverState,
    onRevoke: Option[Callback]
  ): VdomNode =
    <.li(ExploreStyles.GroupWaiver, ^.key := waiver.id.toString)(
      <.span(ExploreStyles.GroupWaiverState |+| stateClass(state), state.label)
        .withTooltip(content = state.meaning),
      <.div(
        <.div(props.message(waiver)),
        <.div(ExploreStyles.GroupViolationNote, s"Granted: ${attributionText(waiver.granted)}"),
        waiver.revoked.map: r =>
          <.div(ExploreStyles.GroupViolationNote, s"Revoked: ${attributionText(r)}")
      ),
      onRevoke.map: revoke =>
        Button(
          label = "Revoke…",
          icon = Icons.ArrowRotateLeft,
          disabled = props.stale,
          onClick = revoke
        ).small.compact
    )

  private case class RevokeDialog(
    list:    Props,
    waiver:  GroupConstraintWaiver,
    onClose: Callback
  ) extends ReactFnProps(RevokeDialog.component)

  private object RevokeDialog:
    val component = ScalaFnComponent[RevokeDialog]: p =>
      for
        ctx    <- useGivenContext(AppContext)
        reason <- useStateView("")
        error  <- useStateView(none[String])
        busy   <- useStateView(false)
      yield
        import ctx.given

        val revoke: Callback =
          (busy.async.set(true) >> error.async.set(none) >>
            ctx.odbApi
              .revokeGroupConstraintWaiver(
                p.waiver.id,
                NonEmptyString.from(reason.get.trim).toOption
              )
              .flatMap(_ => p.onClose.to[IO])
              .handleErrorWith: t =>
                error.async.set(
                  OdbAdaptedError.message(t).getOrElse("The waiver couldn't be revoked.").some
                )
              .guarantee(busy.async.set(false))).runAsync

        val footer = React.Fragment(
          Button(
            label = "Cancel",
            icon = Icons.Close,
            severity = Button.Severity.Secondary,
            disabled = busy.get,
            onClick = p.onClose
          ).small,
          Button(
            label = "Revoke waiver",
            icon = Icons.ArrowRotateLeft,
            loading = busy.get,
            disabled = busy.get || p.list.stale,
            onClick = revoke
          ).small
        )

        def detail(label: String, value: VdomNode*): VdomNode =
          <.div(
            <.div(ExploreStyles.GroupRevokeDetailLabel, label),
            value.toTagMod
          )

        Dialog(
          visible = true,
          onHide = p.onClose,
          closable = !busy.get,
          closeOnEscape = !busy.get,
          resizable = true,
          clazz = LucumaPrimeStyles.Dialog.Small |+| ExploreStyles.GroupWaiveDialog,
          header = "Revoke waiver",
          footer = footer
        )(
          <.div(ExploreStyles.GroupWaiveDialogBody)(
            <.div(ExploreStyles.GroupRevokeDetails)(
              detail("Group", p.list.group.name.fold("This group")(_.value)),
              detail("Waived violation", p.list.messageText(p.waiver)),
              detail(
                "Granted",
                attributionText(p.waiver.granted)
              )
            ),
            Message(
              text = revokeConsequence(p.waiver, p.list.group.strictIntervals),
              severity = Message.Severity.Warning
            ),
            <.label(^.htmlFor := "revoke-reason", "Reason (optional)"),
            FormInputTextAreaView(
              id = "revoke-reason".refined,
              value = reason,
              modifiers = Seq(^.rows := 4)
            ),
            error.get.map(e => Message(text = e, severity = Message.Severity.Error))
          )
        )

  private val component = ScalaFnComponent[Props]: props =>
    val s =
      sections(props.group.waivers, props.progress, props.group.strictIntervals, props.stale)
    for
      toggled     <- useStateView(none[Boolean])
      showRevoked <- useStateView(false)
      revoking    <- useStateView(none[GroupConstraintWaiver])
    yield
      // Until the user toggles the section, it follows whether a waiver is in effect, which may
      // change once the progress is recalculated.
      val expanded: Boolean = toggled.get.getOrElse(s.count(WaiverState.InEffect) > 0)

      def onRevoke(w: GroupConstraintWaiver): Option[Callback] =
        Option.when(props.canEdit)(revoking.set(w.some))

      React.Fragment(
        <.div(ExploreStyles.GroupWaivers)(
          <.h4(
            Button(
              icon = if expanded then Icons.ChevronDown else Icons.ChevronRight,
              text = true,
              onClick = toggled.set((!expanded).some)
            ).small.compact,
            "Waivers",
            <.span(ExploreStyles.GroupWaiversCounts, s.countsText)
          ),
          <.ul(
            s.active.toTagMod(using
              (w, state) => entry(props, w, state, onRevoke(w))
            ),
            Option
              .when(s.revoked.nonEmpty):
                <.li(ExploreStyles.GroupWaiversShowRevoked)(
                  Button(
                    label =
                      s"${if showRevoked.get then "Hide" else "Show"} ${s.revoked.size} revoked",
                    icon = if showRevoked.get then Icons.ChevronDown else Icons.ChevronRight,
                    text = true,
                    onClick = showRevoked.mod(!_)
                  ).small.compact
                )
              .whenDefined,
            s.revoked
              .toTagMod(using w => entry(props, w, WaiverState.Revoked, none))
              .when(showRevoked.get)
          ).when(expanded)
        ),
        revoking.get.map(w => RevokeDialog(props, w, revoking.set(none)))
      )
