// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.syntax.all.*
import explore.Icons
import explore.model.Group
import explore.model.ObsIdSet
import explore.model.Observation
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.CloneSequenceMode
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.Button
import lucuma.react.primereact.Dialog
import lucuma.react.primereact.DialogPosition
import lucuma.ui.primereact.*

/** A group to duplicate with the choices it had when Duplicate was pressed. */
case class GroupSequenceCopy(group: Group, choices: List[CloneSequenceMode])

/** Observations from another program to copy, with the choices and target they had when pasted. */
case class ObsSequenceCopy(
  obsIds:     ObsIdSet,
  choices:    List[CloneSequenceMode],
  groupId:    Option[Group.Id],
  afterObsId: Option[Observation.Id]
)

/**
 * Asks what a Duplicate of `obs`, or of `groupCopy` when given, or a Copy of `obsCopy` when given,
 * takes from its Materialized Sequences. Hidden while there is nothing to duplicate or nothing to
 * ask. Pass them as they were when Duplicate was pressed, so the choices don't shift while the
 * dialog is open.
 */
case class SequenceCopyDialog(
  obs:       Option[Observation],
  onChoose:  CloneSequenceMode => Callback,
  onCancel:  Callback,
  groupCopy: Option[GroupSequenceCopy] = none,
  obsCopy:   Option[ObsSequenceCopy] = none
) extends ReactFnProps(SequenceCopyDialog):
  val choices: List[CloneSequenceMode] =
    groupCopy
      .map(_.choices)
      .orElse(obsCopy.map(_.choices))
      .getOrElse(obs.foldMap(_.execution.sequenceCopyChoices))

  val header: String =
    if groupCopy.isDefined then "Duplicate group"
    else if obsCopy.isDefined then "Copy observations"
    else "Duplicate observation"

  val message: String =
    (groupCopy, obsCopy) match
      case (Some(gc), _)                                 =>
        s"Observations in ${groupLabel(gc.group)} have stored sequences. Duplicate with:"
      case (_, Some(oc)) if oc.obsIds.idSet.length === 1 =>
        s"${oc.obsIds.idSet.head} has a stored sequence. Copy with:"
      case (_, Some(oc))                                 =>
        s"Some of ${oc.obsIds.idSet.mkString_(", ")} have stored sequences. Copy with:"
      case _                                             => s"${obs.foldMap(_.displayLabel)} has a stored sequence. Duplicate with:"

object SequenceCopyDialog
    extends ReactFnComponent[SequenceCopyDialog](props =>
      def button(choice: CloneSequenceMode): VdomNode =
        val (label, id) = choice match
          case CloneSequenceMode.None         =>
            ("Generate new", "explore-sequence-copy-generate-new")
          case CloneSequenceMode.PendingSteps =>
            ("Copy pending steps", "explore-sequence-copy-pending-steps")
          case CloneSequenceMode.AllSteps     =>
            ("Copy all steps", "explore-sequence-copy-all-steps")
        val isDefault   = choice === CloneSequenceMode.None
        Button(
          label = label,
          icon = if isDefault then Icons.New else Icons.Clone,
          onClick = props.onChoose(choice)
        ).small.compact.withMods(^.key := label, ^.autoFocus := isDefault, testId := id)

      val footer: VdomNode =
        <.div(
          props.choices.map(button).toTagMod,
          Button(
            label = "Cancel",
            icon = Icons.Close,
            severity = Button.Severity.Secondary,
            onClick = props.onCancel
          ).small.compact.withMods(testId := "explore-sequence-copy-cancel")
        )

      Dialog(
        visible = props.choices.nonEmpty,
        onHide = props.onCancel,
        header = props.header,
        footer = footer,
        position = DialogPosition.Top,
        modal = true,
        resizable = false,
        modifiers = List(testId := "explore-sequence-copy-dialog")
      )(<.div(props.message))
    )
