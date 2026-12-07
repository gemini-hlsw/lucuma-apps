// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.schedulingWindows

import cats.data.EitherNec
import cats.data.NonEmptyList
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.timingwindows.ImportError
import explore.model.timingwindows.ImportedWindow
import explore.model.timingwindows.PreviewRow
import explore.model.timingwindows.TimingWindowExport
import explore.model.timingwindows.TimingWindowImport
import explore.model.timingwindows.TimingWindowImportPreview
import explore.model.timingwindows.TimingWindowOccurrences
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.Timestamp
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.Button
import lucuma.react.primereact.Dialog
import lucuma.react.primereact.DialogPosition
import lucuma.react.primereact.InputTextarea
import lucuma.react.primereact.Message
import lucuma.react.primereact.PrimeStyles
import lucuma.ui.primereact.*

import java.nio.charset.StandardCharsets

/**
 * Imports timing windows from pasted text or a file. The input is validated as it changes; the
 * windows are previewed, and they replace or are added to `timingWindows` only when there are no
 * errors. Windows starting before `activeLimit` are counted for windows that repeat forever.
 * `onReplace` runs after the imported windows replace the existing ones.
 */
case class TimingWindowsImportDialog(
  visible:       View[Boolean],
  timingWindows: View[List[TimingWindow]],
  activeLimit:   Option[Timestamp],
  onReplace:     Callback
) extends ReactFnProps(TimingWindowsImportDialog.component)

object TimingWindowsImportDialog:
  private type Props = TimingWindowsImportDialog

  private val FileInputId = "timing-windows-import-file"

  private val TooLarge =
    s"The input is larger than ${TimingWindowImport.MaxInputBytes / 1024 / 1024} MB"

  private def byteLength(s: String): Long = s.getBytes(StandardCharsets.UTF_8).length.toLong

  private def endText(tw: TimingWindow): String = tw.end match
    case None                              => "forever"
    case Some(TimingWindowEnd.At(at))      => TimingWindowExport.formatTimestamp(at)
    case Some(TimingWindowEnd.After(d, _)) => TimingWindowExport.formatTimeSpan(d)

  private def repeatText(tw: TimingWindow): (String, String) = tw.end match
    case Some(TimingWindowEnd.After(_, Some(TimingWindowRepeat(p, n)))) =>
      (n.fold("infinite")(_.value.toString), TimingWindowExport.formatTimeSpan(p))
    case _                                                              => ("", "")

  private def occurrencesText(o: TimingWindowOccurrences): (String, String) =
    val last  = o.last.fold("")(TimingWindowExport.formatTimestamp)
    val count = (o.count, o.limitedBy) match
      case (Some(n), None)        => n.toString
      case (Some(n), Some(limit)) =>
        s"$n before ${TimingWindowExport.formatTimestamp(limit).take(10)}"
      case (None, _)              => "unlimited"
    (count, last)

  private def notes(row: PreviewRow): String =
    List(
      row.duplicateOfLine.map(l => s"Same as line $l, imported once"),
      Option.when(row.alreadyExists)("Already defined")
    ).flatten.mkString("; ")

  private def previewTable(rows: List[PreviewRow], limit: Option[Timestamp]): VdomNode =
    <.table(ExploreStyles.TimingWindowImportPreview)(
      <.thead(
        <.tr(
          List("Line",
               "Type",
               "Start",
               "End/Duration",
               "Repeat",
               "Period",
               "Windows",
               "Last start",
               ""
          ).map(h => <.th(h)).toTagMod
        )
      ),
      <.tbody(
        rows.map { row =>
          val tw               = row.imported.window
          val (repeat, period) = repeatText(tw)
          val (count, last)    =
            TimingWindowOccurrences.of(tw, limit).fold(("1", ""))(occurrencesText)
          <.tr(
            ExploreStyles.TimingWindowImportDuplicate
              .when(row.duplicateOfLine.isDefined || row.alreadyExists),
            testId := "explore-scheduling-import-preview-row"
          )(
            <.td(row.imported.line),
            <.td(tw.inclusion.tag),
            <.td(TimingWindowExport.formatTimestamp(tw.start)),
            <.td(endText(tw)),
            <.td(repeat),
            <.td(period),
            <.td(count),
            <.td(last),
            <.td(ExploreStyles.TimingWindowImportNote)(notes(row))
          )
        }.toTagMod
      )
    )

  private def errorList(errors: NonEmptyList[ImportError]): VdomNode =
    <.div(ExploreStyles.TimingWindowImportErrors)(
      Message(
        severity = Message.Severity.Error,
        text = s"${errors.length} ${if errors.length === 1 then "error" else "errors"} found; " +
          "nothing will be imported until they are fixed."
      ),
      <.ul(
        errors.toList
          .map(e => <.li(testId := "explore-scheduling-import-error", e.display))
          .toTagMod
      )
    )

  private def warningWhen(cond: Boolean, text: String): VdomNode =
    if cond then Message(severity = Message.Severity.Warning, text = text) else EmptyVdom

  private val component = ScalaFnComponent[Props]: props =>
    for
      input     <- useStateView("")
      fileError <- useStateView(none[String])
      parsed    <- useMemo(input.get): text =>
                     Option
                       .when(text.trim.nonEmpty):
                         if byteLength(text) > TimingWindowImport.MaxInputBytes then
                           ImportError(none, TooLarge).leftNec[NonEmptyList[ImportedWindow]]
                         else TimingWindowImport.parse(text)
    yield
      val existing: List[TimingWindow] = props.timingWindows.get

      val preview: Option[TimingWindowImportPreview] =
        parsed.value.flatMap(_.toOption).map(TimingWindowImportPreview(_, existing))

      val close: Callback =
        props.visible.set(false) >> input.set("") >> fileError.set(none)

      def save(windows: List[TimingWindow]): Callback =
        props.timingWindows.set(windows) >> close

      def onFile(e: ReactEventFromInput): Callback =
        val file = e.target.files.headOption
        Callback(e.target.value = null) >> file.foldMap: f =>
          if f.size > TimingWindowImport.MaxInputBytes then fileError.set(TooLarge.some)
          else
            fileError.set(none) >>
              AsyncCallback
                .fromJsPromise(f.text())
                .flatMap(text => input.set(text).asAsyncCallback)
                .handleError(t =>
                  fileError.set(s"Could not read ${f.name}: ${t.getMessage}".some).asAsyncCallback
                )
                .toCallback

      val result: Option[EitherNec[ImportError, NonEmptyList[ImportedWindow]]] = parsed.value

      val footer: VdomNode =
        React.Fragment(
          Button(
            label = "Cancel",
            icon = Icons.Close,
            severity = Button.Severity.Secondary,
            onClick = close
          ).withMods(testId := "explore-scheduling-import-cancel").small.compact,
          preview match
            case Some(p) if p.hasExisting =>
              React.Fragment(
                Button(
                  label = "Add",
                  icon = Icons.New,
                  disabled = !p.canAdd,
                  tooltip = "Add the imported windows to the existing ones",
                  onClick = save(p.added)
                ).withMods(testId := "explore-scheduling-import-add").small.compact,
                Button(
                  label = "Replace",
                  icon = Icons.FileArrowUp,
                  tooltip = "Replace the existing windows with the imported ones",
                  onClick = save(p.replaced) >> props.onReplace
                ).withMods(testId := "explore-scheduling-import-replace").small.compact
              )
            case _                        =>
              Button(
                label = "Import",
                icon = Icons.FileArrowUp,
                disabled = preview.isEmpty,
                onClick = preview.foldMap(p => save(p.replaced) >> props.onReplace)
              ).withMods(testId := "explore-scheduling-import-confirm").small.compact
        )

      Dialog(
        visible = props.visible.get,
        onHide = close,
        header = "Import Timing Windows",
        footer = footer,
        position = DialogPosition.Top,
        modal = true,
        resizable = true,
        clazz = ExploreStyles.TimingWindowImportDialog
      )(
        <.div(ExploreStyles.TimingWindowImportForm)(
          <.div(
            "Paste timing windows, one per line, or read them from a file. Each line holds ",
            <.code("[Type] Start End/Duration [Repeat/Until Period]"),
            ", separated by spaces or commas."
          ),
          <.div(
            <.label(
              PrimeStyles.Component |+| PrimeStyles.Button |+| PrimeStyles.ButtonSmall |+|
                LucumaPrimeStyles.Compact |+| ExploreStyles.FileUpload,
              ^.htmlFor := FileInputId
            )(
              Icons.FileArrowUp.withClass(PrimeStyles.ButtonIcon |+| PrimeStyles.ButtonIconLeft),
              "Read File"
            ),
            <.input(
              ^.tpe    := "file",
              ^.id     := FileInputId,
              ^.accept := ".tw,.csv,.txt",
              ^.onChange ==> onFile
            )
          ),
          fileError.get.map(e => Message(severity = Message.Severity.Error, text = e)),
          InputTextarea().withMods(
            ^.value       := input.get,
            ^.onChange ==> ((e: ReactEventFromTextArea) =>
              input.set(e.target.value) >> fileError.set(none)
            ),
            ^.rows        := 8,
            ^.spellCheck  := false,
            ^.placeholder := "include  2027-07-01 10:00:00   1h   30   1d",
            ExploreStyles.TimingWindowImportText,
            testId        := "explore-scheduling-import-text"
          ),
          result.flatMap(_.left.toOption).map(es => errorList(es.toNonEmptyList)),
          preview.map { p =>
            React.Fragment(
              warningWhen(
                p.hasExisting && !p.canAdd,
                "Every imported window is already defined: there is nothing to add."
              ),
              if p.hasExisting then
                React.Fragment(
                  warningWhen(
                    TimingWindowImportPreview.onlyExcludes(p.replaced),
                    "Replacing leaves only exclude windows, so no time will be available."
                  ),
                  warningWhen(
                    TimingWindowImportPreview.onlyExcludes(p.added) && p.canAdd,
                    "Adding leaves only exclude windows, so no time will be available."
                  )
                )
              else
                warningWhen(
                  TimingWindowImportPreview.onlyExcludes(p.replaced),
                  "These are all exclude windows, so no time will be available."
                )
              ,
              previewTable(p.rows, props.activeLimit)
            )
          }
        )
      )
