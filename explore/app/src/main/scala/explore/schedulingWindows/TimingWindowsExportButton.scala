// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.schedulingWindows

import cats.effect.IO
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.model.AppContext
import explore.model.timingwindows.ExportFormat
import explore.model.timingwindows.TimingWindowExport
import explore.utils.downloadText
import explore.utils.testId
import japgolly.scalajs.react.*
import lucuma.core.model.TimingWindow
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.Button
import lucuma.react.primereact.MenuItem
import lucuma.react.primereact.Message
import lucuma.react.primereact.PopupMenu
import lucuma.react.primereact.hooks.all.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.ToastCtx
import org.scalajs.dom

/**
 * Exports timing windows as text or CSV, to a file named after `baseName` or to the clipboard. It
 * is disabled when there are no windows.
 */
case class TimingWindowsExportButton(windows: List[TimingWindow], baseName: String)
    extends ReactFnProps(TimingWindowsExportButton.component)

object TimingWindowsExportButton:
  private type Props = TimingWindowsExportButton

  private val component = ScalaFnComponent[Props]: props =>
    for
      _       <- useGivenContext(AppContext)
      menuRef <- usePopupMenuRef
    yield
      def text(format: ExportFormat): String = TimingWindowExport.format(props.windows, format)

      def download(format: ExportFormat): Callback =
        downloadText(s"${props.baseName}.${format.extension}", format.mimeType, text(format))

      // The clipboard is written synchronously, while the click still counts as a user gesture.
      def copy(format: ExportFormat): Callback =
        AsyncCallback
          .fromJsPromise(dom.window.navigator.clipboard.writeText(text(format)))
          .attempt
          .flatMap: result =>
            val toast: IO[Unit] = result match
              case Right(_) =>
                ToastCtx[IO].showToast(s"Timing windows copied to the clipboard as ${format.label}")
              case Left(_)  =>
                ToastCtx[IO].showToast("Timing windows could not be copied to the clipboard",
                                       Message.Severity.Error
                )
            toast.runAsync.asAsyncCallback
          .toCallback

      val items: List[MenuItem] =
        ExportFormat.values.toList.map: f =>
          MenuItem.Item(
            label = s"Download as ${f.label} (.${f.extension})",
            icon = Icons.FileArrowDown,
            command = download(f)
          )
        ++ ExportFormat.values.toList.map: f =>
          MenuItem.Item(label = s"Copy as ${f.label}", icon = Icons.Clipboard, command = copy(f))

      React.Fragment(
        Button(
          icon = Icons.FileArrowDown,
          label = "Export",
          severity = Button.Severity.Secondary,
          disabled = props.windows.isEmpty,
          tooltip = "Export timing windows",
          onClickE = e => e.stopPropagationCB >> menuRef.toggle(e)
        ).withMods(testId := "explore-scheduling-export-windows").tiny.compact,
        // The items close over the current windows, so they must never be reused.
        PopupMenu(model = Reusable.never(items)).withRef(menuRef.ref)
      )
