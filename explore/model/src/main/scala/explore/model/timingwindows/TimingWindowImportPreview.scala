// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.enums.TimingWindowInclusion
import lucuma.core.model.TimingWindow

/**
 * An imported window as shown in the preview. `duplicateOfLine` is the earlier line of the input
 * holding the same window, and `alreadyExists` tells whether the window is already defined,
 * compared at the precision of an exported file (`TimingWindowExport.atFilePrecision`).
 */
final case class PreviewRow(
  imported:        ImportedWindow,
  duplicateOfLine: Option[Int],
  alreadyExists:   Boolean
)

/** What importing `imported` does to the `existing` windows, when replacing or adding to them. */
final case class TimingWindowImportPreview(
  imported: NonEmptyList[ImportedWindow],
  existing: List[TimingWindow]
):
  private val existingAtFilePrecision: List[TimingWindow] =
    existing.map(TimingWindowExport.atFilePrecision)

  // Imported windows are already at the file precision.
  private def alreadyExists(tw: TimingWindow): Boolean =
    existingAtFilePrecision.exists(_ === tw)

  val rows: List[PreviewRow] =
    imported.toList.zipWithIndex.map { (iw, i) =>
      PreviewRow(
        iw,
        imported.toList.take(i).find(_.window === iw.window).map(_.line),
        alreadyExists(iw.window)
      )
    }

  /** The imported windows, with duplicates within the input removed. */
  val distinctImported: List[TimingWindow] =
    rows.filter(_.duplicateOfLine.isEmpty).map(_.imported.window)

  /** The windows when the imported ones replace the existing ones. */
  val replaced: List[TimingWindow] = distinctImported

  /** The imported windows that are not already defined. */
  val newWindows: List[TimingWindow] = distinctImported.filterNot(alreadyExists)

  /** The windows when the imported ones are added to the existing ones. */
  val added: List[TimingWindow] = existing ++ newWindows

  val hasExisting: Boolean = existing.nonEmpty

  /** Adding is possible only when at least one imported window is new. */
  val canAdd: Boolean = newWindows.nonEmpty

object TimingWindowImportPreview:
  /** Exclude windows with no include window leave no time available. */
  def onlyExcludes(windows: List[TimingWindow]): Boolean =
    windows.nonEmpty && windows.forall(_.inclusion === TimingWindowInclusion.Exclude)
