// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.Order.given
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp

import java.time.temporal.ChronoUnit

enum ExportFormat(val extension: String, val mimeType: String, val label: String):
  case Whitespace extends ExportFormat("tw", "text/plain", "Text")
  case Csv        extends ExportFormat("csv", "text/csv", "CSV")

/**
 * Writes timing windows in the text format read by `TimingWindowImport`, using one canonical form
 * per field so that importing the result reproduces the windows at the file precision (see
 * `atFilePrecision`).
 */
object TimingWindowExport:
  private val Header: List[String] =
    List("Type", "Start", "End/Duration", "Repeat/Until", "Period")

  /** `ts` truncated to whole seconds, the precision of exported start and end times. */
  def truncateToSeconds(ts: Timestamp): Timestamp =
    Timestamp.unsafeFromInstantTruncated(ts.toInstant.truncatedTo(ChronoUnit.SECONDS))

  private def truncateTo(span: TimeSpan, unitMicros: Long): TimeSpan =
    TimeSpan.unsafeFromMicroseconds(span.toMicroseconds / unitMicros * unitMicros)

  /**
   * `tw` at the precision of an exported file, which is the precision `TimingWindowImport` accepts:
   * start and end times and the duration truncated to whole seconds, and the period to whole
   * milliseconds. Windows created or edited elsewhere may carry finer values that are not shown.
   */
  def atFilePrecision(tw: TimingWindow): TimingWindow =
    TimingWindow(
      tw.inclusion,
      truncateToSeconds(tw.start),
      tw.end.map:
        case TimingWindowEnd.At(at)        => TimingWindowEnd.At(truncateToSeconds(at))
        case TimingWindowEnd.After(d, rep) =>
          TimingWindowEnd.After(
            truncateTo(d, 1_000_000L),
            rep.map(r => r.copy(period = truncateTo(r.period, 1_000L)))
          )
    )

  // Minimum column widths for the whitespace format; the last column is never padded.
  private val MinWidths: List[Int] = List(9, 22, 22, 21)

  def formatTimestamp(ts: Timestamp): String =
    val ldt = ts.toLocalDateTime
    f"${ldt.getYear}%04d-${ldt.getMonthValue}%02d-${ldt.getDayOfMonth}%02d " +
      f"${ldt.getHour}%02d:${ldt.getMinute}%02d:${ldt.getSecond}%02d"

  /** `HH:MM:SS`, with milliseconds or microseconds added only when they are not zero. */
  def formatTimeSpan(ts: TimeSpan): String =
    val µs       = ts.toMicroseconds
    val seconds  = µs / 1_000_000L
    val fraction = µs % 1_000_000L
    val base     = f"${seconds / 3600}%02d:${seconds % 3600 / 60}%02d:${seconds % 60}%02d"
    if fraction == 0 then base
    else if fraction % 1000 == 0 then f"$base.${fraction / 1000}%03d"
    else f"$base.$fraction%06d"

  private def fields(tw: TimingWindow): List[String] =
    val (end, repeat, period) = tw.end match
      case None                                                           =>
        ("forever", "", "")
      case Some(TimingWindowEnd.At(at))                                   =>
        (formatTimestamp(at), "", "")
      case Some(TimingWindowEnd.After(d, None))                           =>
        (formatTimeSpan(d), "", "")
      case Some(TimingWindowEnd.After(d, Some(TimingWindowRepeat(p, n)))) =>
        (formatTimeSpan(d), n.fold("infinite")(_.value.toString), formatTimeSpan(p))
    List(tw.inclusion.tag, formatTimestamp(tw.start), end, repeat, period)

  private def csvLine(fields: List[String]): String = fields.mkString(",")

  private def whitespaceLines(rows: List[List[String]]): List[String] =
    val widths: List[Int] =
      MinWidths.zipWithIndex.map((min, i) => (min :: rows.map(_(i).length + 2)).max)
    rows.map { row =>
      (row.init.zip(widths).map((f, w) => f.padTo(w, ' ')) :+ row.last).mkString
        .replaceAll("\\s+$", "")
    }

  /** The windows, sorted by start, in the given format with a header line. */
  def format(windows: List[TimingWindow], format: ExportFormat): String =
    val rows  = Header :: windows.sorted.map(tw => fields(atFilePrecision(tw)))
    val lines = format match
      case ExportFormat.Csv        => rows.map(csvLine)
      case ExportFormat.Whitespace => whitespaceLines(rows)
    lines.mkString("", "\n", "\n")
