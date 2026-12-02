// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.TimingWindowInclusion
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import java.time.Instant

class TimingWindowExportSuite extends munit.ScalaCheckSuite with TimingWindowTestHelpers:

  private val combined: List[TimingWindow] =
    List(
      through("2027-07-20 00:00:00", "2027-07-23 00:00:00", Exclude),
      repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24))
    )

  test("whitespace export of the story's combined example"):
    assertEquals(
      TimingWindowExport.format(combined, ExportFormat.Whitespace),
      """Type     Start                 End/Duration          Repeat/Until         Period
        |include  2027-07-01 10:00:00   01:00:00              30                   24:00:00
        |exclude  2027-07-20 00:00:00   2027-07-23 00:00:00
        |""".stripMargin
    )

  test("CSV export of the story's combined example"):
    assertEquals(
      TimingWindowExport.format(combined, ExportFormat.Csv),
      """Type,Start,End/Duration,Repeat/Until,Period
        |include,2027-07-01 10:00:00,01:00:00,30,24:00:00
        |exclude,2027-07-20 00:00:00,2027-07-23 00:00:00,,
        |""".stripMargin
    )

  test("a window imported with Until and units exports as Repeat and HH:MM:SS"):
    val imported = TimingWindowImport
      .parse("include  2027-07-01 10:00:00   1h   2027-07-31   1d")
      .toOption
      .get
      .map(_.window)
      .toList
    assertEquals(
      TimingWindowExport.format(imported, ExportFormat.Whitespace).linesIterator.toList.last,
      "include  2027-07-01 10:00:00   01:00:00              30                   24:00:00"
    )

  test("forever, infinite and fractional periods"):
    assertEquals(
      TimingWindowExport.format(
        List(
          forever("2027-08-01 10:00:00"),
          repeating("2027-07-01 08:00:00", hours(2), none, Sidereal),
          repeating("2027-07-01 06:00:00", hours(200), 3.some, hours(300))
        ),
        ExportFormat.Csv
      ),
      """Type,Start,End/Duration,Repeat/Until,Period
        |include,2027-07-01 06:00:00,200:00:00,3,300:00:00
        |include,2027-07-01 08:00:00,02:00:00,infinite,23:56:04.090
        |include,2027-08-01 10:00:00,forever,,
        |""".stripMargin
    )

  test("columns widen to fit long values"):
    val text = TimingWindowExport.format(
      List(repeating("2027-07-01 06:00:00", hours(1), 2147483647.some, hours(100000000))),
      ExportFormat.Whitespace
    )
    assertEquals(
      TimingWindowImport.parse(text).map(_.map(_.window).toList),
      List(repeating("2027-07-01 06:00:00", hours(1), 2147483647.some, hours(100000000))).asRight
    )

  // Windows at the precision the import accepts: whole seconds for start, end and duration, and
  // whole milliseconds for the period.
  private val genWindow: Gen[TimingWindow] =
    for
      inclusion <- Gen.oneOf(TimingWindowInclusion.values.toList)
      startSec  <- Gen.choose(-2208988800L, 4102444800L) // 1900 to 2100
      start      = Timestamp.unsafeFromInstant(Instant.ofEpochSecond(startSec))
      end       <- Gen.oneOf(
                     Gen.const(none[TimingWindowEnd]),
                     Gen
                       .choose(1L, 20L * 365 * 86400)
                       .map(s => TimingWindowEnd.At(start.plusSecondsOption(s).get).some),
                     for
                       d      <- Gen.choose(1L, 10_000_000L)
                       repeat <- Gen.option(
                                   for
                                     extraMs <- Gen.choose(1L, 1_000_000_000L)
                                     times   <- Gen.option(Gen.choose(1, Int.MaxValue))
                                   yield TimingWindowRepeat(
                                     TimeSpan.fromMilliseconds(d * 1000 + extraMs).get,
                                     times.map(PosInt.unsafeFrom)
                                   )
                                 )
                     yield TimingWindowEnd.After(TimeSpan.fromSeconds(d).get, repeat).some
                   )
    yield TimingWindow(inclusion, start, end)

  property("importing an export reproduces the windows"):
    forAll(Gen.nonEmptyListOf(genWindow), Gen.oneOf(ExportFormat.values.toList)) {
      (windows, format) =>
        assertEquals(
          TimingWindowImport
            .parse(TimingWindowExport.format(windows, format))
            .map(_.map(_.window).toList),
          windows.sorted(using cats.Order[TimingWindow].toOrdering).asRight
        )
    }

  private val finerThanFile: TimingWindow =
    TimingWindow(
      Include,
      Timestamp.unsafeFromInstantTruncated(Instant.parse("2027-07-01T10:00:00.250Z")),
      TimingWindowEnd
        .After(
          TimeSpan.unsafeFromMicroseconds(3_600_500_000L),
          TimingWindowRepeat(TimeSpan.unsafeFromMicroseconds(86_400_000_123L),
                             PosInt.unsafeFrom(3).some
          ).some
        )
        .some
    )

  test("windows finer than the file precision are exported at the import precision"):
    val expected = repeating("2027-07-01 10:00:00", hours(1), 3.some, hours(24))
    assertEquals(TimingWindowExport.atFilePrecision(finerThanFile), expected)
    ExportFormat.values.foreach: f =>
      val text = TimingWindowExport.format(List(finerThanFile), f)
      assertEquals(text, TimingWindowExport.format(List(expected), f))
      assertEquals(TimingWindowImport.parse(text).map(_.map(_.window).toList),
                   List(expected).asRight
      )

  test("windows finer than the file precision are found again after a round trip"):
    val text     = TimingWindowExport.format(List(finerThanFile), ExportFormat.Csv)
    val imported = TimingWindowImport.parse(text).toOption.get
    assert(TimingWindowImportPreview(imported, List(finerThanFile)).rows.forall(_.alreadyExists))
