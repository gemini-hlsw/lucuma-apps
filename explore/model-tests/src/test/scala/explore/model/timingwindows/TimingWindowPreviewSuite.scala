// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.data.NonEmptyList
import cats.syntax.all.*
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd

class TimingWindowPreviewSuite extends munit.FunSuite with TimingWindowTestHelpers:

  test("occurrences of a finite series"):
    assertEquals(
      TimingWindowOccurrences.of(
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        ts("2027-07-05 00:00:00").some
      ),
      TimingWindowOccurrences(31L.some,
                              ts("2027-07-01 10:00:00"),
                              ts("2027-07-31 10:00:00").some,
                              none
      ).some
    )

  test("occurrences of an infinite series are counted up to the limit"):
    assertEquals(
      TimingWindowOccurrences.of(
        repeating("2027-09-01 06:00:00", hours(2), none, hours(168)),
        ts("2027-09-29 06:00:00").some
      ),
      TimingWindowOccurrences(4L.some,
                              ts("2027-09-01 06:00:00"),
                              ts("2027-09-22 06:00:00").some,
                              ts("2027-09-29 06:00:00").some
      ).some
    )

  test("occurrences of an infinite series without a limit"):
    assertEquals(
      TimingWindowOccurrences.of(repeating("2027-09-01 06:00:00", hours(2), none, hours(168)),
                                 none
      ),
      TimingWindowOccurrences(none, ts("2027-09-01 06:00:00"), none, none).some
    )

  test("occurrences of an infinite series starting after the limit"):
    assertEquals(
      TimingWindowOccurrences
        .of(
          repeating("2027-09-01 06:00:00", hours(2), none, hours(168)),
          ts("2027-08-01 00:00:00").some
        )
        .flatMap(_.count),
      0L.some
    )

  test("windows that do not repeat have no occurrences"):
    assertEquals(TimingWindowOccurrences.of(single("2027-07-15 00:00:00", hours(1)), none), none)

  private val a = single("2027-07-15 00:00:00", hours(24))
  private val b = single("2027-07-16 00:00:00", hours(24))
  private val c = forever("2027-08-01 00:00:00", Exclude)

  test("duplicates within the input and existing windows are flagged"):
    val preview = TimingWindowImportPreview(
      NonEmptyList.of(ImportedWindow(1, a), ImportedWindow(2, b), ImportedWindow(4, a)),
      List(b, c)
    )
    assertEquals(preview.rows.map(r => (r.duplicateOfLine, r.alreadyExists)),
                 List((none, false), (none, true), (1.some, false))
    )
    assertEquals(preview.replaced, List(a, b))
    assertEquals(preview.added, List(b, c, a))
    assert(preview.canAdd)

  test("nothing to add when every window exists"):
    val preview = TimingWindowImportPreview(NonEmptyList.of(ImportedWindow(1, b)), List(b))
    assert(!preview.canAdd)
    assertEquals(preview.added, List(b))

  test("exclude windows alone"):
    assert(TimingWindowImportPreview.onlyExcludes(List(c)))
    assert(!TimingWindowImportPreview.onlyExcludes(List(a, c)))
    assert(!TimingWindowImportPreview.onlyExcludes(Nil))

  test("existing windows with fractions of a second match their exported form"):
    val stored   = List(
      TimingWindow(Exclude,
                   ts("2024-01-31 14:31:27.482"),
                   TimingWindowEnd.At(ts("2024-01-31 15:31:27.482")).some
      ),
      repeating("2024-01-31 14:31:53.907", hours(48), 2.some, hours(50))
    )
    val exported = TimingWindowExport.format(stored, ExportFormat.Csv)
    val imported = TimingWindowImport.parse(exported).toOption.get
    val preview  = TimingWindowImportPreview(imported, stored)
    assert(preview.rows.forall(_.alreadyExists))
    assert(!preview.canAdd)
    assertEquals(preview.added, stored)
