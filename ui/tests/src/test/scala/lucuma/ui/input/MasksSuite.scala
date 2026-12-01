// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.input

import lucuma.ui.input.facade.Inputmask
import munit.FunSuite

/** Acceptance is checked with Inputmask's own regex engine, whose dialect differs from Scala's. */
final class MasksSuite extends FunSuite:
  private def matches(pattern: String, s: String): Boolean =
    Inputmask.isValid(s, Masks.regexOptions(pattern).toJs)

  test("range emits Inputmask-safe alternations") {
    assertEquals(Masks.range(0, 23, 2), "([0-1][0-9]|[2][0-3])")
    assertEquals(Masks.range(0, 59, 2), "([0-5][0-9])")
    assertEquals(Masks.range(0, 90, 2), "([0-8][0-9]|[9][0])")
    assertEquals(Masks.range(1, 12, 2), "([0][1-9]|[1][0-2])")
    assertEquals(Masks.range(0, 359, 3), "([0-2][0-9]{2}|[3][0-5][0-9])")
  }

  test("range matches exactly its integers") {
    val pattern: String = Masks.range(7, 123, 3)
    (0 to 999).foreach: n =>
      val s: String = f"$n%03d"
      assertEquals(matches(pattern, s), 7 <= n && n <= 123, s)
  }

  test("segment makes leading zeros optional") {
    val hours: String = Masks.segment(23, 2)
    assertEquals(hours, "([0-9]|[0-1][0-9]|[2][0-3])")
    List("0", "3", "03", "12", "23").foreach(s => assert(matches(hours, s), s))
    List("24", "123", "a").foreach(s => assert(!matches(hours, s), s))
  }

  test("segment with more digits") {
    val percent: String = Masks.segment(100, 3)
    assertEquals(percent, "([0-9]{1,2}|[0][0-9]{2}|[1][0][0])")
    List("7", "42", "99", "100", "007").foreach(s => assert(matches(percent, s), s))
    List("101", "999").foreach(s => assert(!matches(percent, s), s))
  }

  test("durations have unbounded hours") {
    List("5:3", "5:03", "05:03", "10:03", "27777:46").foreach: s =>
      assert(matches(Masks.DurationHm, s), s)
    List("5:3:9", "10:03:09", "27777:46:05", "0:00:00.004").foreach: s =>
      assert(matches(Masks.DurationHms, s), s)
    List("1:000", "a:00", "1:00:00").foreach(s => assert(!matches(Masks.DurationHm, s), s))
    List("5:3", "1:30", "1:30:05", "27777:46:05").foreach: s =>
      assert(matches(Masks.DurationHmOptS, s), s)
    List("1:30:05.1", "1:30:", "a:00").foreach(s => assert(!matches(Masks.DurationHmOptS, s), s))
  }

  test("numeric patterns") {
    val signed: String = Masks.decimalPattern(20, 3, allowMinus = true)
    List("-19.267", "12.5", ".5", "0.000", "222468508").foreach(s => assert(matches(signed, s), s))
    List("1.2345", "abc").foreach(s => assert(!matches(signed, s), s))
    assert(matches(Masks.scientific(2, Some(3), 2, allowMinus = true), "1.5e-05"))
    assert(!matches(Masks.scientific(1, Some(3), 2, allowMinus = false), "6.91507e-21"))
    assert(matches(Masks.scientific(1, None, 2, allowMinus = false), "6.91507e-21"))
    assert(matches(Masks.integerPattern(allowMinus = false, integerDigits = Some(4)), "2048"))
    assert(!matches(Masks.integerPattern(allowMinus = false, integerDigits = Some(4)), "20480"))
  }

  // Inputmask doubles the commas after an element with decimals when the element can be empty.
  test("comma list of decimals") {
    val dithers: String = Masks.commaList(Masks.nonEmptyDecimalPattern(3, 1, allowMinus = true))
    List("3.0,5.0,-3.0,-0.5,0.0", "3,5,-3", "3.0, 5.0", ".5,1", "-.5,.5", "-7.5").foreach: s =>
      assert(matches(dithers, s), s)
    List("3,,5", "3.05,1", "1234,5", "3,").foreach(s => assert(!matches(dithers, s), s))
  }

  test("Ra accepts canonical and short forms") {
    List("03:39:59.344", "3:9:5.5", "23:59:59", "00:00:00.1").foreach: s =>
      assert(matches(Masks.Ra, s), s)
  }

  test("Ra rejects out of range and too many decimals") {
    List("24:00:00", "12:60:00", "12:30:45.1234", "12:30").foreach: s =>
      assert(!matches(Masks.Ra, s), s)
    // Seconds are validated on blur by the parser, not by the mask.
    assert(matches(Masks.Ra, "12:30:60"))
  }

  test("Dec accepts signed and unsigned forms") {
    List("+20:48:14.90", "-5:3:2", "90:00:00", "00:00:00.00").foreach: s =>
      assert(matches(Masks.Dec, s), s)
  }

  test("Dec rejects out of range") {
    List("91:00:00", "+-1:00:00", "20:48:14.901").foreach(s => assert(!matches(Masks.Dec, s), s))
  }

  test("accepts allows the empty text and rejects text the mask can't hold") {
    val options: InputmaskOptions = Masks.decimalOptions(Some(3), allowMinus = false, None)
    List("", "12.345", "0.5").foreach(s => assert(options.accepts(s), s))
    List("12.34567", "1e-7", "-1").foreach(s => assert(!options.accepts(s), s))
  }
