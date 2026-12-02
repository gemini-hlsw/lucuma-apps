// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.syntax.all.*
import lucuma.core.model.TimingWindow

class TimingWindowImportSuite extends munit.FunSuite with TimingWindowTestHelpers:

  private def windows(input: String)(using munit.Location): List[TimingWindow] =
    TimingWindowImport
      .parse(input)
      .fold(es => fail(es.toList.map(_.display).mkString("\n")), _.toList.map(_.window))

  private def errors(input: String)(using munit.Location): List[ImportError] =
    TimingWindowImport.parse(input).fold(_.toList, ws => fail(s"Expected errors, got $ws"))

  private def assertError(input: String, line: Int, fragment: String)(using
    munit.Location
  ): Unit =
    val es = errors(input)
    assert(
      es.exists(e => e.line === line.some && e.message.contains(fragment)),
      s"No error on line $line containing '$fragment' in:\n${es.map(_.display).mkString("\n")}"
    )

  // ---------------------------------------------------------------------------------------------
  // Examples from the story

  test("header and comments"):
    assertEquals(
      windows(
        """# Type   Start (UT)            End or Duration       Repeat/Until         Period
          |Type     Start                 End/Duration          Repeat/Until         Period   # header line, ignored
          |Start (UT)           Duration  Repetitions   Period                         # header starting with Start, also ignored
          |
          |# Full-line comments and blank lines are ignored.
          |
          |include  2027-07-15 00:00:00   24:00                 # trailing comments are ignored too
          |""".stripMargin
      ),
      List(single("2027-07-15 00:00:00", hours(24)))
    )

  test("single windows"):
    assertEquals(
      windows(
        """include  2027-07-15 00:00:00   24:00                                      # July 15, all day (duration)
          |include  2027-07-15 00:00:00   2027-07-16 00:00:00                        # same window, given as an end
          |include  2027-07-15 00:00:00   24:00                 0                    # Repeat 0 = single window; no Period allowed
          |include  2027-10-01 00:00:00   72:00                                      # duration over 24 h: Oct 1 00:00 to Oct 4 00:00
          |include  2027-07-15 10:00:00   00:30:15                                   # duration with seconds
          |""".stripMargin
      ),
      List(
        single("2027-07-15 00:00:00", hours(24)),
        through("2027-07-15 00:00:00", "2027-07-16 00:00:00"),
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-10-01 00:00:00", hours(72)),
        single("2027-07-15 10:00:00", seconds(30 * 60 + 15))
      )
    )

  test("time spans with units"):
    assertEquals(
      windows(
        """include  2027-07-15 00:00:00   1d                                         # same as 24:00
          |include  2027-10-01 00:00:00   3d                                         # same as 72:00
          |include  2027-07-15 10:00:00   90m                                        # same as 01:30
          |include  2027-07-15 10:00:00   1.5h                                       # same as 01:30
          |include  2027-07-15 10:00:00   1h30m                                      # same as 01:30
          |include  2027-07-01 10:00:00   1h                    30                   1d           # 31 windows, 10–11 UT daily, July 1–31
          |include  2027-09-01 06:00:00   2h                    infinite             1w           # every Wednesday 06–08 UT, indefinitely
          |include  2027-07-01 08:00:00   2h                    29                   23h56m4.09s  # 30 windows repeating every sidereal day
          |""".stripMargin
      ),
      List(
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-10-01 00:00:00", hours(72)),
        single("2027-07-15 10:00:00", minutes(90)),
        single("2027-07-15 10:00:00", minutes(90)),
        single("2027-07-15 10:00:00", minutes(90)),
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        repeating("2027-09-01 06:00:00", hours(2), none, hours(168)),
        repeating("2027-07-01 08:00:00", hours(2), 29.some, Sidereal)
      )
    )

  test("windows with no end"):
    assertEquals(
      windows(
        """include  2027-08-01 10:00:00   forever                                    # open from Aug 1 10:00 UT onward
          |include  2027-08-01 10:00:00   0                                          # same, numeric alias
          |include  2027-08-01 10:00:00   00:00                                      # same, zero duration
          |include  2027-08-01 10:00:00   0h                                         # same, zero duration with a unit
          |""".stripMargin
      ),
      List.fill(4)(forever("2027-08-01 10:00:00"))
    )

  test("repeating windows: Repeat"):
    assertEquals(
      windows(
        """include  2027-07-01 10:00:00   01:00                 1                    24:00        # 2 windows: July 1 and July 2, 10–11 UT
          |include  2027-07-01 10:00:00   01:00                 30                   24:00        # 31 windows, 10–11 UT daily, July 1–31
          |include  2027-07-01 08:00:00   02:00                 29                   23:56:04.09  # 30 windows repeating every sidereal day
          |""".stripMargin
      ),
      List(
        repeating("2027-07-01 10:00:00", hours(1), 1.some, hours(24)),
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        repeating("2027-07-01 08:00:00", hours(2), 29.some, Sidereal)
      )
    )

  test("Period equal to Duration is rejected"):
    assertError(
      "include  2027-11-01 00:00:00   12:00                 3                    12:00",
      1,
      "Period must be greater than Duration"
    )

  test("repeating windows: Until"):
    assertEquals(
      windows(
        """include  2027-07-01 10:00:00   01:00                 2027-07-31           24:00        # date only = end of July 31: 31 windows (stored as Repeat 30)
          |include  2027-07-01 10:00:00   01:00                 2027-07-31 09:00:00  24:00        # last start must be ≤ July 31 09:00: 30 windows (Repeat 29)
          |include  2027-07-01 10:00:00   01:00                 2027-07-31 10:00:00  24:00        # a start exactly at Until is included: 31 windows (Repeat 30)
          |include  2027-07-01 10:00:00   01:00                 2027-07-01           24:00        # only the first start is on or before Until: single window (Repeat 0)
          |""".stripMargin
      ),
      List(
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        repeating("2027-07-01 10:00:00", hours(1), 29.some, hours(24)),
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        single("2027-07-01 10:00:00", hours(1))
      )
    )

  test("an Until date ends before 00:00 UT on the next day"):
    assertEquals(
      windows("include 2027-07-01 00:00:00 1h 2027-07-02 1d"),
      List(repeating("2027-07-01 00:00:00", hours(1), 1.some, hours(24)))
    )

  test("an Until date followed by one value is the date and the Period"):
    // Starts every 12 h from July 1 10:00 until before August 1 00:00: 62 windows.
    assertEquals(
      windows("include 2027-07-01 10:00:00 1h 2027-07-31 12:00"),
      List(repeating("2027-07-01 10:00:00", hours(1), 61.some, hours(12)))
    )

  test("repeating windows: infinite"):
    assertEquals(
      windows(
        """include  2027-09-01 06:00:00   02:00                 infinite             168:00       # every Wednesday 06–08 UT, indefinitely
          |include  2027-09-01 06:00:00   02:00                 -1                   168:00       # same, numeric alias
          |include  2027-09-01 06:00:00   02:00                 INFINITE             168:00
          |""".stripMargin
      ),
      List.fill(3)(repeating("2027-09-01 06:00:00", hours(2), none, hours(168)))
    )

  test("start formats"):
    assertEquals(
      windows(
        """include  2027-07-15 00:00:00   24:00                 # space-separated, with seconds
          |include  2027-07-15 00:00      24:00                 # space-separated, without seconds
          |include  2027-07-15T00:00:00Z  24:00                 # ISO 8601 with Z
          |include  2027-07-15T00:00:00   24:00                 # ISO 8601 without Z (UT assumed)
          |include  2027-07-15T00:00      24:00                 # ISO 8601 without seconds
          |""".stripMargin
      ),
      List.fill(5)(single("2027-07-15 00:00:00", hours(24)))
    )

  test("case"):
    assertEquals(
      windows(
        """INCLUDE  2027-07-15 00:00:00   24:00                 # Type is case-insensitive
          |Exclude  2027-07-15 06:00:00   01:00
          |include  2027-07-15 10:00:00   1H30M                 # units are case-insensitive
          |include  2027-08-01 10:00:00   Forever
          |""".stripMargin
      ),
      List(
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-07-15 06:00:00", hours(1), Exclude),
        single("2027-07-15 10:00:00", minutes(90)),
        forever("2027-08-01 10:00:00")
      )
    )

  test("type omitted"):
    assertEquals(
      windows(
        """2027-07-15 00:00:00   24:00                          # no Type: defaults to include
          |include  2027-07-15 00:00:00   24:00                 # same window, Type given
          |2027-07-01 10:00:00   1h       30          1d        # repeating window, Type omitted
          |exclude  2027-07-20 00:00:00   1d                    # lines with and without Type can be mixed
          |""".stripMargin
      ),
      List(
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-07-15 00:00:00", hours(24)),
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        single("2027-07-20 00:00:00", hours(24), Exclude)
      )
    )

  test("OT format"):
    assertEquals(
      windows(
        """Start (UT)           Duration  Repetitions   Period
          |2027-07-01 10:00:00   01:00     31           24:00:00.00  # 32 windows, July 1 – August 1 (Repeat 30 would end on July 31)
          |2027-07-15 00:00:00   24:00                               # one-time window for anytime on July 15
          |2027-08-01 10:00:00   00:00                               # a window open forever starting at 10 UT on August 1
          |""".stripMargin
      ),
      List(
        repeating("2027-07-01 10:00:00", hours(1), 31.some, hours(24)),
        single("2027-07-15 00:00:00", hours(24)),
        forever("2027-08-01 10:00:00")
      )
    )

  test("exclude windows"):
    assertEquals(
      windows(
        """exclude  2027-07-20 00:00:00   2027-07-23 00:00:00                        # single exclusion, July 20–22
          |exclude  2027-07-01 18:00:00   02:00                 30                   24:00   # 18–20 UT excluded every day in July (31 windows)
          |exclude  2027-07-01 18:00:00   02:00                 2027-07-31           24:00   # same, using Until
          |exclude  2027-09-03 00:00:00   24:00                 infinite             1w      # every Friday excluded, indefinitely
          |exclude  2027-12-01 00:00:00   forever                                    # nothing from Dec 1 onward
          |""".stripMargin
      ),
      List(
        through("2027-07-20 00:00:00", "2027-07-23 00:00:00", Exclude),
        repeating("2027-07-01 18:00:00", hours(2), 30.some, hours(24), Exclude),
        repeating("2027-07-01 18:00:00", hours(2), 30.some, hours(24), Exclude),
        repeating("2027-09-03 00:00:00", hours(24), none, hours(168), Exclude),
        forever("2027-12-01 00:00:00", Exclude)
      )
    )

  test("exclude windows alone are accepted"):
    assertEquals(
      windows("exclude 2027-12-01 00:00:00 forever"),
      List(forever("2027-12-01 00:00:00", Exclude))
    )

  test("CSV"):
    assertEquals(
      windows(
        """# Same windows as the examples above, comma-separated.
          |Type,Start,End/Duration,Repeat/Until,Period
          |include,2027-07-15 00:00:00,24:00,,                     # single window; empty fields are omitted
          |include,2027-07-15 00:00:00,2027-07-16 00:00:00,,       # single window given as an end
          |include,2027-08-01 10:00:00,forever,,                   # no end
          |include,2027-07-01 10:00:00,1h,30,1d                    # 31 windows, July 1–31
          |include,2027-07-01 10:00:00,1h,2027-07-31,1d            # same, using Until
          |exclude,2027-09-03T00:00:00Z,1d,infinite,1w             # ISO 8601 start, every Friday excluded
          |"include","2027-07-15 00:00:00","24:00","",""           # quoted fields, as some spreadsheets write them
          |,2027-07-15 00:00:00,24:00                              # empty Type = include
          |2027-07-15 00:00:00,24:00                               # Type omitted = include
          |include,2027-07-15 00:00:00,24:00                       # trailing empty fields may be left off
          |""".stripMargin
      ),
      List(
        single("2027-07-15 00:00:00", hours(24)),
        through("2027-07-15 00:00:00", "2027-07-16 00:00:00"),
        forever("2027-08-01 10:00:00"),
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        repeating("2027-07-01 10:00:00", hours(1), 30.some, hours(24)),
        repeating("2027-09-03 00:00:00", hours(24), none, hours(168), Exclude),
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-07-15 00:00:00", hours(24))
      )
    )

  // ---------------------------------------------------------------------------------------------
  // Input handling

  test("CSV is detected only outside comments"):
    assertEquals(
      windows("include 2027-07-15 00:00:00 24:00 # July 15, all day"),
      List(single("2027-07-15 00:00:00", hours(24)))
    )

  test("CSV fields may have spaces around them and around quotes"):
    assertEquals(
      windows("""include , "2027-07-15 00:00:00" , 1h , 30 , 1d"""),
      List(repeating("2027-07-15 00:00:00", hours(1), 30.some, hours(24)))
    )

  test("a # inside quotes is not a comment"):
    assertError(""""include#x",2027-07-15 00:00:00,24:00""", 1, "Unknown Type 'include#x'")

  test("unterminated quote"):
    assertError(""""include,2027-07-15 00:00:00,24:00""", 1, "Unterminated quote")

  test("byte order mark and CRLF line endings"):
    assertEquals(
      windows(
        "﻿Type,Start,End/Duration\r\ninclude,2027-07-15 00:00:00,24:00\r\n" +
          "exclude,2027-07-15 06:00:00,1h\r\n"
      ),
      List(
        single("2027-07-15 00:00:00", hours(24)),
        single("2027-07-15 06:00:00", hours(1), Exclude)
      )
    )

  test("header words are case-insensitive"):
    assertEquals(
      windows("TYPE START END\ninclude 2027-07-15 00:00:00 24:00"),
      List(single("2027-07-15 00:00:00", hours(24)))
    )

  test("tabs separate fields"):
    assertEquals(
      windows("include\t2027-07-15 00:00:00\t24:00"),
      List(single("2027-07-15 00:00:00", hours(24)))
    )

  test("one-digit hours"):
    assertEquals(
      windows("include 2027-07-15 10:00:00 1:30"),
      List(single("2027-07-15 10:00:00", minutes(90)))
    )

  test("input without windows is an error"):
    assertEquals(
      errors("# nothing here\n\nType Start End\n"),
      List(ImportError(none, "No timing windows found"))
    )

  test("every error is reported with its physical line number"):
    val es = errors(
      """# comment
        |
        |inclde   2027-07-15 00:00:00 24:00
        |include  2027-07-15 00:00:00 24:00
        |include  2027-07-15 00:00:00 30m1h
        |""".stripMargin
    )
    assertEquals(es.map(_.line), List(3.some, 5.some))

  // ---------------------------------------------------------------------------------------------
  // Rejections

  test("misspelled Type"):
    assertError("inclde 2027-07-15 00:00:00 24:00", 1, "Unknown Type 'inclde'")

  test("missing fields"):
    assertError("include 2027-07-15 00:00:00", 1, "End or Duration is missing")
    assertError("include", 1, "Start is missing")

  test("too many fields"):
    assertError("include 2027-07-15 00:00:00 1h 3 1d extra", 1, "Too many fields")
    assertError("include,2027-07-15 00:00:00,1h,3,1d,extra", 1, "Too many fields")

  test("invalid date-times"):
    assertError("include 2027-07-15t00:00:00 24:00", 1, "Invalid Start")
    assertError("include 2027-07-15T00:00:00z 24:00", 1, "Invalid Start")
    assertError("include 2027-07-15T00:00:00+01:00 24:00", 1, "Invalid Start")
    assertError("include 2027-07-15 00:00:00Z 24:00", 1, "Invalid Start")
    assertError("include 2027-07-15 00:00:00.5 24:00", 1, "Invalid Start")
    assertError("include 2027-02-30 00:00:00 24:00", 1, "Invalid Start")
    assertError("include 2027-07-15 24:00:00 1h", 1, "Invalid Start")

  test("units out of order or repeated"):
    assertError("include 2027-07-15 00:00:00 30m1h", 1, "Invalid Duration '30m1h'")
    assertError("include 2027-07-15 00:00:00 1h1h", 1, "Invalid Duration '1h1h'")

  test("minutes or seconds of 60 or more"):
    assertError("include 2027-07-15 00:00:00 01:75", 1, "Invalid Duration '01:75'")
    assertError("include 2027-07-15 00:00:00 01:00:60", 1, "Invalid Duration '01:00:60'")

  test("a number with no unit"):
    assertError("include 2027-07-15 00:00:00 5", 1, "needs a unit")

  test("Duration finer than a second"):
    assertError("include 2027-07-15 00:00:00 00:30:15.5", 1, "whole number of seconds")
    assertError("include 2027-07-15 00:00:00 0.001h", 1, "whole number of seconds")

  test("Period finer than a millisecond"):
    assertError("include 2027-07-15 00:00:00 1h 3 24:00:00.0005", 1, "whole number of milliseconds")

  test("Period with millisecond precision is accepted"):
    assertEquals(
      windows("include 2027-07-15 00:00:00 1h 3 24:00:00.001"),
      List(repeating("2027-07-15 00:00:00", hours(1), 3.some, seconds(BigDecimal("86400.001"))))
    )

  test("End not after Start"):
    assertError("include 2027-07-15 00:00:00 2027-07-15 00:00:00",
                1,
                "End must be later than Start"
    )

  test("an end date without a time"):
    assertError("include 2027-07-15 00:00:00 2027-07-16", 1, "Invalid End")

  test("Repeat with an end date-time or no end, including 0"):
    assertError("include 2027-07-15 00:00:00 2027-07-16 00:00:00 0",
                1,
                "Repeat/Until is not allowed"
    )
    assertError("include 2027-07-15 00:00:00 forever 0", 1, "Repeat/Until is not allowed")
    assertError("include 2027-07-15 00:00:00 00:00 3 1d", 1, "Repeat/Until is not allowed")

  test("Period rules"):
    assertError("include 2027-07-15 00:00:00 1h 3", 1, "Period is required")
    assertError("include 2027-07-15 00:00:00 1h 0 1d",
                1,
                "Period is not allowed for a single window"
    )
    assertError("include,2027-07-15 00:00:00,1h,,1d", 1, "Period is only allowed with Repeat/Until")
    assertError("include 2027-07-15 00:00:00 2h 3 1h", 1, "Period must be greater than Duration")

  test("Repeat values"):
    assertError("include 2027-07-15 00:00:00 1h -2 1d", 1, "expected 0 or more repetitions")
    assertError("include 2027-07-15 00:00:00 1h 1.5 1d", 1, "Invalid Repeat")
    assertError("include 2027-07-15 00:00:00 1h 3000000000 1d", 1, "Too many repetitions")
    assertError("include 2027-07-15 00:00:00 1s 9999-12-31 2s", 1, "Too many repetitions")

  test("Until before Start"):
    assertError("include 2027-07-15 10:00:00 1h 2027-07-14 1d", 1, "Until must not be earlier")
    assertError("include 2027-07-15 10:00:00 1h 2027-07-15 09:00:00 1d",
                1,
                "Until must not be earlier"
    )
