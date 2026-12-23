// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.model.sequence.exposure.ExposureRule
import lucuma.core.model.sequence.exposure.ExposureRules
import lucuma.core.syntax.timespan.*
import lucuma.core.util.TimeSpan
import lucuma.ui.input.InputCodec
import munit.FunSuite

final class ExposureTimeRulesSuite extends FunSuite:

  private def errors(codec: InputCodec[Option[TimeSpan]], text: String): List[String] =
    codec.valid.getValid(text).left.toOption.toList.flatMap(_.toList.map(_.value))

  test("an exposure below the instrument minimum is rejected with the core message"):
    val codec = inputCodecs.exposureTimeSeconds(ExposureTimeRules(Instrument.GmosNorth.some))
    assertEquals(errors(codec, "0"), List("Exposure times for GMOS North must be at least 1 s."))
    assertEquals(codec.valid.getValid("1"), 1.secTimeSpan.some.asRight)

  test(
    "with no explicit read mode the minimum is that of the read mode for the shortest exposures"
  ):
    val codec = inputCodecs.exposureTimeMilliseconds(ExposureTimeRules(Instrument.Gnirs.some))
    assertEquals(errors(codec, "0.1"),
                 List("Exposure times for GNIRS very bright read mode must be at least 0.2 s.")
    )
    assertEquals(errors(codec, "0.2"), Nil)

  test("an explicit read mode raises the minimum"):
    val codec =
      inputCodecs.exposureTimeMilliseconds(
        ExposureTimeRules.gnirsSpectroscopy(GnirsReadMode.Faint.some)
      )
    assertEquals(errors(codec, "5"),
                 List("Exposure times for GNIRS faint read mode must be at least 9 s.")
    )

  // Either side of every read mode minimum, warning limit and switch between read modes.
  private val GnirsTimes: List[TimeSpan] =
    List(100L, 200L, 599L, 600L, 1000L, 1001L, 9000L, 18000L, 20000L, 20001L, 60000L, 60001L,
         300000L).map(TimeSpan.unsafeFromMicroseconds.compose(_ * 1000L))

  private def problems(rules: List[ExposureRule], time: TimeSpan): List[String] =
    ExposureRules.check(rules, time, ObserveClass.Science).map(_.message)

  test("GNIRS spectroscopy with no explicit read mode is checked in the read mode of each time"):
    GnirsTimes.foreach: t =>
      assertEquals(
        problems(ExposureTimeRules.gnirsSpectroscopy(none), t),
        problems(ExposureRules.gnirs(GnirsReadMode.forExposureTime(t)), t),
        s"at ${t.toMilliseconds} ms"
      )

  test("GNIRS imaging with no explicit read mode is checked in the read mode of each time"):
    GnirsTimes.foreach: t =>
      assertEquals(
        problems(ExposureTimeRules.gnirsImaging(none), t),
        problems(ExposureRules.gnirs(ExposureTimeRules.gnirsImagingAutoReadMode(t)), t),
        s"at ${t.toMilliseconds} ms"
      )

  test("GNIRS with no explicit read mode warns only of a long imaging exposure"):
    assertEquals(problems(ExposureTimeRules.gnirsSpectroscopy(none), 300.secTimeSpan), Nil)
    assertEquals(problems(ExposureTimeRules.gnirsImaging(none), 20.secTimeSpan), Nil)
    assertEquals(
      problems(ExposureTimeRules.gnirsImaging(none), 21.secTimeSpan),
      List(
        "Exposure times above 20 s are not recommended for GNIRS bright read mode where a lower read noise mode is normally used."
      )
    )

  test("warnings are not applied and an empty field is accepted"):
    val codec = inputCodecs.exposureTimeSeconds(ExposureTimeRules(Instrument.GmosNorth.some))
    assertEquals(errors(codec, "2000"), Nil)
    assertEquals(codec.valid.getValid(""), none[TimeSpan].asRight)

  test("errors report only the rules that make an exposure illegal"):
    val rules = ExposureTimeRules(Instrument.Flamingos2.some)
    assertEquals(
      ExposureTimeRules.errors(rules, 100.msTimeSpan),
      List(
        "Exposure times for Flamingos 2 bright read mode must be at least 2 s.",
        "Exposure times for Flamingos 2 must be a whole number of seconds."
      )
    )
    assertEquals(ExposureTimeRules.errors(rules, 2.secTimeSpan), Nil)
