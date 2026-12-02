// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.parse.Numbers.digit
import cats.parse.Numbers.digits
import cats.parse.Parser
import cats.parse.Parser.char
import cats.parse.Parser.ignoreCaseChar
import cats.parse.Parser0
import cats.syntax.all.*

import java.time.LocalDate
import java.time.LocalDateTime
import java.time.LocalTime

/**
 * Grammars for the individual fields of the timing window text format. Time spans are parsed into
 * an exact number of seconds so that the caller can check their precision before converting them.
 */
object TimingWindowParsers:
  private val twoDigits: Parser[Int] = (digit ~ digit).string.map(_.toInt)

  private val minutesOrSeconds: Parser[Int] = twoDigits.filter(_ < 60)

  private val fraction: Parser[String] = char('.') *> digits

  private val number: Parser[BigDecimal] = (digits ~ fraction.?).string.map(BigDecimal(_))

  /** `YYYY-MM-DD` */
  val date: Parser[LocalDate] =
    (digit.rep(4, 4).string ~ (char('-') *> twoDigits) ~ (char('-') *> twoDigits))
      .mapFilter { case ((y, m), d) => Either.catchNonFatal(LocalDate.of(y.toInt, m, d)).toOption }

  /** `HH:MM[:SS]` */
  val time: Parser[LocalTime] =
    (twoDigits ~ (char(':') *> twoDigits) ~ (char(':') *> twoDigits).?)
      .mapFilter { case ((h, m), s) =>
        Either.catchNonFatal(LocalTime.of(h, m, s.getOrElse(0))).toOption
      }

  /** `YYYY-MM-DD HH:MM[:SS]` or `YYYY-MM-DDTHH:MM[:SS][Z]`. */
  val dateTime: Parser[LocalDateTime] =
    (date ~ (char(' ').as(false) | char('T').as(true)) ~ time ~ char('Z').?)
      .mapFilter { case (((d, iso), t), z) =>
        Option.when(iso || z.isEmpty)(LocalDateTime.of(d, t))
      }

  /** `H+:MM[:SS[.f+]]`, in seconds. */
  val hmsSpan: Parser[BigDecimal] =
    (digits ~ (char(':') *> minutesOrSeconds) ~ (char(':') *> minutesOrSeconds ~ fraction.?).?)
      .map { case ((h, m), sf) =>
        val seconds: BigDecimal =
          sf.fold(BigDecimal(0))((s, f) => BigDecimal(f.fold(s.toString)(f => s"$s.$f")))
        BigDecimal(h) * 3600 + m * 60 + seconds
      }

  private def unit(c: Char, seconds: Int): Parser0[Option[BigDecimal]] =
    (number <* ignoreCaseChar(c)).map(_ * seconds).backtrack.?

  /** One or more number-unit pairs, in the order `w d h m s`, in seconds. */
  val unitsSpan: Parser0[BigDecimal] =
    (unit('w', 7 * 86400) ~ unit('d', 86400) ~ unit('h', 3600) ~ unit('m', 60) ~ unit('s', 1))
      .mapFilter { case ((((w, d), h), m), s) =>
        List(w, d, h, m, s).flatten.reduceOption(_ + _)
      }

  /** A number with no unit, which is accepted only when it is zero. */
  val bareNumber: Parser[BigDecimal] = number

  /** An integer with an optional leading minus sign. */
  val integer: Parser[BigInt] =
    (char('-').?.with1 ~ digits).string.map(BigInt(_))
