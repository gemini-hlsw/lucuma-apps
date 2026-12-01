// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.Eq
import cats.data.EitherNec
import cats.data.NonEmptyList
import cats.data.ValidatedNec
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import explore.model.timingwindows.TimingWindowTokenizer.RawLine
import explore.model.timingwindows.TimingWindowTokenizer.TextFormat
import lucuma.core.enums.TimingWindowInclusion
import lucuma.core.model.TimingWindow
import lucuma.core.model.TimingWindowEnd
import lucuma.core.model.TimingWindowRepeat
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp

import java.time.LocalDate

/** An import problem, with the 1-based line it was found on when it belongs to one line. */
final case class ImportError(line: Option[Int], message: String) derives Eq:
  def display: String = line.fold(message)(l => s"Line $l: $message")

/** A timing window read from the given 1-based line. */
final case class ImportedWindow(line: Int, window: TimingWindow)

/**
 * Reads timing windows from text, either whitespace-separated or CSV. Each line holds Type, Start,
 * End or Duration, Repeat/Until and Period. The whole input is validated and every error is
 * reported; windows are only returned when there are no errors.
 */
object TimingWindowImport:
  /** The largest input accepted, in bytes. */
  val MaxInputBytes: Long = 1024L * 1024L

  private val MaxRepeat: BigInt = BigInt(Int.MaxValue)

  private val MicrosPerSecond: BigDecimal = BigDecimal(1_000_000)

  private val DateShape     = """\d{4}-\d{1,2}-\d{1,2}""".r
  private val DateShapeHead = """^\d{4}-\d{1,2}-\d{1,2}.*""".r
  private val TimeShape     = """\d{1,2}:\d{2}(:\d{2}(\.\d+)?)?""".r

  private val StartFormats =
    "expected YYYY-MM-DD HH:MM[:SS] or YYYY-MM-DDTHH:MM[:SS][Z]"

  private enum EndSpec:
    case At(end: Timestamp)
    case After(duration: TimeSpan)
    case Forever

  private enum RepeatSpec:
    case Times(n: BigInt)
    case Infinite
    case UntilDate(date: LocalDate)
    case UntilDateTime(until: Timestamp)

  // The text of each field of a line, before the fields are interpreted.
  private case class LineFields(
    inclusion: TimingWindowInclusion,
    start:     String,
    end:       String,
    repeat:    Option[String],
    period:    Option[String]
  )

  private def isDate(s: String): Boolean = DateShape.matches(s)

  private def startsWithDate(s: String): Boolean = DateShapeHead.matches(s)

  private def isTime(s: String): Boolean = TimeShape.matches(s)

  // Reads the optional Type, returning it and the remaining fields.
  private def splitType(
    fields: List[String],
    format: TextFormat
  ): Either[String, (TimingWindowInclusion, List[String])] =
    fields match
      case "" :: rest if format === TextFormat.Csv    =>
        (TimingWindowInclusion.Include, rest).asRight
      case h :: rest if h.equalsIgnoreCase("include") =>
        (TimingWindowInclusion.Include, rest).asRight
      case h :: rest if h.equalsIgnoreCase("exclude") =>
        (TimingWindowInclusion.Exclude, rest).asRight
      case all @ (h :: _) if startsWithDate(h)        =>
        (TimingWindowInclusion.Include, all).asRight
      case h :: _                                     =>
        s"Unknown Type '$h': expected include or exclude".asLeft
      case Nil                                        =>
        "Empty line".asLeft

  private def csvFields(fields: List[String]): Either[String, LineFields] =
    splitType(fields, TextFormat.Csv).flatMap { (inclusion, rest) =>
      def opt(i: Int): Option[String] = rest.lift(i).filter(_.nonEmpty)
      for
        start <- opt(0).toRight("Start is missing")
        end   <- opt(1).toRight("End or Duration is missing")
        _     <- Either.raiseWhen(rest.length > 4)("Too many fields")
      yield LineFields(inclusion, start, end, opt(2), opt(3))
    }

  private def whitespaceFields(tokens: List[String]): Either[String, LineFields] =
    splitType(tokens, TextFormat.Whitespace).flatMap { (inclusion, rest) =>
      // Start always has a time, so a date is always joined with the next token.
      val startAndRest: Either[String, (String, List[String])] = rest match
        case d :: t :: tail if isDate(d) => (s"$d $t", tail).asRight
        case s :: tail                   => (s, tail).asRight
        case Nil                         => "Start is missing".asLeft

      // An end date is joined with a following time; a date alone is reported as invalid.
      def endAndRest(r: List[String]): Either[String, (String, List[String])] = r match
        case d :: t :: tail if isDate(d) && isTime(t) => (s"$d $t", tail).asRight
        case e :: tail                                => (e, tail).asRight
        case Nil                                      => "End or Duration is missing".asLeft

      // Period always follows Until, so an Until date followed by exactly one more token is the
      // date and the Period, while one followed by two or more is a date-time and the Period.
      def repeatAndPeriod(r: List[String]): Either[String, (Option[String], Option[String])] =
        r match
          case Nil                                          => (none, none).asRight
          case d :: p :: Nil if isDate(d)                   => (d.some, p.some).asRight
          case d :: t :: tail if isDate(d) && tail.nonEmpty =>
            Either
              .raiseWhen(tail.length > 1)("Too many fields")
              .as((s"$d $t".some, tail.headOption))
          case x :: tail                                    =>
            Either.raiseWhen(tail.length > 1)("Too many fields").as((x.some, tail.headOption))

      for
        (start, r1)      <- startAndRest
        (end, r2)        <- endAndRest(r1)
        (repeat, period) <- repeatAndPeriod(r2)
      yield LineFields(inclusion, start, end, repeat, period)
    }

  private def parseDateTime(s: String): Option[Timestamp] =
    TimingWindowParsers.dateTime.parseAll(s).toOption.flatMap(Timestamp.fromLocalDateTime)

  private def parseStart(s: String): Either[String, Timestamp] =
    parseDateTime(s).toRight(s"Invalid Start '$s': $StartFormats")

  // Reads a time span, which must be a whole multiple of `precisionSeconds`.
  private def parseSpan(
    s:                String,
    name:             String,
    precisionSeconds: BigDecimal,
    precisionText:    String
  ): Either[String, TimeSpan] =
    val seconds: Either[String, BigDecimal] =
      TimingWindowParsers.hmsSpan
        .parseAll(s)
        .orElse(TimingWindowParsers.unitsSpan.parseAll(s))
        .orElse(
          TimingWindowParsers.bareNumber.parseAll(s).filterOrElse(_ === BigDecimal(0), ())
        )
        .leftMap(_ =>
          if TimingWindowParsers.bareNumber.parseAll(s).isRight then
            s"$name '$s' needs a unit (w, d, h, m or s)"
          else s"Invalid $name '$s': expected HH:MM[:SS[.sss]] or units such as 1d12h"
        )

    seconds.flatMap { secs =>
      if (secs / precisionSeconds).isWhole then
        Either
          .catchNonFatal((secs * MicrosPerSecond).toBigInt)
          .toOption
          .filter(_.isValidLong)
          .flatMap(µs => TimeSpan.fromMicroseconds(µs.toLong))
          .toRight(s"$name '$s' is too long")
      else s"$name '$s' must be a whole number of $precisionText".asLeft
    }

  private def parseEnd(s: String): Either[String, EndSpec] =
    if s.equalsIgnoreCase("forever") then EndSpec.Forever.asRight
    else if startsWithDate(s) then
      parseDateTime(s).map(EndSpec.At(_)).toRight(s"Invalid End '$s': $StartFormats")
    else
      parseSpan(s, "Duration", BigDecimal(1), "seconds").map: d =>
        if d.isZero then EndSpec.Forever else EndSpec.After(d)

  private def parseRepeat(s: String): Either[String, RepeatSpec] =
    if s.equalsIgnoreCase("infinite") then RepeatSpec.Infinite.asRight
    else if startsWithDate(s) then
      parseDateTime(s)
        .map(RepeatSpec.UntilDateTime(_))
        .orElse(TimingWindowParsers.date.parseAll(s).toOption.map(RepeatSpec.UntilDate(_)))
        .toRight(s"Invalid Until '$s': expected a date or date-time")
    else
      TimingWindowParsers.integer
        .parseAll(s)
        .leftMap(_ => s"Invalid Repeat '$s': expected a number of repetitions, infinite or a date")
        .flatMap:
          case n if n === BigInt(-1) => RepeatSpec.Infinite.asRight
          case n if n < 0            =>
            s"Invalid Repeat '$s': expected 0 or more repetitions, or -1 for infinite".asLeft
          case n                     => RepeatSpec.Times(n).asRight

  private def parsePeriod(s: String): Either[String, TimeSpan] =
    parseSpan(s, "Period", BigDecimal("0.001"), "milliseconds")

  private def repeatTimes(n: BigInt): Either[String, Option[PosInt]] =
    if n > MaxRepeat then s"Too many repetitions ($n): at most $MaxRepeat are allowed".asLeft
    else PosInt.from(n.toInt).toOption.asRight

  // The number of starts after `start`, every `period`, that are before `limit`, which must be
  // later than `start`.
  private def repetitionsBefore(start: Timestamp, limit: Timestamp, period: TimeSpan): BigInt =
    (BigInt(TimeSpan.between(start, limit).toMicroseconds) - 1) / period.toMicroseconds

  // The number of starts after `start`, every `period`, that are on or before `until`.
  private def repetitionsUpTo(start: Timestamp, until: Timestamp, period: TimeSpan): BigInt =
    BigInt(TimeSpan.between(start, until).toMicroseconds) / period.toMicroseconds

  private def build(
    inclusion: TimingWindowInclusion,
    start:     Timestamp,
    endSpec:   EndSpec,
    repeat:    Option[RepeatSpec],
    period:    Option[TimeSpan]
  ): Either[String, TimingWindow] =
    def single(kind: String, twEnd: Option[TimingWindowEnd]): Either[String, TimingWindow] =
      for
        _ <- Either.raiseWhen(repeat.isDefined)(s"Repeat/Until is not allowed for $kind")
        _ <- Either.raiseWhen(period.isDefined)(s"Period is not allowed for $kind")
      yield TimingWindow(inclusion, start, twEnd)

    endSpec match
      case EndSpec.At(at)          =>
        Either.raiseUnless(at > start)("End must be later than Start") >>
          single("a window given as an end date-time", TimingWindowEnd.At(at).some)
      case EndSpec.Forever         =>
        single("a window with no end", none)
      case EndSpec.After(duration) =>
        def window(repetition: Option[TimingWindowRepeat]): TimingWindow =
          TimingWindow(inclusion, start, TimingWindowEnd.After(duration, repetition).some)

        repeat match
          case None                                 =>
            Either.raiseWhen(period.isDefined)("Period is only allowed with Repeat/Until") >>
              window(none).asRight
          case Some(RepeatSpec.Times(n)) if n === 0 =>
            Either.raiseWhen(period.isDefined)("Period is not allowed for a single window") >>
              window(none).asRight
          case Some(r)                              =>
            for
              p     <- period.toRight("Period is required for a repeating window")
              _     <- Either.raiseUnless(p > duration)("Period must be greater than Duration")
              times <- r match
                         case RepeatSpec.Times(n)             => repeatTimes(n).map(_.some)
                         case RepeatSpec.Infinite             => none.asRight
                         case RepeatSpec.UntilDateTime(until) =>
                           Either.raiseWhen(until < start)(
                             "Until must not be earlier than Start"
                           ) >>
                             repeatTimes(repetitionsUpTo(start, until, p)).map(_.some)
                         case RepeatSpec.UntilDate(date)      =>
                           Timestamp
                             .fromLocalDateTime(date.plusDays(1).atStartOfDay)
                             .toRight(s"Until '$date' is out of range")
                             .flatTap(limit =>
                               Either.raiseUnless(limit > start)(
                                 "Until must not be earlier than Start"
                               )
                             )
                             .flatMap(limit => repeatTimes(repetitionsBefore(start, limit, p)))
                             .map(_.some)
            yield times match
              // Repeat count from Until is 0: a single window.
              case Some(None) => window(none)
              case Some(n)    => window(TimingWindowRepeat(p, n).some)
              case None       => window(TimingWindowRepeat(p, none).some)

  private def parseLine(format: TextFormat, raw: RawLine): EitherNec[String, TimingWindow] =
    val fields: Either[String, LineFields] = format match
      case TextFormat.Csv        => csvFields(raw.fields)
      case TextFormat.Whitespace => whitespaceFields(raw.fields)

    fields.toEitherNec.flatMap { f =>
      (parseStart(f.start).toValidatedNec,
       parseEnd(f.end).toValidatedNec,
       f.repeat.traverse(parseRepeat).toValidatedNec,
       f.period.traverse(parsePeriod).toValidatedNec
      ).tupled.toEither
        .flatMap((start, end, repeat, period) =>
          build(f.inclusion, start, end, repeat, period).toEitherNec
        )
    }

  /** Reads the timing windows in `input`, or every error found in it. */
  def parse(input: String): EitherNec[ImportError, NonEmptyList[ImportedWindow]] =
    val tokenized = TimingWindowTokenizer.tokenize(input)

    val results: List[ValidatedNec[ImportError, ImportedWindow]] =
      tokenized.lines.map:
        case Left(error) => error.invalidNec
        case Right(raw)  =>
          parseLine(tokenized.format, raw)
            .leftMap(_.map(ImportError(raw.line.some, _)))
            .map(ImportedWindow(raw.line, _))
            .toValidated

    results.sequence.toEither.flatMap(windows =>
      NonEmptyList.fromList(windows).toRightNec(ImportError(none, "No timing windows found"))
    )
