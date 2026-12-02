// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.timingwindows

import cats.Eq
import cats.syntax.all.*

import scala.annotation.tailrec

/**
 * Splits timing window text into lines of fields. It removes comments, blank lines and header
 * lines, and decides whether the input is CSV or whitespace-separated. Whitespace-separated lines
 * are split into tokens only: which tokens form a date-time depends on their position, which the
 * importer knows.
 */
object TimingWindowTokenizer:
  enum TextFormat:
    case Whitespace, Csv

  object TextFormat:
    given Eq[TextFormat] = Eq.fromUniversalEquals

  /**
   * The fields of one line. In CSV input an empty field means an omitted value, and trailing empty
   * fields are removed. `line` is the 1-based physical line number.
   */
  final case class RawLine(line: Int, fields: List[String])

  final case class Tokenized(format: TextFormat, lines: List[Either[ImportError, RawLine]])

  private val ByteOrderMark: String = "﻿"

  private val HeaderWords: Set[String] = Set("type", "start")

  private case class Scanned(content: String, hasComma: Boolean, unterminatedQuote: Boolean)

  // Removes a comment, which starts at a `#` outside double quotes.
  private def scan(line: String): Scanned =
    @tailrec
    def go(i: Int, inQuote: Boolean, hasComma: Boolean): Scanned =
      if i >= line.length then Scanned(line.trim, hasComma, inQuote)
      else
        line.charAt(i) match
          case '"'             => go(i + 1, !inQuote, hasComma)
          case '#' if !inQuote => Scanned(line.substring(0, i).trim, hasComma, false)
          case ',' if !inQuote => go(i + 1, inQuote, true)
          case _               => go(i + 1, inQuote, hasComma)
    go(0, false, false)

  // Splits on commas outside double quotes.
  private def splitCsv(content: String): List[String] =
    @tailrec
    def go(i: Int, start: Int, inQuote: Boolean, acc: List[String]): List[String] =
      if i >= content.length then (content.substring(start) :: acc).reverse
      else
        content.charAt(i) match
          case '"'             => go(i + 1, start, !inQuote, acc)
          case ',' if !inQuote => go(i + 1, i + 1, inQuote, content.substring(start, i) :: acc)
          case _               => go(i + 1, start, inQuote, acc)
    go(0, 0, false, Nil)

  private def unquote(field: String): Either[String, String] =
    val f = field.trim
    if f.length >= 2 && f.head === '"' && f.last === '"' then
      val inner = f.substring(1, f.length - 1)
      if inner.replace("\"\"", "").contains('"') then s"Misplaced quote in field $f".asLeft
      else inner.replace("\"\"", "\"").asRight
    else if f.contains('"') then s"Misplaced quote in field $f".asLeft
    else f.asRight

  private def isHeader(fields: List[String]): Boolean =
    fields.headOption
      .flatMap(_.trim.split("\\s+").headOption)
      .exists(w => HeaderWords.contains(w.toLowerCase))

  def tokenize(input: String): Tokenized =
    val scanned: List[(Int, Scanned)] =
      input
        .stripPrefix(ByteOrderMark)
        .split("\r\n|\r|\n", -1)
        .toList
        .zipWithIndex
        .map((line, idx) => (idx + 1, scan(line)))
        .filter(_._2.content.nonEmpty)

    val format: TextFormat =
      scanned.headOption
        .filter(_._2.hasComma)
        .as(TextFormat.Csv)
        .getOrElse(TextFormat.Whitespace)

    val lines: List[Either[ImportError, RawLine]] =
      scanned.flatMap { (line, s) =>
        val fields: Either[String, List[String]] =
          if s.unterminatedQuote then "Unterminated quote".asLeft
          else
            format match
              case TextFormat.Csv        =>
                splitCsv(s.content)
                  .traverse(unquote)
                  .map(_.reverse.dropWhile(_.isEmpty).reverse)
              case TextFormat.Whitespace =>
                s.content.split("\\s+").toList.asRight

        fields match
          case Left(message)                     => List(ImportError(line.some, message).asLeft)
          case Right(fs) if isHeader(fs)         => Nil
          case Right(fs) if fs.forall(_.isEmpty) => Nil
          case Right(fs)                         => List(RawLine(line, fs).asRight)
      }

    Tokenized(format, lines)
