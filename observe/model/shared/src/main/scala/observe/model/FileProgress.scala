// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.model

import cats.Eq
import cats.derived.*
import io.circe.Decoder
import io.circe.Encoder
import io.circe.JsonObject
import io.circe.syntax.*
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.odb.json.time.transport.given
import observe.model.dhs.ImageFileId

enum ScorpioChannel(val tag: String) derives Enumerated:
  case G extends ScorpioChannel("g")
  case R extends ScorpioChannel("r")
  case I extends ScorpioChannel("i")
  case Z extends ScorpioChannel("z")

enum FileStage(val tag: String) derives Enumerated:
  case Exposure   extends FileStage("Exposure")
  case ReadingOut extends FileStage("ReadingOut")
  case Writing    extends FileStage("Writing")
  case Done       extends FileStage("Done")
  case Failed     extends FileStage("Failed")

/**
 * The progress of one file of a step that writes several. The channel, and with it the exposure
 * number and the times, is unknown until the instrument tells which channel wrote the file.
 */
case class FileProgress(
  file:      ImageFileId,
  channel:   Option[ScorpioChannel],
  exposure:  Option[Int],
  total:     Option[TimeSpan],
  remaining: Option[TimeSpan],
  stage:     FileStage,
  overdue:   Boolean
) derives Eq

object FileProgress:
  given Encoder.AsObject[FileProgress] = Encoder.AsObject.instance: f =>
    JsonObject(
      "file"      -> f.file.asJson,
      "channel"   -> f.channel.asJson,
      "exposure"  -> f.exposure.asJson,
      "total"     -> f.total.asJson,
      "remaining" -> f.remaining.asJson,
      "stage"     -> f.stage.asJson,
      "overdue"   -> f.overdue.asJson
    )

  given Decoder[FileProgress] = Decoder.instance: c =>
    for
      file      <- c.downField("file").as[ImageFileId]
      channel   <- c.downField("channel").as[Option[ScorpioChannel]]
      exposure  <- c.downField("exposure").as[Option[Int]]
      total     <- c.downField("total").as[Option[TimeSpan]]
      remaining <- c.downField("remaining").as[Option[TimeSpan]]
      stage     <- c.downField("stage").as[FileStage]
      overdue   <- c.downField("overdue").as[Boolean]
    yield FileProgress(file, channel, exposure, total, remaining, stage, overdue)
