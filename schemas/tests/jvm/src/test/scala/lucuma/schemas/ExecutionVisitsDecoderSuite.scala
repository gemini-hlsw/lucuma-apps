// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas

import io.circe.Decoder
import io.circe.Json
import io.circe.parser.parse
import lucuma.core.enums.Instrument
import lucuma.schemas.decoders.given
import lucuma.schemas.model.ExecutionVisits
import munit.FunSuite

class ExecutionVisitsDecoderSuite extends FunSuite:

  private def execution(telescopeConfig: String): Json =
    parse(s"""
      {
        "visits": {
          "matches": [{
            "id": "v-1d6",
            "instrument": "GMOS_NORTH",
            "effectiveTime": "2024-02-20T16:57:35.449178Z",
            "interval": { "start": "2024-02-20T16:57:35.922988Z", "end": "2024-02-20T16:57:53.062644Z" },
            "atomRecords": {
              "matches": [{
                "id": "a-13f62bd4-2347-464d-beff-2bfd98b54baf",
                "description": null,
                "executionState": "COMPLETED",
                "interval": { "start": "2024-02-20T16:57:36.744142Z", "end": "2024-02-20T16:57:53.062644Z" },
                "sequenceType": "ACQUISITION",
                "steps": {
                  "matches": [{
                    "id": "s-1c33173c-fb31-497c-8d9c-941c90ab796e",
                    "executionState": "COMPLETED",
                    "interval": { "start": "2024-02-20T16:57:36.744142Z", "end": "2024-02-20T16:57:53.062644Z" },
                    "stepConfig": { "stepType": "SCIENCE", "__typename": "Science" },
                    "telescopeConfig": $telescopeConfig,
                    "observeClass": "ACQUISITION",
                    "qaState": null,
                    "datasets": {
                      "matches": [{
                        "id": "d-756d",
                        "index": 1,
                        "filename": "N20240220S0001.fits",
                        "qaState": null,
                        "comment": null,
                        "interval": { "start": "2024-02-20T16:57:43.055454Z", "end": "2024-02-20T16:57:52.581255Z" },
                        "isWritten": true
                      }]
                    },
                    "gmosNorth": {
                      "exposure": { "microseconds": 1000000 },
                      "readout": { "xBin": "TWO", "yBin": "TWO", "ampCount": "TWELVE", "ampGain": "LOW", "ampReadMode": "FAST" },
                      "dtax": "ZERO",
                      "roi": "CCD2",
                      "gratingConfig": null,
                      "filter": "R_PRIME",
                      "fpu": null
                    }
                  }]
                }
              }]
            }
          }]
        }
      }
    """).fold(throw _, identity)

  private val offset: String =
    """{ "p": { "microarcseconds": 0 }, "q": { "microarcseconds": 0 } }"""

  private val decoder: Decoder[Option[ExecutionVisits]] =
    summon[Decoder[Option[ExecutionVisits]]]

  test("no visits"):
    assertEquals(decoder.decodeJson(Json.obj("visits" -> Json.obj("matches" -> Json.arr()))),
                 Right(None)
    )

  test("GMOS North visit"):
    val result: Decoder.Result[Option[ExecutionVisits]] = decoder.decodeJson(
      execution(s"""{ "offset": $offset, "guiding": "ENABLED", "purpose": "OBJECT" }""")
    )
    assertEquals(result.map(_.map(_.instrument)), Right(Some(Instrument.GmosNorth)))

  test("a failure reports its cause"):
    val result: Decoder.Result[Option[ExecutionVisits]] =
      decoder.decodeJson(execution(s"""{ "offset": $offset, "guiding": "ENABLED" }"""))
    assert(result.left.exists(_.getMessage.contains("telescopeConfig.purpose")), result.toString)
