// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.utils

import japgolly.scalajs.react.Callback
import org.scalajs.dom

import scala.concurrent.duration.*
import scala.scalajs.js

/** Makes the browser save `content` as a file called `fileName`. */
def downloadText(fileName: String, mimeType: String, content: String): Callback =
  Callback:
    val blob   = new dom.Blob(js.Array(content), new dom.BlobPropertyBag { `type` = mimeType })
    val url    = dom.URL.createObjectURL(blob)
    val anchor = dom.document.createElement("a").asInstanceOf[dom.HTMLAnchorElement]
    anchor.href = url
    anchor.setAttribute("download", fileName)
    dom.document.body.appendChild(anchor)
    anchor.click()
    dom.document.body.removeChild(anchor)
    // Some browsers read the blob only after `click` returns, so the URL is revoked later.
    js.timers.setTimeout(10.seconds)(dom.URL.revokeObjectURL(url))
