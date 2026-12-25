// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import org.scalajs.dom.HTMLCanvasElement
import org.scalajs.dom.ResizeObserver

import scala.scalajs.js

enum ViewMode(val value: Int):
  case Pan               extends ViewMode(0)
  case Select            extends ViewMode(1)
  case ToolSimbadPointer extends ViewMode(2)
  case ToolColorPicker   extends ViewMode(3)

@js.native
trait AladinWasm extends js.Object:
  def resize(width: Double, height: Double): Unit = js.native

@js.native
trait AladinView extends js.Object:
  val wasm: AladinWasm                                    = js.native
  val zoom: Zoom                                          = js.native
  val realDragging: js.UndefOr[Boolean]                   = js.native
  val catalogCanvas: HTMLCanvasElement                    = js.native
  val aladin: JsAladin                                    = js.native
  val resizeObserver: js.UndefOr[ResizeObserver]          = js.native
  var debounceResize: js.Function0[Unit]                  = js.native
  def setMode(mode:          Int): Unit                   = js.native
  def requestRedraw(): Unit                               = js.native
  def addOverlay(overlay:    js.Object): Unit             = js.native
  def insertOverlay(overlay: js.Object, idx: Int): Unit   = js.native
  def removeOverlay(overlay: js.Object): Unit             = js.native
