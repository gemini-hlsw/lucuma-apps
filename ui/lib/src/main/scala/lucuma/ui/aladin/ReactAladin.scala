// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin

import cats.syntax.all.*
import crystal.react.hooks.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.ReactCats.*
import japgolly.scalajs.react.hooks.*
import japgolly.scalajs.react.hooks.Hooks.UseState
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.math.*
import lucuma.react.common.*
import lucuma.ui.aladin.facade.*
import lucuma.ui.reusability.given
import org.scalajs.dom.AbortController
import org.scalajs.dom.AbortSignal
import org.scalajs.dom.EventListenerOptions
import org.scalajs.dom.MouseEvent
import org.scalajs.dom.html

import scala.scalajs.js

object EventListenerOptions:
  def apply(
    capture: Boolean = false,
    signal:  js.UndefOr[AbortSignal] = js.undefined
  ): EventListenerOptions =
    js.Dynamic
      .literal(
        capture = capture,
        signal = signal
      )
      .asInstanceOf[EventListenerOptions]

extension (a: Aladin)
  def size: Size = Size(a.getSize()(0), a.getSize()(1))

  def isZooming: Boolean =
    a.view.zoom.isZooming.toOption.getOrElse(false)

  // aladin-lite 3.9 can report a 180 degree vertical fov after a resize, so derive it instead
  def fov: Fov =
    val x = a.getFov()(0)
    val w = a.getSize()(0)
    Fov(
      Angle.fromDoubleDegrees(x),
      Angle.fromDoubleDegrees(if w > 0 then (x * a.getSize()(1) / w).min(180) else x)
    )

  def onPositionChangedCB(cb: PositionChanged => Callback): Callback =
    Callback(
      a.on("positionChanged", (o: JsPositionChanged) => cb(PositionChanged.fromJs(o)).runNow())
    )

  def onZoomCB(cb: Fov => Callback): Callback =
    Callback(a.on("zoomChanged", (_: Double) => cb(fov).runNow()))

  // aladin only emits zoomChanged when the horizontal fov changes.
  def onResizeChangedCB(cb: Fov => Callback): Callback =
    Callback(a.on("resizeChanged", (_: Double, _: Double) => cb(fov).runNow()))

  def onZoomCB(cb: => Callback): Callback =
    Callback(a.on("zoomChanged", (_: Double) => cb.runNow()))

  def onFullScreenToggleCB(cb: Boolean => Callback): Callback =
    Callback(a.on("fullScreenToggled", (t: Boolean) => cb(t).runNow()))

  def onFullScreenToggleCB(cb: => Callback): Callback =
    Callback(a.on("fullScreenToggled", (_: Boolean) => cb.runNow()))

  def onMouseMoveCB(cb: MouseMoved => Callback): Callback =
    Callback(a.on("mouseMove", (t: JsMouseMoved) => cb(MouseMoved.fromJs(t)).runNow()))

  def onClickCB(cb: AladinClick => Callback): Callback =
    Callback(a.on("click", (t: JsClick) => cb(AladinClick.fromJs(t)).runNow()))

  def pixelScale: PixelScale =
    PixelScale(a.getSize()(0) / a.getFov()(0), a.getSize()(1) / a.getFov()(1))

  /**
   * Canvas pixel position of the coordinates using aladin's current projection and view. None if
   * the projection can't place them, e.g. on the far hemisphere. Positions outside the canvas are
   * returned as they are.
   */
  def world2pixel(c: Coordinates): Option[(Double, Double)] =
    a.world2pix(c.ra.toAngle.toDoubleDegrees, Angle.toSignedDoubleDegrees(c.dec.toAngle))
      .toOption
      .filter(r => r.length >= 2 && r(0).isFinite && r(1).isFinite)
      .map(r => (r(0), r(1)))

  def applyZoom(zoomFactor: Double, duration: Int = 200): Callback =
    Callback(a.view.zoom.applyZoom(ZoomTo(zoomFactor, duration)))

  def increaseZoomCB(f: Double, duration: Int): Callback =
    applyZoom(a.getZoomFactor() / f, duration)

  def increaseZoomCB(f: Double, duration: Int, minFov: Angle): Callback =
    if (fov.x.toMicroarcseconds / f < minFov.toMicroarcseconds) setFovCB(Fov.square(minFov))
    else increaseZoomCB(f, duration)

  def decreaseZoomCB: Callback =
    Callback(a.decreaseZoom())

  def decreaseZoomCB(f: Double): Callback =
    applyZoom(a.getZoomFactor() * f)

  def decreaseZoomCB(f: Double, duration: Int): Callback =
    applyZoom(a.getZoomFactor() * f, duration)

  def recalculateViewCB: Callback =
    Callback(a.recalculateView())

  def requestRedrawCB: Callback =
    Callback(a.requestRedraw())

  def gotoRaDecCB(c: Coordinates): Callback =
    Callback(a.gotoRaDec(c.ra.toAngle.toDoubleDegrees, c.dec.toAngle.toSignedDoubleDegrees))

  def setFovCB(f: Fov): Callback =
    Callback(a.setFov(f.x.toDoubleDegrees))

  def setViewMode(m: ViewMode): Callback =
    Callback(a.view.setMode(m.value))

case class ReactAladin(
  clazz:          Css = Css.Empty,
  options:        AladinOptions = AladinOptions.Default,
  survey:         ImageSurvey = ImageSurvey.DSS,
  onMirror:       Option[HipsMirror] => Callback = _ => Callback.empty,
  customize:      js.UndefOr[Aladin => Callback] = js.undefined,
  panningEnabled: Boolean = true,
  modifiers:      Seq[TagMod] = Seq.empty
) extends ReactFnProps(ReactAladin):
  inline def addModifiers(modifiers: Seq[TagMod]) = copy(modifiers = this.modifiers ++ modifiers)
  inline def withMods(mods:          TagMod*)     = addModifiers(mods)
  inline def apply(mods:             TagMod*)     = addModifiers(mods)

object ReactAladin
    extends ReactFnComponent[ReactAladin](props =>
      def cleanupListener(
        abortRef: UseState[Option[AbortController]]
      ): Callback =
        abortRef.value
          .map: c =>
            Callback(c.abort()) *> abortRef.setState(none)
          .getOrEmpty

      def setupListener(aladin: Aladin, abortRef: UseState[Option[AbortController]]): Callback =
        val catalogCanvas = aladin.view.catalogCanvas
        val controller    = new AbortController()

        val listener: js.Function1[MouseEvent, Unit] = (e: MouseEvent) => {
          e.stopImmediatePropagation()
          e.preventDefault()
        }

        val options = EventListenerOptions(capture = true, signal = controller.signal)

        Callback(catalogCanvas.addEventListener("mousedown", listener, options)) *>
          Callback(catalogCanvas.addEventListener("wheel", listener, options)) *>
          abortRef.setState(Some(controller))

      def disablePanning(
        aladin:   Aladin,
        abortRef: UseState[Option[AbortController]]
      ): Callback =
        abortRef.value.map(c => Callback(c.abort())).getOrEmpty *> setupListener(aladin, abortRef)

      def disposeAladin(a: Aladin): Callback =
        Callback {
          a.view.resizeObserver.foreach(_.disconnect())
          // aladin-lite has no destroy API we need to reach into the internals to clean listeners
          a.callbacksByEventName = js.Dictionary.empty
        }

      def createAladin(
        e:         html.Div,
        aladinRef: UseState[Option[Aladin]],
        instance:  Hooks.UseRef[Option[Aladin]],
        abortRef:  UseState[Option[AbortController]],
        props:     ReactAladin,
        mirror:    Option[HipsMirror]
      ): Callback =
        CallbackTo(A.aladin(e, AladinOptions.withSurvey(props.options, mirror))).flatMap { a =>
          // aladin-lite 3.9 starts its camera at the window size and keeps the pixel scale on
          // every resize, which changes the fov.
          def resizeKeepingFov(fov: Double): Unit =
            a.view.wasm.resize(a.getSize()(0), a.getSize()(1))
            a.setFov(fov): Unit

          Callback {
            resizeKeepingFov(props.options.fov.getOrElse(a.getFov()(0)))
            a.view.debounceResize = () => resizeKeepingFov(a.getFov()(0))
          } *>
            aladinRef.setState(Some(a)) *>
            instance.set(Some(a)) *>
            props.customize.fold(Callback.empty)(f => f(a)) *>
            disablePanning(a, abortRef).unless_(props.panningEnabled)
        }

      def clearImageLayers(a: Aladin): Callback =
        Callback(a.getStackLayers().toList.foreach(a.removeImageLayer))

      for {
        aladinRef    <- useState(none[Aladin])
        instance     <- useRef(none[Aladin])
        r            <- useRefToVdom[html.Div]
        abortRef     <- useState(none[AbortController])
        failed       <- useState(false)
        started      <- useRef(false)
        latestMirror <- useRef(none[HipsMirror])
        mirrorPot    <- useStream(props.survey)(HipsResolver.watch)
        mirror        = mirrorPot.toOption
        _            <- useEffectOnMount(
                          // Cleanup listeners on unmount.
                          CallbackTo(instance.get.flatMap(_.map(disposeAladin).getOrEmpty))
                        )
        // Aladin waits for the probe, so it never falls back to its CDS default. With no mirror up
        // it starts without images and still draws the overlays.
        _            <- useEffectWithDeps(mirror):
                          case None    => Callback.empty
                          case Some(m) =>
                            val create: Callback =
                              (instance.get, latestMirror.get, r.get).tupled.flatMap:
                                case (None, latest, Some(e)) =>
                                  createAladin(e, aladinRef, instance, abortRef, props, latest)
                                case (None, _, _)            => started.set(false)
                                case _                       => Callback.empty
                            latestMirror.set(m) *>
                              props.onMirror(m) *>
                              instance.get.flatMap:
                                case Some(a)               =>
                                  m.fold(clearImageLayers(a))(u => Callback(a.setBaseImageLayer(u.url)))
                                case None if started.value => Callback.empty
                                case None                  =>
                                  started.set(true) *>
                                    (AsyncCallback.fromJsPromise(A.init) >> create.asAsyncCallback)
                                      .handleError: t =>
                                        (Callback.warn(s"Aladin failed to initialize: ${t.getMessage}") *>
                                          failed.setState(true)).asAsyncCallback
                                      .toCallback
        _            <- useEffectWithDeps(props.panningEnabled): enabled =>
                          aladinRef.value
                            .map: aladin =>
                              if enabled then cleanupListener(abortRef) else disablePanning(aladin, abortRef)
                            .getOrEmpty
      } yield
        if failed.value then
          <.div(props.clazz |+| AladinStyles.AladinLoadError, ^.key := "aladin-load-error")(
            <.span(
              "Aladin sky viewer could not start. It requires a browser with WebGL2 support. ",
              <.a(
                ^.href   := "https://get.webgl.org/webgl2/",
                ^.target := "_blank",
                ^.rel    := "noopener noreferrer",
                "Check WebGL2 in your browser"
              ),
              "."
            )
          )
        else <.div(props.clazz, ^.untypedRef := r)
    )
