// Copyright (c) 2016-2025 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.visualization

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import japgolly.scalajs.react.hooks.Hooks.*
import lucuma.react.common.Css
import lucuma.react.common.ReactFnProps
import lucuma.ui.aladin.facade.CssCanvasUtils
import lucuma.ui.aladin.facade.CssChangeDetector

/**
 * Props for VisibilityManager component
 */
case class VisibilityManager(
  cssClasses: List[Css],
  onVisibilityChange: (Css, Boolean) => IO[Unit] = (_, _) => IO.unit,
  autoDetectChanges: Boolean = true
) extends ReactFnProps(VisibilityManager.component)

/**
 * Component to manage visibility of visualization elements
 * Provides unified control for both SVG and canvas rendering
 */
object VisibilityManager {
  
  private type Props = VisibilityManager
  
  private val component =
    ScalaFnComponent[Props] { props =>
      // Start CSS change detection if enabled
      useEffectWithDeps(props.autoDetectChanges) { enabled =>
        Callback {
          if (enabled) {
            CssChangeDetector.startDetection(() => {
              // Trigger visibility change callbacks when CSS changes
              props.cssClasses.foreach { css =>
                props.onVisibilityChange(css, CssCanvasUtils.isVisible(css)).unsafeRunAndForget()
              }
            })
          }
        } >> Callback(CssChangeDetector.stopDetection())
      }
      
      <.div(
        ^.cls := "visibility-manager",
        props.cssClasses.map { css =>
          <.div(
            ^.key := css.htmlClass,
            ^.cls := "visibility-control",
            <.label(
              ^.htmlFor := s"visibility-${css.htmlClass}",
              s"Show ${css.htmlClass}"
            ),
            <.input(
              ^.`type` := "checkbox",
              ^.id := s"visibility-${css.htmlClass}",
              ^.checked := CssCanvasUtils.isVisible(css),
              ^.onChange ==> { (e: ReactEventFromInput) =>
                val visible = e.target.checked
                CssCanvasUtils.setVisibility(css, visible)
                props.onVisibilityChange(css, visible).unsafeRunAndForget()
                Callback.empty
              }
            )
          )
        }.toTagMod
      )
    }
  
  /**
   * Convenience method to set visibility of multiple elements
   */
  def setVisibility(cssClasses: List[Css], visible: Boolean): IO[Unit] = IO {
    cssClasses.foreach(CssCanvasUtils.setVisibility(_, visible))
  }
  
  /**
   * Convenience method to toggle visibility of multiple elements
   */
  def toggleVisibility(cssClasses: List[Css]): IO[Unit] = IO {
    cssClasses.foreach(CssCanvasUtils.toggleVisibility)
  }
  
  /**
   * Get current visibility state of multiple elements
   */
  def getVisibilityStates(cssClasses: List[Css]): Map[Css, Boolean] = {
    cssClasses.map(css => css -> CssCanvasUtils.isVisible(css)).toMap
  }
}