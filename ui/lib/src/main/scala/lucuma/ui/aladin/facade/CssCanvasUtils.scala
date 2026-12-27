// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.aladin.facade

import lucuma.react.common.Css
import org.scalajs.dom.CSSStyleDeclaration
import org.scalajs.dom.HTMLElement
import org.scalajs.dom.MutationObserver
import org.scalajs.dom.MutationObserverInit
import org.scalajs.dom.MutationRecord
import org.scalajs.dom.document
import org.scalajs.dom.window

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/**
 * Comprehensive style data for canvas rendering
 */
/** Diagonal lines filling a shape, the canvas version of the svg hatch patterns. */
case class CanvasHatch(angleDeg: Int, lineWidthArcsec: Double)

case class CanvasStyle(
  display:         String = "inline",
  stroke:          String = "white",
  strokeWidth:     Double = 1.0,
  fill:            String = "none",
  fillOpacity:     Double = 1.0,
  strokeDasharray: List[Double] = List.empty,
  strokeLinejoin:  String = "miter",
  alpha:           Double = 1.0,
  hatch:           Option[CanvasHatch] = None
):
  def hasFill: Boolean = fill.nonEmpty && fill != "none"

/**
 * Cache for CSS variable reads to improve performance
 */
case class StyleCache(
  styles:     Map[String, CanvasStyle] = Map.empty,
  lastUpdate: Long = System.currentTimeMillis()
)

/**
 * Utilities to extract Canvas styling from Css types using CSS variables
 */
object CssCanvasUtils:

  private var cache: StyleCache = StyleCache()
  private val CacheTTL          = 5000 // 5 seconds cache TTL

  /**
   * Extract comprehensive style from CSS using CSS variables. This is the unified method that
   * replaces the individual extract methods.
   */
  def extractStyle(css: Css): CanvasStyle =
    val className   = css.htmlClass
    val baseName    = s"--viz-${className.replace(" ", "-")}"
    val currentTime = System.currentTimeMillis()

    cache.styles.get(className) match
      case Some(style) if (currentTime - cache.lastUpdate) < CacheTTL =>
        style
      case _                                                          =>
        val style = readFromCssVariables(className, baseName)
        updateCache(className, style)
        style

  private val svgCache                =
    scala.collection.mutable.HashMap.empty[(String, String, String, String), CanvasStyle]
  private var svgCacheUpdated: Double = 0

  /**
   * Style the stylesheet gives an svg element, so the canvas follows the same rules as the SVG
   * overlays. It is read from a detached `svg.root > g.parent > tag.css`.
   */
  def svgStyle(root: Css, parent: Css, css: Css, tag: String): CanvasStyle =
    val now = js.Date.now()
    // The theme can change under us
    if now - svgCacheUpdated > CacheTTL then
      svgCache.clear()
      svgCacheUpdated = now
    svgCache.getOrElseUpdate(
      (root.htmlClass, parent.htmlClass, css.htmlClass, tag),
      probeSvgStyle(root.htmlClass, parent.htmlClass, css.htmlClass, tag)
    )

  private def probeSvgStyle(root: String, parent: String, css: String, tag: String): CanvasStyle =
    def element(tag: String, clazz: String) =
      val e = document.createElementNS("http://www.w3.org/2000/svg", tag)
      e.setAttribute("class", clazz)
      e

    val svg = element("svg", root)
    val g   = element("g", parent)
    val el  = element(tag, css)
    svg.setAttribute("style", "position: absolute; top: 0; left: 0; width: 0; height: 0")
    g.appendChild(el): Unit
    svg.appendChild(g): Unit
    document.body.appendChild(svg): Unit

    try
      val chain  = List(svg, g, el).map(window.getComputedStyle(_))
      val style  = chain.last
      val stroke = style.getPropertyValue("stroke")
      val fill   = style.getPropertyValue("fill")
      // Pattern fills are the hatches of visualization.hatchPatterns, which are not in the
      // DOM without the svg overlay, so angle and width follow the pattern's name
      val hatch  = Option.when(fill.startsWith("url(")):
        val widthVar =
          if fill.contains("selected") then "--hatch-line-width-selected" else "--hatch-line-width"
        CanvasHatch(
          if fill.contains("ifu2") then -45 else 45,
          parseDouble(style.getPropertyValue(widthVar)) / 1000
        )

      CanvasStyle(
        display =
          if chain.exists(_.getPropertyValue("display") == "none") then "none" else "inline",
        stroke = if stroke == "none" then "transparent" else stroke,
        strokeWidth = parsePixels(style.getPropertyValue("stroke-width")),
        fill = if hatch.isDefined then stroke else fill,
        fillOpacity =
          if hatch.isDefined then 0.08 else parseDouble(style.getPropertyValue("fill-opacity")),
        strokeDasharray = parseDashArray(style.getPropertyValue("stroke-dasharray")),
        strokeLinejoin = style.getPropertyValue("stroke-linejoin"),
        alpha = chain.map(c => parseDouble(c.getPropertyValue("opacity"))).product,
        hatch = hatch
      )
    finally document.body.removeChild(svg): Unit

  /**
   * Read all CSS variables for a given class
   */
  private def readFromCssVariables(className: String, baseName: String): CanvasStyle =
    val tempElement = document.createElement("div").asInstanceOf[HTMLElement]
    tempElement.className = className
    document.body.appendChild(tempElement): Unit

    try
      val computedStyle = window.getComputedStyle(tempElement)

      CanvasStyle(
        display = getCssVar(computedStyle, s"$baseName-display", "inline"),
        stroke = getCssVar(computedStyle, s"$baseName-stroke", "white"),
        strokeWidth = parsePixels(getCssVar(computedStyle, s"$baseName-stroke-width", "1px")),
        fill = getCssVar(computedStyle, s"$baseName-fill", "none"),
        fillOpacity = parseDouble(getCssVar(computedStyle, s"$baseName-fill-opacity", "1.0")),
        strokeDasharray =
          parseDashArray(getCssVar(computedStyle, s"$baseName-stroke-dasharray", "")),
        strokeLinejoin = getCssVar(computedStyle, s"$baseName-stroke-linejoin", "miter"),
        alpha = parseDouble(getCssVar(computedStyle, s"$baseName-alpha", "1.0"))
      )
    finally document.body.removeChild(tempElement): Unit

  /**
   * Get CSS variable value with fallback
   */
  private def getCssVar(
    computedStyle: CSSStyleDeclaration,
    varName:       String,
    fallback:      String
  ): String =
    val value = computedStyle.getPropertyValue(varName).trim
    if value.nonEmpty then value else fallback

  /**
   * Parse pixel values to double
   */
  private def parsePixels(value: String): Double =
    if value.endsWith("px") then value.dropRight(2).toDoubleOption.getOrElse(1.0)
    else value.toDoubleOption.getOrElse(1.0)

  /**
   * Parse double value with fallback
   */
  private def parseDouble(value: String): Double =
    value.toDoubleOption.getOrElse(1.0)

  /**
   * Parse stroke-dasharray string to list of doubles, skipping any entries that don't parse
   */
  private def parseDashArray(value: String): List[Double] =
    if value.isEmpty || value == "none" then List.empty
    else value.trim.split("[,\\s]+").toList.flatMap(_.stripSuffix("px").toDoubleOption)

  /**
   * Update cache with new style
   */
  private def updateCache(className: String, style: CanvasStyle): Unit =
    cache = cache.copy(
      styles = cache.styles + (className -> style),
      lastUpdate = System.currentTimeMillis()
    )

  /**
   * Clear cache (useful when CSS changes)
   */
  def clearCache(): Unit =
    cache = cache.copy(styles = Map.empty, lastUpdate = System.currentTimeMillis())

  /**
   * Check if an element should be displayed based on CSS variables
   */
  def isVisible(css: Css): Boolean =
    try extractStyle(css).display != "none"
    catch case _: Exception => true // Default to visible if there's an error

  /**
   * Set visibility of an element via CSS variables
   */
  def setVisibility(css: Css, visible: Boolean): Unit =
    val className = css.htmlClass
    // On body, where the stylesheet defaults are declared, or they would win over an inherited value
    document.body.style
      .setProperty(s"--viz-$className-display", if visible then "inline" else "none")

    // Clear cache to force refresh
    clearCache()

  /**
   * Toggle visibility of an element
   */
  def toggleVisibility(css: Css): Unit =
    setVisibility(css, !isVisible(css))

  /**
   * Extract stroke color from CSS using unified style extraction. Maintains backward compatibility
   * while using the new CSS variable system.
   */
  def extractColor(css: Css): String =
    try extractStyle(css).stroke
    catch case _: Exception => extractColorFromHardcodedMapping(css.htmlClass)

  /**
   * Fallback method with hardcoded color mappings
   */
  private def extractColorFromHardcodedMapping(className: String): String =
    // Map to actual CSS colors from visualization.scss
    className match
      // GMOS colors (from visualization.scss)
      case c if c.contains("gmos-science-ccd")          => "cyan"
      case c if c.contains("gmos-fpu")                  => "blue"
      case c if c.contains("gmos-patrol-field")         => "hsl(120deg 100% 50%)"  // Lime green
      case c if c.contains("patrol-field-intersection") => "hsl(120deg 100% 50%)"
      case c if c.contains("gmos-candidates-area")      => "lightgreen"
      case c if c.contains("gmos-probe-arm")            => "hsl(0deg 67.9% 41.6%)" // Dark red

      // Flamingos2 colors
      case c if c.contains("flamingos2-science")      => "cyan"
      case c if c.contains("flamingos2-fpu")          => "blue"
      case c if c.contains("flamingos2-patrol-field") => "hsl(120deg 100% 50%)"
      case c if c.contains("flamingos2-candidates")   => "lightgreen"
      case c if c.contains("flamingos2-probe-arm")    => "hsl(0deg 67.9% 41.6%)"

      // AGS colors
      case c if c.contains("ags-fast")   => "#00E676"
      case c if c.contains("ags-medium") => "#FFC107"
      case c if c.contains("ags-slow")   => "#FF5252"

      // Guide star colors
      case c if c.contains("guide-star-candidate") => "#E91E63"
      case c if c.contains("guide-star")           => "cyan"

      // Target colors
      case c if c.contains("circle-target")    => "yellow"
      case c if c.contains("crosshair-target") => "yellow"
      case c if c.contains("offset-position")  => "#03A9F4"

      // General polygon/shape colors
      case c if c.contains("viz-polygon")         => "white"
      case c if c.contains("viz-guides")          => "cyan"
      case c if c.contains("overlay-all-targets") => "yellow"

      // Default
      case _ => "white"

  /**
   * Extract line width from CSS using unified style extraction. Maintains backward compatibility
   * while using the new CSS variable system.
   */
  def extractLineWidth(css: Css): Double =
    try extractStyle(css).strokeWidth
    catch case _: Exception => extractLineWidthFromHardcodedMapping(css.htmlClass)

  /**
   * Fallback method with hardcoded line width mappings
   */
  private def extractLineWidthFromHardcodedMapping(className: String): Double =
    className match
      case c if c.contains("candidates-area") => 0.4
      case c if c.contains("fpu")             => 0.8
      case c if c.contains("patrol-field")    => 1.0
      case c if c.contains("probe-arm")       => 1.0 // No explicit width in CSS, default SVG
      case c if c.contains("science-ccd")     => 1.0 // No explicit width in CSS, default SVG
      case c if c.contains("guide-star")      => 1.0
      case c if c.contains("target")          => 1.0
      case _                                  => 1.0

  /**
   * Extract alpha (opacity) from CSS using unified style extraction. Maintains backward
   * compatibility while using the new CSS variable system.
   */
  def extractAlpha(css: Css): Double =
    try extractStyle(css).alpha
    catch
      case _: Exception =>
        css.htmlClass match
          case c if c.contains("candidates-area") => 1.0
          case c if c.contains("patrol-field")    => 1.0
          case _                                  => 1.0

  /**
   * Extract line dash pattern from CSS using unified style extraction. Maintains backward
   * compatibility while using the new CSS variable system.
   */
  def extractLineDash(css: Css): js.Array[Double] =
    try extractStyle(css).strokeDasharray.toJSArray
    catch case _: Exception => extractLineDashFromHardcodedMapping(css.htmlClass)

  /**
   * Fallback method with hardcoded line dash mappings
   */
  private def extractLineDashFromHardcodedMapping(className: String): js.Array[Double] =
    className match
      case c if c.contains("patrol-field-intersection") => js.Array(3.0)
      case c if c.contains("patrol-field")              => js.Array(10.0)
      case c if c.contains("candidates-area")           => js.Array(1.5)
      case c if c.contains("viz-svg-border")            => js.Array(1.0)
      case c if c.contains("viz-svg-center")            => js.Array(2.0)
      case _                                            => js.Array()

/**
 * CSS change detection for automatic cache invalidation
 */
object CssChangeDetector:
  private var observer: Option[MutationObserver] = None

  /**
   * Start monitoring CSS class changes
   */
  def startDetection(onChange: () => Unit): Unit =
    val callback: js.Function2[js.Array[MutationRecord], MutationObserver, Unit] =
      (mutations, _) =>
        mutations.foreach: mutation =>
          if mutation.attributeName.contains("class") then
            // Clear cache when CSS classes change
            CssCanvasUtils.clearCache()
            onChange()

    val obs = new MutationObserver(callback)

    val options = js.Dynamic
      .literal(
        attributes = true,
        attributeFilter = js.Array("class"),
        subtree = true
      )
      .asInstanceOf[MutationObserverInit]

    obs.observe(document.body, options)

    observer = Some(obs)

  /**
   * Stop monitoring CSS changes
   */
  def stopDetection(): Unit =
    observer.foreach(_.disconnect())
    observer = None
