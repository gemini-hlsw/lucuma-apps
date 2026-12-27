# Aladin Canvas Visualization — Porting Status

Status of porting the **canvas-based Aladin visualization graphics** from the
`lucuma-ui` standalone repo into explore's `ui/lib`.

## TL;DR

- **Branch:** `aladin-canvas-graphics` (this branch), originally cut from
  `main` at `5f0a27c01a`, rebased on 2026-09-20 onto `b61bf1ce29` and again on
  2026-12-07 onto `515fe47b72` (*aladin-zoom, #2132*), each time brought to
  parity with main's visualization changes (see *Parity with main*).
- **Ported so far:** the entire canvas rendering **library** + its unit
  tests. It no longer depends on JTS: like the SVG overlay it works on
  `ShapePolygon` data from whichever `ShapeInterpreter` is in scope (the file
  and object names still say `Jts`). `ui_lib` compiles clean on Scala 3.9.0; `CoordinateTransformSuite`
  (28) passes.
- **Wired in (2026-12-26):** explore's target editor now draws targets and
  instrument shapes on Aladin's canvas through `CanvasVisualizationOverlay`
  (see *Canvas overlay in the target editor*). The SVG overlays are no longer
  rendered there.
- **Still missing:** MOS slit tooltips on the canvas path.

## Source of the port

The code was developed in the separate `lucuma-ui` repo on branch
`aladin-overlay`, matching commit:

```
c5783e3b3  Sync with explore: GHOST filled areas + interactivity, version bumps
```

That lucuma-ui branch was deliberately brought to **full version + API parity**
with the explore checkout of the time, so the files dropped in with **zero
code changes**. Explore has since moved on (as of the last rebase: lucuma-core
`0.297.0`, Scala `3.9.0`, **Java 25**, shapes evaluated by the lucuma-wasm
geometry kernel), so the branch no longer matches lucuma-ui verbatim.

If you re-sync from lucuma-ui later, compare against a lucuma-ui commit at the
same explore parity point; otherwise API drift (e.g. the GHOST interactivity
changes, `AladinClick`/`JsClick`, `ResponsiveReactGridLayout` config objects)
will bite.

## What was ported (commit on this branch)

`57a72258f8  Add canvas-based Aladin visualization graphics`

**Facade** (`ui/lib/src/main/scala/lucuma/ui/aladin/facade/`)
- `CanvasJts.scala` — `canvasJts` extension ops: draw a `List[ShapePolygon]`
  onto a `CanvasRenderingContext2D`, converting each vertex through
  `CoordinateTransform` then `world2pix`.
- `CoordinateTransform.scala` — spherical-trig P/Q ⟷ RA/Dec (`offsetToRaDec`,
  `raDecToOffset`). Great-circle formulas that stay correct at high declination
  (the whole reason this exists — see the suite). This is the load-bearing math.
- `CssCanvasUtils.scala` — reads `--viz-*` CSS custom properties via
  `getComputedStyle` into `CanvasStyle` (stroke/fill/width/dash/alpha), with a
  `StyleCache`; also `setProperty` visibility toggling and dash/stroke fallbacks.
- `AladinView.scala` — **modified**: added `addOverlay` / `insertOverlay` /
  `removeOverlay` native methods (only change to an existing file).

**Visualization** (`ui/lib/src/main/scala/lucuma/ui/visualization/`)
- `JtsToAladinPolygon.scala` — `toPolygonArrays`: polygons → Aladin polygon
  vertex arrays (RA/Dec), via `CoordinateTransform`.
- `JtsCatalogDrawFunction.scala` — `apply(aladin): CatalogOptions.DrawFunction`
  for instrument-footprint shapes. `VizShape` sources carry the polygons + Css;
  `VizShape.fromShapes` builds them from the same shapes and labels the SVG
  overlay takes.
- `TargetsCatalogDrawFunction.scala` — draw function for targets (crosshairs,
  circles, science areas, offsets, guide stars) built from `TargetVizData`.
- `TargetVizData.scala` — JS-object source model + constructors
  (`crosshair`, `circle`, `science`, `offset`, …).
- `JtsGraphicOverlay.scala` — `createOverlays(shapes, baseRa, baseDec)`: the
  third rendering path, using Aladin's native GraphicOverlay instead of a
  catalog draw function.
- `VisibilityManager.scala` — toggles `--viz-*` visibility custom properties
  (`setVisibility` / `toggleVisibility` / `getVisibilityStates`), `IO`-based.
- `CandidateAnalysis.scala` — small wrapper over `AgsAnalysis`
  (`reachableAtOtherPAs`, `fromAnalysis`).

**Styling** (`ui/lib/src/main/resources/lucuma-css/visualization.scss`)
- **modified**: prepended the `body { --viz-* }` block (about 140 custom properties)
  that unifies SVG and canvas styling. This was an *additive* merge — every
  pre-existing explore rule is untouched; only the `:root` variables were added.
  `CssCanvasUtils` reads these at runtime; the SVG overlay reads the same rule
  bodies, so the two rendering paths look identical.

**Tests** (`ui/tests/src/test/scala/lucuma/ui/`)
- `aladin/CoordinateTransformSuite.scala` — 28 tests over the P/Q⟷RA/Dec
  round-trips at equator through pole.

Run: `ui_tests/testOnly lucuma.ui.aladin.CoordinateTransformSuite`.

Note: this worktree uses a sparse checkout that excludes `docs/`, `ui/tests` and
`ui/demo`; run `git sparse-checkout add ui/tests docs` or the suites and this
file are silently absent from disk.

## Parity with main

Main changed the SVG side while the port was in flight. The canvas library was
updated to match:

- **Shape list type.** `SvgVisualizationOverlay.shapes` became
  `NonEmptyList[(Css, ShapeExpression)]` (ordered, duplicate css allowed).
  `JtsGraphicOverlay.createOverlays` takes
  the same type, so the target editor can hand one value to either path.
- **Polygons with holes.** SVG renders each ring as a subpath with `evenodd`.
  `CanvasJts.drawPolygon` now takes a `CanvasStyle` and, when it has a fill,
  fills with `CanvasFillRule.evenodd` before stroking (fill alpha =
  `alpha * fillOpacity`). `JtsGraphicOverlay` still drops holes: Aladin
  footprints cannot express them.
- **Shape labels.** `BasicConfiguration.shapeLabels` labels the GMOS IFU sky
  field "Sky". `VizShape` gained an optional `label`; `JtsCatalogDrawFunction`
  draws it 11px, centered above the envelope, in the stroke color with a dark
  halo (same metrics as the SVG label). Not available on the GraphicOverlay path.
- **Display toggle.** `JtsCatalogDrawFunction` skips shapes whose
  `--viz-*-display` is `none`, so `VisibilityManager` toggles affect it.
- **CSS vars.** Added `--viz-gmos-ifu-sky-fov-*`, `--viz-science-selected-target-*`
  and `--viz-ghost-sky-exclusion-zone-*`; `--viz-gmos-fpu-*` now points at the
  `--science-slit-*` theme vars; science/blind-offset target fills updated to the
  new 40% alphas. `parseDashArray` accepts space-separated values (`3 3`).
- **Headers/lint.** Copyright headers are 2016-2026; scalafix and scalafmt are
  enforced in CI for `rootJS` too.

### Rebase of 2026-12-07

- **No more JTS.** Main renders the SVG overlay from `Shape.polygons`, evaluated
  inside `ShapeInterpreter.withArena` so the wasm kernel can free its shapes.
  The canvas library does the same: `CanvasJts`, `JtsToAladinPolygon` and
  `VizShape` take `List[ShapePolygon]`; `JtsGraphicOverlay.createOverlays`
  and `VizShape.fromShapes` take a `using ShapeInterpreter`
  (in explore, `ctx.shapeInterpreter`). Nothing evaluated escapes the arena.
- **Offset sign.** The engines flip p. `CoordinateTransform.offsetToRaDec(Offset, …)`
  hides that; the `Double` overloads stay in flipped space.
- **Hit testing removed.** Main dispatches clicks and hover in explore's
  `AladinContainer` from Aladin's own events and `Shape.contains` (SC-9567), which
  works whichever way the overlay is drawn. `JtsHitTesting`, `ClickHandler`
  and `JtsHitTestingSuite` were redundant and are gone. See *Interaction*.
- **`world2pix` can be undefined** (far hemisphere). Such vertices and markers
  are skipped.
- **Theme variables.** Main added themed `--viz-*-color` variables (dark and
  light). The per-class variables now point at them, and at `--science-slit-*`
  for the Flamingos2 FPU and `--reachable-patrol-*` for the patrol field
  intersection. The block moved from `:root` to `body`, because the theme class
  sits on body and a `var()` to it cannot resolve on `:root`;
  `CssCanvasUtils.setVisibility` writes to body for the same reason.
- **New shapes.** Variables for `scorpio-science-slit`, `scorpio-candidates-area`
  and `altair-patrol-field`.
- **Nothing to port for targets.** Main's `TargetsOverlay` now positions markers
  with Aladin's own projection, which the canvas path always did.

### Interaction

Setting the Base Position by clicking, assigning a sky position by clicking a
region, hover tracking and the add-position cursors need nothing from this
library. What the canvas path has to *draw* for them:

- **Sky position marker.** `TargetVizData.skyPosition(…, pending)` draws the
  diamond of `SvgTarget.SkyPositionTarget`, dashed while `pending`
  (`ExploreStyles.SkyPositionPending`).
- **Hovered region.** Draw the region as a `VizShape` with its `hoverCss`;
  `--viz-ghost-ifu2-patrol-field-hovered-*` styles it.
- **Keep-out zone.** `--viz-ghost-sky-exclusion-zone-*`.

Known remaining gaps on the canvas path vs SVG:
- No `--viz-*` variables yet for GNIRS, IGRINS-2, visitor and PWFS shapes; they
  draw with the white 1px fallback. Nor for the selected GHOST patrol field,
  whose css is two classes.
- GHOST hatch fills (`url(#ghost-ifu*-hatch)`) have no `--viz-*` equivalent;
  canvas would need a `CanvasPattern`.
- Crosshair / slit tooltips (`withTooltipOptions`) need the click/hover wiring.

## Canvas overlay in the target editor

`ui/lib/.../visualization/CanvasVisualizationOverlay.scala` is a React
component that renders nothing. It registers one custom overlay object in
Aladin's view (`view.addOverlay`), and Aladin calls its `draw(ctx)` on every
frame, so targets and shapes follow pans and zooms without a React render.
`explore/.../targeteditor/AladinContainer.scala` passes it the same
`SvgTarget` list and shapes the SVG overlays took (`CanvasShapes.eval`).

Why an overlay object and not the catalog draw functions: Aladin skips a
catalog source whose own position is off the canvas, so a shape anchored at
the base position would vanish when the base is panned out of view.

Styles do not use the `--viz-*` variables. `CssCanvasUtils.svgStyle` builds a
detached `svg > g > element` with the classes the SVG overlay would use and
reads the computed style, so container toggles (`gmos-ccd-visible`), compound
selectors and theme colours all apply as they do for SVG. Results are cached
for 5 seconds.

Pitfalls:
- The probe needs a theme class on `body`; without it the themed colours are
  unset and shapes draw transparent.
- An svg pattern fill (GHOST hatch) is drawn as lines clipped to the shape
  (`drawHatch` in `CanvasJts`). The svg `<pattern>` is not in the DOM without
  the svg overlay, so angle and line width follow the pattern name in the
  `fill: url(...)` rule.
- The canvas has no elements to hover. The component listens to `mousemove`
  on Aladin's div, finds the topmost visible target under the mouse
  (`targetAt`) and renders one tooltip div for it. MOS slit tooltips, which
  hung off shape polygons, are not ported.

The UI demo (`ui/demo`, `aladin.jsx` entry) uses the same component.

The catalog draw functions, `JtsGraphicOverlay`, `TargetVizData`,
`VisibilityManager` and the `body { --viz-* }` block are not used by this path.

## The three rendering approaches

The library supports three interchangeable ways to render overlays; a consumer
picks one. In the lucuma-ui demo this was a `RenderingMode` enum:

1. **SVG** — existing `SvgVisualizationOverlay` (already in explore). React SVG
   positioned over Aladin. Baseline.
2. **CanvasCatalog** — `A.catalog(CatalogOptions(shape = JtsCatalogDrawFunction(v)))`
   + `A.catalog(CatalogOptions(shape = TargetsCatalogDrawFunction(v)))`, then
   `v.addCatalog(...)`. Draws directly on Aladin's catalog canvas.
3. **GraphicOverlay** — `JtsGraphicOverlay.createOverlays(...).foreach(v.addOverlay)`.
   Native Aladin overlay; simplest, least styling control.

The facade support these need (`CatalogOptions.DrawFunction`, `A.catalog`,
`JsAladin.addCatalog`, `AladinView.addOverlay`) is already present in explore's
`ui/lib/.../aladin/facade/`.

## What is missing / next steps

1. **Demo wiring is NOT ported.** In lucuma-ui these live in
   `modules/ui/demo/src/main/scala/lucuma/ui/demo/`:
   - `RenderingMode.scala` (the `SVG | CanvasCatalog | GraphicOverlay` enum)
   - `aladin/AladinContainer.scala` — the dispatch that actually calls the draw
     functions / overlays (see its `renderingMode` match around the
     `CanvasCatalog` / `GraphicOverlay` / `SVG` cases), plus catalog cleanup.
   - `aladin/AladinControlsPanel.scala`, `aladin/TargetBody.scala`,
     `aladin/AladinStorage.scala`
   Explore's `ui/demo/.../aladin/` is a **diverged WIP** (no `RenderingMode`),
   so this was intentionally left alone to avoid clobbering it. To get a runnable
   demo, port these on top of explore's demo (note: explore's `TargetBody`
   already uses the new `ResponsiveReactGridLayout` API —
   `dragConfig = DragConfig(handle = …)`, `positionStrategy`, split
   `breakpoints`/`cols`/`layouts`).

2. **Real integration into explore's target editor is NOT done.** The overlay is
   consumed today in `explore/app/src/main/scala/explore/targeteditor/`
   (`AladinContainer.scala` and friends), which currently render via SVG. Wiring
   the canvas path means: obtain the base RA/Dec, build the JTS shapes as today,
   and route them through `JtsCatalogDrawFunction`/`TargetsCatalogDrawFunction`
   (or `JtsGraphicOverlay`) with `addCatalog`/`addOverlay`, plus lifecycle
   cleanup on redraw. Decide whether canvas replaces SVG or is user-selectable.

3. **Interactivity wiring.** Clicks and hover already work in explore's
   `AladinContainer`, independent of the renderer. What is left is drawing the
   hovered or selected region with its `hoverCss` when canvas is the renderer.

4. **Performance review for CanvasCatalog.** The earlier lucuma-ui review flagged
   the catalog draw path as the heaviest of the three; validate at realistic
   candidate counts before defaulting to it.

## Build / test commands (explore)

```bash
# Java 25 required
sbt -java-home <jdk25> ui_lib/compile
sbt -java-home <jdk25> "ui_tests/testOnly lucuma.ui.aladin.CoordinateTransformSuite"
```

`ui_tests` loads `jsdom`, so run `pnpm install` first.

## Reference

- lucuma-ui repo, branch `aladin-overlay`, commit `c5783e3b3` — canonical source
  of these files and the full canvas demo (`modules/ui/demo/.../aladin/`).
- The coordinate-distortion background (why the spherical-trig transform exists)
  is documented in lucuma-ui root notes `COORDINATE-DISTORTION-ANALYSIS.md` /
  `TESTING-COORDINATE-BUG.md`.
