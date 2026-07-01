# Aladin Canvas Visualization — Porting Status

Status of porting the **canvas-based Aladin visualization graphics** from the
`lucuma-ui` standalone repo into explore's `ui/lib`.

## TL;DR

- **Branch:** `aladin-canvas-graphics` (this branch), cut from `main` at
  `5f0a27c01a` (*Merge pull request #1086 from gemini-hlsw/menu-items*).
- **Ported so far:** the entire canvas/JTS rendering **library** + its unit
  test. `ui_lib` compiles clean; `CoordinateTransformSuite` passes (28/28).
- **Still missing:** the **demo wiring** (the `RenderingMode` switcher and the
  `AladinContainer` dispatch that actually calls these APIs) and real
  integration into explore's target editor. Nothing in explore yet *invokes*
  the canvas renderer — the pieces are present but unwired.

## Source of the port

The code was developed in the separate `lucuma-ui` repo on branch
`aladin-overlay`, matching commit:

```
c5783e3b3  Sync with explore: GHOST filled areas + interactivity, version bumps
```

That lucuma-ui branch was deliberately brought to **full version + API parity**
with this explore checkout before porting, so the files dropped in with **zero
code changes**. The relevant versions (already in explore's `project/Versions.scala`):
lucuma-core `0.216.0`, lucuma-react `0.103.0`, lucuma-servers `0.84.1`,
crystal `0.51.3`, clue `0.55.0`, Scala `3.8.4` (build requires **Java 25**).

If you re-sync from lucuma-ui later, compare against a lucuma-ui commit at the
same explore parity point; otherwise API drift (e.g. the GHOST interactivity
changes, `AladinClick`/`JsClick`, `ResponsiveReactGridLayout` config objects)
will bite.

## What was ported (commit on this branch)

`57a72258f8  Add canvas-based Aladin visualization graphics`

**Facade** (`ui/lib/src/main/scala/lucuma/ui/aladin/facade/`)
- `CanvasJts.scala` — `canvasJts` extension ops: draw a JTS `Geometry` onto a
  `CanvasRenderingContext2D`, converting each vertex through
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
- `JtsToAladinPolygon.scala` — `toPolygonArrays`: JTS geometry → Aladin polygon
  vertex arrays (RA/Dec), via `CoordinateTransform`.
- `JtsCatalogDrawFunction.scala` — `apply(aladin): CatalogOptions.DrawFunction`
  for instrument-footprint shapes (`VizShape` sources carry the JTS shape + Css).
- `TargetsCatalogDrawFunction.scala` — draw function for targets (crosshairs,
  circles, science areas, offsets, guide stars) built from `TargetVizData`.
- `TargetVizData.scala` — JS-object source model + constructors
  (`crosshair`, `circle`, `science`, `offset`, …).
- `JtsGraphicOverlay.scala` — `createOverlays(shapes, baseRa, baseDec)`: the
  third rendering path, using Aladin's native GraphicOverlay instead of a
  catalog draw function.
- `VisibilityManager.scala` — toggles `--viz-*` visibility custom properties
  (`setVisibility` / `toggleVisibility` / `getVisibilityStates`), `IO`-based.
- `CatalogShapesClickHandler.scala` (`object ClickHandler`) + `JtsHitTesting.scala`
  — hit-testing: canvas click → RA/Dec → P/Q (`raDecToOffset`) →
  `findShapeAtPoint` / `containsPoint`.
- `CandidateAnalysis.scala` — small wrapper over `AgsAnalysis`
  (`reachableAtOtherPAs`, `fromAnalysis`).

**Styling** (`ui/lib/src/main/resources/lucuma-css/visualization.scss`)
- **modified**: prepended the `:root { --viz-* }` block (120 custom properties)
  that unifies SVG and canvas styling. This was an *additive* merge — every
  pre-existing explore rule is untouched; only the `:root` variables were added.
  `CssCanvasUtils` reads these at runtime; the SVG overlay reads the same rule
  bodies, so the two rendering paths look identical.

**Test** (`ui/tests/src/test/scala/lucuma/ui/aladin/`)
- `CoordinateTransformSuite.scala` — 28 tests over the P/Q⟷RA/Dec round-trips at
  equator through pole. Run: `ui_tests/testOnly lucuma.ui.aladin.CoordinateTransformSuite`.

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

3. **Hit-testing / interactivity wiring.** `ClickHandler` + `JtsHitTesting` exist
   but nothing subscribes Aladin's click events to them yet. GHOST's
   filled-area interactivity (selected/hovered IFU patrol fields) is available
   in the geometry + CSS; canvas hit-testing to drive it still needs hooking up.

4. **Performance review for CanvasCatalog.** The earlier lucuma-ui review flagged
   the catalog draw path as the heaviest of the three; validate at realistic
   candidate counts before defaulting to it.

## Build / test commands (explore)

```bash
# Java 25 required
sbt -java-home <jdk25> ui_lib/compile
sbt -java-home <jdk25> "ui_tests/testOnly lucuma.ui.aladin.CoordinateTransformSuite"
```

## Reference

- lucuma-ui repo, branch `aladin-overlay`, commit `c5783e3b3` — canonical source
  of these files and the full canvas demo (`modules/ui/demo/.../aladin/`).
- The coordinate-distortion background (why the spherical-trig transform exists)
  is documented in lucuma-ui root notes `COORDINATE-DISTORTION-ANALYSIS.md` /
  `TESTING-COORDINATE-BUG.md`.
