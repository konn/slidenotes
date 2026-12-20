# Custom Haskell Dunai FRP Widgets Reference

When a deck needs domain-specific diagrams, interactive playgrounds, or custom animations beyond Markdown + CSS, scaffold a standard Cabal widget library:

```bash
slidenotes init my-talk --with-haskell
# or inside an existing deck directory:
slidenotes add-widgets
```

This creates a standard Cabal package (`widgets/slidenotes-widgets.cabal`, `cabal.project`, `hie.yaml`, `widgets/src/Widgets.hs`) with full Haskell Language Server (HLS) support on native GHC and clean cross-compilation to `wasm32-wasi`.

---

## 1. Core `slidenotes-frp` Types

```haskell
import Slidenotes.FRP
  ( WidgetEvent (..)
  , WidgetFactory
  , WidgetFrame (..)
  , WidgetMSF
  , WidgetProps (..)
  , WidgetRegistry
  , defaultWidgetRegistry
  , State
  , statefulWidget
  , statefulWidget'
  , stepProgress
  , stepValue
  , pairWithFrame
  , resolveThemeColor
  , runWidgetFrames
  )
```

Each mounted widget receives a `WidgetFrame` on slide mount, click step, resize, and interactive DOM event:

- `frame.click :: Int` — current slide click index
- `frame.direction :: StepDirection` — `StepForward`, `StepBackward`, or `StepJump`
- `frame.dt :: Double` — frame delta time in seconds
- `frame.palette :: ThemePalette` — colors synced with `--sn-*` theme variables
- `frame.anchors :: Map Text Rect` — measured logical-canvas (`1024x576`) rects of DOM & KaTeX `\mark` anchors
- `frame.events :: [WidgetEvent]` — pointer, hover, and button events targeting this widget

---

## 2. The `StepCanvas` Presentation Invariant

Always use `stepProgress`, `stepLerp`, or `stepValue` from `Slidenotes.FRP.StepCanvas` for click-driven motion (combined with `pairWithFrame` when rendering needs `frame.width`, `frame.height`, or `frame.palette`):
- On `StepForward`: interpolates smoothly over `durSec` using the chosen `Easing` (`easeOutCubic`, `easeInOutQuad`, `easeOutBack`, etc.).
- On `StepBackward` or `StepJump`: snaps immediately to the target state (so rewinding or `?print` PDF export never gets stuck mid-transition).

---

## 3. Building Interactive Widgets (`WidgetEvent`)

Use `statefulWidget :: s -> (WidgetFrame -> State s a) -> WidgetMSF a` (backed by strict `Control.Monad.Trans.State.Strict.State`, or `statefulWidget' :: s -> (WidgetFrame -> s -> (a, s)) -> WidgetMSF a` for explicit tuple transitions) to build pure interactive SVG/HTML widgets driven by browser events:

| HTML Attribute inside Widget Output | Event Routed to Haskell |
|---|---|
| `data-sn-canvas="1"` on `<svg viewBox="...">` | `WEPointerDown Point`, `WEPointerMove Point`, `WEPointerUp` (in SVG viewBox coordinates; dragging survives DOM re-renders!) |
| `data-sn-hover="node-id"` on any element | `WEHover (Just "node-id")` / `WEHover Nothing` (deduplicated per widget) |
| `data-sn-action="preset-a"` on any button/element | `WEAction "preset-a"` on click |

### Recommended Authoring Approach: `diagrams` + FRP & HTML Combinators

Because a `WidgetFactory` simply returns `WidgetMSF Text` (HTML/SVG markup), deck authors are free to generate HTML or SVG however they prefer—small one-off snippets can even be handwritten directly if convenient.

That said, **`slidenotes` shines brightest when you follow two recommended practices**:

1. **Declarative Graphics with `diagrams` + Dunai FRP (Key Strength):**
   Combining **`diagrams` (`diagrams-lib` + `diagrams-svg`)** with Dunai FRP (`StepCanvas`, `stepProgress`, `stepValue`, `WidgetEvent`) lets you build rich, composable, mathematically precise diagrams and interactive animations in pure Haskell and compile them directly to WebAssembly.
   - **Prefer the safe responsive SVG helpers in `Slidenotes.FRP`** (`defaultSvgOptions`, `canvasSvgOptions`, `interactiveSvgOptions`, `SvgFit`, `renderDiagram`, `renderDiagramHtml`, `svgCanvasElement`, `svgCanvasHtml`) instead of assembling raw `<svg viewBox=...>` attributes by hand:
     - They automatically prevent duplicate `viewBox`/`width`/`height` attributes (a common `diagrams-svg` + `svg-builder` footgun), emit `preserveAspectRatio="xMidYMid meet"`, pin the Diagrams envelope to `(0, 0)..(w, h)` so pointer coordinates match 1:1, and apply responsive `max-width: 100%` / `max-height` sizing (`SvgFitWidth`, `SvgFitBox`, `SvgFitNatural`) so figures fit cleanly inside multi-column layouts and 1024×576 slides without clipping.
     - For `interactiveSvgOptions w h`, `data-sn-canvas="1"` and `touch-action: none` are attached automatically.
     - Use `canvasPt x y` / `canvasMoveTo x y` / `canvasPolyline` for top-left Y-down screen coordinates matching `WEPointerDown`/`WEPointerMove`, and `diagramText` / `diagramAlignedText` for crisp stroke-free SVG labels (automatically applying `# D.lw D.none`).
     - Use `svgCanvasElement` / `svgCanvasHtml` when building custom `svg-builder` graphs that need per-element `data-sn-hover` / `data-sn-action` attributes.
2. **HTML Composition via Pandoc Slots or HTML Combinator Libraries:**
   - Keep prose, explanations, and KaTeX math in **Pandoc Markdown slots** (`::: {.slot name="..."}`, `#fragment`, or `src=`) so Pandoc handles Markdown/math compilation and humans can edit slide text effortlessly.
   - For widget-internal HTML UI (toolbars, buttons, status cards), you can use any HTML library you like; we recommend established combinator libraries such as **`lucid2`** (helper `renderHtml` / `renderDiagramHtml` / `svgCanvasHtml` provided by `Slidenotes.FRP`) or **`blaze-html`** rather than hand-concatenating large HTML templates.

### Example: `diagrams` + `lucid2` Interactive Widget

```haskell
import Control.Monad.Trans.State.Strict (get, modify')
import Diagrams.Prelude ((#))
import Diagrams.Prelude qualified as D
import Lucid qualified as L
import Lucid.Base (makeAttributes)
import Slidenotes.FRP

counterWidget :: WidgetProps -> WidgetMSF Text
counterWidget _wp =
  statefulWidget (0 :: Int) $ \frame -> do
    modify' (\count -> foldl step count frame.events)
    next <- get
    let dia :: SlideDiagram
        dia =
          diagramText (T.pack (show next))
            # D.fontSizeL 16
            # D.fc (parseCssColour frame.palette.bg)
            # canvasMoveTo 120 60
            <> D.circle (fromIntegral (max 12 (20 + next * 4)))
              # D.fc (parseCssColour frame.palette.accent)
              # canvasMoveTo 120 60
        svgOpts =
          (canvasSvgOptions 240 120)
            { fit = SvgFitWidth (Just 160)
            , ariaLabel = Just "Counter visualization"
            }
    pure $ renderHtml $
      L.div_ [L.class_ "sn-counter"] $ do
        renderDiagramHtml svgOpts dia
        L.button_ [L.type_ "button", makeAttributes "data-sn-action" "dec"] "-"
        L.span_ (L.toHtml (show next))
        L.button_ [L.type_ "button", makeAttributes "data-sn-action" "inc"] "+"
  where
    step n (WEAction "inc") = n + 1
    step n (WEAction "dec") = n - 1
    step n _ = n
```

### Registering Custom Widgets & Wasm Entry Point

Register your widgets in `src/Widgets.hs` and call `startSlidenotesWith` in `app/Main.hs`.

To keep HLS and native GHC builds working smoothly alongside `foreign export javascript "hs_start"`, we **recommend** using `ghc-wasm-compat` (enabling `-fplugin=GHC.Wasm.FFI.Plugin` under `if !arch(wasm32)` in your `.cabal` file, and setting `shared: True` in `cabal-wasm.project` when depending on `diagrams-lib`). If `ghc-wasm-compat` is unavailable in your environment, falling back to `#ifdef wasm32_HOST_ARCH` CPP around the `foreign export javascript` declaration works fine as well:

```haskell
myRegistry :: WidgetRegistry
myRegistry =
  Map.union
    (Map.fromList [("Counter", counterWidget)])
    defaultWidgetRegistry
```

---

## 4. Built-In Geometry, Interaction & Scene Helpers

Before writing boilerplate geometry or state-machine code in a deck package, check the generic helpers re-exported by `Slidenotes.Core.Geometry` and `Slidenotes.FRP`:

### 2D Geometry (`Slidenotes.Core.Geometry`)

- **`Point` & `linear` primitives:** `type Point = Linear.Affine.Point V2 Double` (identical to `diagrams-lib`'s `P2 Double`), with bidirectional `pattern Point x y` (enable `PatternSynonyms`). Re-exports `linear` operations including `distanceA`, `dot`, `crossZ`, `quadrance`, `nearZero`, `(.+^)`, `(.-.)`, and `(.-^)`.
- **Segment, polyline & partition helpers:** `pointToSegmentDist`, `segmentsIntersect`, `segmentIntersection`, `polyArcLength`, `trimSegment`, `unitOr`, `findSelfIntersectionLoop`, `closeStrokeToPolygon` (with `PartitionConfig` / `defaultPartitionConfig` / `PartitionObstacles`), and `escapeToRectFrame`.

### Interaction & Step Combinators (`Slidenotes.FRP.Interaction`, `Slidenotes.FRP.StepCanvas`)

- **`FreehandStroke`:** `DList`-backed O(1)-append pointer stroke (`emptyStroke`, `strokeFromPoints`, `strokePoints`) updated via `applyStrokeEvent minDist` with distance thinning.
- **`HoverPinState`:** Transient `WEHover` paired with click-to-pin toggle (`WEAction "pin:<id>"` / `"clear"`), lifted directly via `hoverPinWidget`.
- **`InteractiveStep`:** Discrete step state synced with both slide clicks and local `"prev"` / `"next"` / `"step-<k>"` buttons, lifted directly via `interactiveStepWidget`.
- **`Slidenotes.FRP.StepCanvas.pairWithFrame`:** Pairs a `WidgetMSF a` signal with the current `WidgetFrame` (`WidgetMSF a -> (a -> WidgetFrame -> b) -> WidgetMSF b`) without manual `Control.Arrow` plumbing.

### Diagrams, SVG & Theme Helpers (`Slidenotes.FRP.Scene`, `Slidenotes.FRP.Types`)

- **`canvasPoint`:** Converts a top-left Y-down `Point` to a `diagrams` `P2 Double` via `D.reflectY`.
- **`pointInPolygon`:** Even-odd polygon hit test backed by `Diagrams.TwoD.Path.isInsideEvenOdd` (partially apply `pointInPolygon poly` to reuse the loop across queries).
- **`diagramArrowBetween`:** Draws styled directed arrows wrapping `D.arrowBetween'` via `DiagramArrowStyle` / `defaultDiagramArrowStyle`.
- **`svgArrowMarker` & `svgPointsAttr`:** Typed `svg-builder` arrowhead `<marker>` definition and SVG `points` attribute formatter (`"x1,y1 x2,y2 ..."`).
- **`resolveThemeColor` (`Slidenotes.FRP.Types`):** Maps semantic color tokens (`"accent"`, `"green"`/`"success"`, `"red"`/`"danger"`, `"amber"`/`"warning"`, `"blue"`, `"purple"`, `"muted"`, `"fg"`, `"bg"`, `"border"`, `"surface"`) against a `ThemePalette`, passing unrecognized CSS colors through unchanged.

---

## 5. Testing Widgets Purely on Native GHC

Because `slidenotes-frp` is 100% browser-independent, test every widget deterministically with `runWidgetFrames` (no browser required!):

```haskell
let msf = counterWidget emptyWidgetProps
    outs =
      runWidgetFrames
        msf
        [ defaultWidgetFrame
        , defaultWidgetFrame{events = [WEAction "inc"]}
        , defaultWidgetFrame{events = [WEAction "inc"]}
        ]
```

See `examples/cdcl-sat-solvers/` for a complete standalone deck project with custom interactive Haskell/Wasm widgets (freehand canvas drawing, stepped animated derivations, and bidirectional hover exploration), its own `.cabal` package, native unit tests, and custom Wasm build.
