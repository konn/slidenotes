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

## 2. The `StepCanvas` Presentation Invariant & `Slidenotes.FRP.Timeline`

Always use `stepProgress`, `stepLerp`, `stepValue` (`Slidenotes.FRP.StepCanvas`), or the `active` timeline drivers `stepActive` / `clickTimeline` (`Slidenotes.FRP.Timeline`) for click-driven motion (combined with `pairWithFrame` when rendering needs `frame.width`, `frame.height`, or `frame.palette`):
- On `StepForward`: interpolates smoothly over `durSec` (or plays the `Active` era from start to end over `frame.dt`) using the chosen `Easing` (`easeOutCubic`, `easeInOutQuad`, `easeOutBack`, etc.).
- On `StepBackward`, `StepJump`, or initial mount: snaps immediately to the target state (`activeEnd`), so rewinding or `?print` PDF export never gets stuck mid-transition.

### Multi-Phase Staggered Choreography (`Slidenotes.FRP.Timeline`)

When a single click triggers multiple overlapping or sequential motions (for example, drawing an edge first and then popping in its destination node with a slight delay), use `Slidenotes.FRP.Timeline` (built on Brent Yorgey's `active` package and re-exported from `Slidenotes.FRP`):

| Combinator | Signature / Role |
|---|---|
| `tween` | `Double -> Easing -> Double -> Double -> Active Double` — clamped scalar ramp from `fromVal` to `toVal` over `durSec` seconds using `ease`; holds `fromVal` before its era and `toVal` after its era |
| `delay` | `Double -> Active a -> Active a` — shifts an `Active` animation forward by `d` seconds |
| `forSecs` | `Double -> Active a -> Active a` — rescales any `Active` animation to last exactly `d` seconds |
| `stagger` | `Double -> [Active a] -> [Active a]` — offsets each animation in a list by `i * stepSec` seconds (combine with `mconcat` or `sequenceA` for cascading entrances) |
| `(->>)` / `(|>>)` | Sequential `Data.Active` composition: `a ->> b` shifts `b` to start right when `a` ends (using `Semigroup` overlay); `a \|>> b` switches from `a` to `b` at the boundary |
| `stepActive` | `Int -> Active a -> WidgetMSF a` — drives a single `Active` animation when `frame.click >= targetClick` under the `StepCanvas` invariant |
| `clickTimeline` | `(Int -> Active a) -> WidgetMSF a` — drives a click-indexed choreography across an entire slide; plays `mkAct c` from era start to era end on `StepForward`, and snaps immediately to `activeEnd (mkAct c)` on `StepBackward`, `StepJump`, or initial mount |

Combine parallel/staggered scalar tracks into a record with `Applicative` (`<$>` / `<*>`); `Active`'s `Applicative` automatically takes the union of their eras while clamping each track outside its own window:

```haskell
data StageState = StageState { edge :: !Double, node :: !Double }

stageTimeline :: WidgetMSF StageState
stageTimeline = clickTimeline $ \case
  c
    | c <= 0 -> pure StageState{edge = 0, node = 0}
    | otherwise ->
        StageState
          <$> tween 0.35 easeOutCubic 0 1
          <*> delay 0.18 (tween 0.32 easeOutBack 0 1)
```

---

## 3. Building Interactive Widgets (`WidgetEvent`)

Use `statefulWidget :: s -> (WidgetFrame -> State s a) -> WidgetMSF a` (backed by strict `Control.Monad.Trans.State.Strict.State`, or `statefulWidget' :: s -> (WidgetFrame -> s -> (a, s)) -> WidgetMSF a` for explicit tuple transitions) to build pure interactive SVG, Canvas 2D, or HTML widgets driven by browser events:

| HTML Attribute inside Widget Output | Event Routed to Haskell |
|---|---|
| `data-sn-canvas="1"` on `<svg viewBox="...">` or `<canvas data-sn-canvas-2d="1">` | `WEPointerDown Point`, `WEPointerMove Point`, `WEPointerUp` (in logical canvas coordinates; dragging survives DOM re-renders!) |
| `data-sn-canvas-hover="1"` on `<canvas data-sn-canvas-2d="1">` (set automatically by `canvasDiagramHtml (interactiveSvgOptions w h)`) | `WEPointerHover (Maybe Point)` (logical canvas pointer hover coordinates, or `Nothing` on pointer leave, for pure `QDiagram` hit-testing) |
| `data-sn-hover="node-id"` on any SVG/HTML element | `WEHover (Just "node-id")` / `WEHover Nothing` (deduplicated per widget) |
| `data-sn-action="preset-a"` on any button/element | `WEAction "preset-a"` on click |

### Choosing `Canvas2D` (`Miso.Canvas`) vs. `SVG` (`diagrams-svg`)

`slidenotes-frp` provides **two pure `diagrams-lib` backends** that share the same coordinate helpers (`canvasPt`, `canvasMoveTo`, `diagramArrowBetween`, `diagramText`, `SvgOptions`):

| Backend | Best For | Rendering & Interaction Model |
|---|---|---|
| **`Canvas2D`** (`Slidenotes.FRP.Canvas2D` + `Miso.Canvas`) | **60fps animations**, live pointer dragging, freehand drawing, dense interactive graphs, and scenes needing **pure `QDiagram` spatial hit-testing** without hand-wiring `data-sn-hover` DOM attributes | Compiles `QDiagram Canvas2D` to a compact JSON `Canvas2DFrame` painted directly onto an HTML5 `<canvas>` at native HiDPI resolution — zero per-frame SVG XML serialization or DOM re-parsing |
| **`SVG`** (`diagrams-svg` via `Slidenotes.FRP.Scene`) | **Static or low-frequency diagrams**, `?print` PDF-crisp vector export, CSS-styled SVG sub-elements, and custom `svg-builder` graphs using DOM `data-sn-hover` / `data-sn-action` attributes | Emits responsive inline `<svg viewBox="...">` via `renderDiagramHtml` or `svgCanvasHtml` |

### `Slidenotes.FRP.Canvas2D` & Pure `QDiagram` Hit-Testing

All `Canvas2D` types and query helpers compile purely on native GHC (for browserless unit tests) and GHC WebAssembly, and are re-exported from `Slidenotes.FRP`:

- **Backend & diagram aliases:**
  - `Canvas2D` — pure `diagrams-lib` backend token targeting HTML5 Canvas 2D (`Miso.Canvas`)
  - `CanvasDiagram` (`D.Diagram Canvas2D`) — non-interactive 2D diagram targeting `Canvas2D`
  - `InteractiveDiagram m` (`D.QDiagram Canvas2D V2 Double m`) — query-bearing 2D diagram (typically `InteractiveDiagram (Last Text)`)
- **Rendering:**
  - `renderCanvas2D :: D.Monoid' m => SvgOptions -> D.QDiagram Canvas2D V2 Double m -> Canvas2DFrame` — compiles any `Canvas2D` diagram to a browser-independent, JSON-serializable command stream respecting `opts.pinEnvelope`, `opts.width`, and `opts.height`.
  - `canvasDiagramHtml :: D.Monoid' m => SvgOptions -> D.QDiagram Canvas2D V2 Double m -> Html ()` — emits a responsive `<canvas data-sn-canvas-2d="1" ...>` element painted in-place by `Miso.Canvas`. When `opts.interactive = True` (e.g. `interactiveSvgOptions w h`), it automatically attaches `data-sn-canvas="1"` and `data-sn-canvas-hover="1"` so pointer clicks, drags, and hovers map 1:1 to logical `(0..width, 0..height)`.
- **Pure `QDiagram` spatial hit-testing (no `data-sn-hover` attributes required):**
  - `tagHit :: Text -> D.QDiagram b V2 Double D.Any -> D.QDiagram b V2 Double (Last Text)` — attaches a hit-test ID to any 2D shape; because `diagrams-core` combines queries in painter's order (`back <> front`), `Last` keeps the left-most (`<>` front-most) tag so visual z-order automatically matches hit-test priority.
  - `noHit :: D.QDiagram b V2 Double D.Any -> D.QDiagram b V2 Double (Last Text)` — lifts non-interactive background/decoration shapes into the `Last Text` query monoid.
  - `sampleCanvas :: Monoid m => D.QDiagram b V2 Double m -> Point -> m` — samples a `QDiagram` at top-left logical canvas coordinates (automatically flipping Y via `canvasPoint`).
  - `hitTestCanvas :: D.QDiagram b V2 Double (Last Text) -> Point -> Maybe Text` — returns the front-most hit-test tag at a logical canvas `Point`.
  - `applyHoverPinWithHitTest :: (Point -> Maybe Text) -> WidgetEvent -> HoverPinState -> HoverPinState` (`Slidenotes.FRP.Interaction`) — resolves `WEPointerHover` into transient hover and `WEPointerDown` into click-to-pin toggle using `hitTestCanvas`, while still supporting `WEHover` and `WEAction "clear"`.

```haskell
import Control.Monad.Trans.State.Strict (get, modify')
import Data.Monoid (Last)
import Data.Text (Text)
import Diagrams.Prelude ((#))
import Diagrams.Prelude qualified as D
import Slidenotes.FRP

interactiveNodesWidget :: WidgetProps -> WidgetMSF Text
interactiveNodesWidget _wp =
  statefulWidget emptyHoverPin $ \frame -> do
    let buildScene :: Maybe Text -> InteractiveDiagram (Last Text)
        buildScene activeId =
          tagHit "ir" (node frame.palette activeId "ir" 200 100 frame.palette.accent)
            <> tagHit "wasm" (node frame.palette activeId "wasm" 400 100 frame.palette.green)
            <> noHit (D.fromVertices [canvasPt 200 100, canvasPt 400 100] # D.lc (parseCssColour frame.palette.border))
        hitDia = buildScene Nothing
    modify' (\st -> foldl (flip (applyHoverPinWithHitTest (hitTestCanvas hitDia))) st frame.events)
    st <- get
    let dia = buildScene (activeHoverPin st)
    pure $ renderHtml (canvasDiagramHtml (interactiveSvgOptions 600 200) dia)
  where
    node pal activeId nid x y col =
      let r = if activeId == Just nid then 28 else 22
       in (diagramText nid # D.fontSizeL 13 # D.fc (parseCssColour pal.fg)
             <> D.circle r # D.fc (parseCssColour pal.surface) # D.lc (parseCssColour col) # D.lwL 2.5)
            # canvasMoveTo x y
```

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

### Interaction, Timeline & Step Combinators (`Slidenotes.FRP.Interaction`, `Slidenotes.FRP.StepCanvas`, `Slidenotes.FRP.Timeline`)

- **`FreehandStroke`:** `DList`-backed O(1)-append pointer stroke (`emptyStroke`, `strokeFromPoints`, `strokePoints`) updated via `applyStrokeEvent minDist` with distance thinning.
- **`HoverPinState`:** Transient `WEHover` paired with click-to-pin toggle (`WEAction "pin:<id>"` / `"clear"`), lifted directly via `hoverPinWidget`; pair with `applyHoverPinWithHitTest (hitTestCanvas dia)` to drive hover & click-to-pin from pure `Canvas2D` `QDiagram` hit-testing (`WEPointerHover` / `WEPointerDown`).
- **`InteractiveStep`:** Discrete step state synced with both slide clicks and local `"prev"` / `"next"` / `"step-<k>"` buttons, lifted directly via `interactiveStepWidget`.
- **`Slidenotes.FRP.Timeline`:** Multi-phase staggered `active` choreography (`tween`, `delay`, `forSecs`, `stagger`, `(->>)`, `(|>>)`, `stepActive`, `clickTimeline`) obeying the `StepCanvas` invariant.
- **`Slidenotes.FRP.StepCanvas.pairWithFrame`:** Pairs a `WidgetMSF a` signal with the current `WidgetFrame` (`WidgetMSF a -> (a -> WidgetFrame -> b) -> WidgetMSF b`) without manual `Control.Arrow` plumbing.

### Diagrams, Canvas 2D, SVG & Theme Helpers (`Slidenotes.FRP.Scene`, `Slidenotes.FRP.Canvas2D`, `Slidenotes.FRP.Types`)

- **`Canvas2D` (`Slidenotes.FRP.Canvas2D`):** Pure `diagrams-lib` HTML5 Canvas 2D backend (`CanvasDiagram`, `InteractiveDiagram`, `renderCanvas2D`, `canvasDiagramHtml`) and spatial query helpers (`tagHit`, `noHit`, `sampleCanvas`, `hitTestCanvas`) for 60fps animations and hit-tested interactive diagrams via `Miso.Canvas`.
- **`canvasPoint`:** Converts a top-left Y-down `Point` to a `diagrams` `P2 Double` via `D.reflectY`.
- **`pointInPolygon`:** Even-odd polygon hit test backed by `Diagrams.TwoD.Path.isInsideEvenOdd` (partially apply `pointInPolygon poly` to reuse the loop across queries).
- **`diagramArrowBetween`:** Draws styled directed arrows wrapping `D.arrowBetween'` via `DiagramArrowStyle` / `defaultDiagramArrowStyle` (works with both `SVG` and `Canvas2D`).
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
