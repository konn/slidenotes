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
  , statefulWidget
  , stepProgress
  , stepValue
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

Always use `stepProgress`, `stepLerp`, or `stepValue` from `Slidenotes.FRP.StepCanvas` for click-driven motion:
- On `StepForward`: interpolates smoothly over `durSec` using the chosen `Easing` (`easeOutCubic`, `easeInOutQuad`, `easeOutBack`, etc.).
- On `StepBackward` or `StepJump`: snaps immediately to the target state (so rewinding or `?print` PDF export never gets stuck mid-transition).

---

## 3. Building Interactive Widgets (`WidgetEvent`)

Use `statefulWidget :: s -> (WidgetFrame -> s -> (Text, s)) -> WidgetMSF Text` to build pure interactive SVG/HTML widgets driven by browser events:

| HTML Attribute inside Widget Output | Event Routed to Haskell |
|---|---|
| `data-sn-canvas="1"` on `<svg viewBox="...">` | `WEPointerDown Point`, `WEPointerMove Point`, `WEPointerUp` (in SVG viewBox coordinates; dragging survives DOM re-renders!) |
| `data-sn-hover="node-id"` on any element | `WEHover (Just "node-id")` / `WEHover Nothing` (deduplicated per widget) |
| `data-sn-action="preset-a"` on any button/element | `WEAction "preset-a"` on click |

### Recommended Authoring Approach: `diagrams` + FRP & HTML Combinators

Because a `WidgetFactory` simply returns `WidgetMSF Text` (HTML/SVG markup), deck authors are free to generate HTML or SVG however they prefer—small one-off snippets can even be handwritten directly if convenient.

That said, **`slidenotes` shines brightest when you follow two recommended practices**:

1. **Declarative Graphics with `diagrams` + Dunai FRP (Key Strength):**
   Combining **`diagrams` (`diagrams-lib` + `diagrams-svg`)** with Dunai FRP (`StepCanvas`, `stepProgress`, `stepValue`, `WidgetEvent`) lets you build rich, composable, mathematically precise diagrams and interactive animations in pure Haskell and compile them directly to WebAssembly. Use `renderDiagramSvg` / `renderDiagramCanvas` from `Slidenotes.FRP` (and `svg-builder` when you need custom per-element `data-sn-hover` / `data-sn-action` attributes).
2. **HTML Composition via Pandoc Slots or HTML Combinator Libraries:**
   - Keep prose, explanations, and KaTeX math in **Pandoc Markdown slots** (`::: {.slot name="..."}`, `#fragment`, or `src=`) so Pandoc handles Markdown/math compilation and humans can edit slide text effortlessly.
   - For widget-internal HTML UI (toolbars, buttons, status cards), you can use any HTML library you like; we recommend established combinator libraries such as **`lucid2`** (helper `renderHtml` / `svgToHtml` provided by `Slidenotes.FRP`) or **`blaze-html`** rather than hand-concatenating large HTML templates.

### Example: `diagrams` + `lucid2` Interactive Widget

```haskell
import Diagrams.Prelude ((#))
import Diagrams.Prelude qualified as D
import Graphics.Svg ((<<-))
import Graphics.Svg qualified as Svg
import Lucid qualified as L
import Lucid.Base (makeAttributes)
import Slidenotes.FRP

counterWidget :: WidgetProps -> WidgetMSF Text
counterWidget _wp =
  statefulWidget (0 :: Int) $ \frame count ->
    let next = foldl step count frame.events
        dia :: SlideDiagram
        dia =
          D.circle (fromIntegral (max 12 (20 + next * 4)))
            # D.fc (parseCssColour frame.palette.accent)
            # D.moveTo (D.p2 (120, -60))
        svgEl = renderDiagramCanvas 240 120 [Svg.Class_ <<- "sn-frp-svg"] dia
        out = renderHtml $
          L.div_ [L.class_ "sn-counter"] $ do
            svgToHtml svgEl
            L.button_ [L.type_ "button", makeAttributes "data-sn-action" "dec"] "-"
            L.span_ (L.toHtml (show next))
            L.button_ [L.type_ "button", makeAttributes "data-sn-action" "inc"] "+"
     in (out, next)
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

## 4. Testing Widgets Purely on Native GHC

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
