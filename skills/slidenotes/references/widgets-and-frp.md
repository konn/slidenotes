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

### Example: Minimal Interactive Counter Widget

```haskell
counterWidget :: WidgetProps -> WidgetMSF Text
counterWidget _wp =
  statefulWidget (0 :: Int) $ \frame count ->
    let next = foldl step count frame.events
        html =
          "<div class=\"sn-counter\">"
            <> "<button data-sn-action=\"dec\">-</button>"
            <> "<span>" <> T.pack (show next) <> "</span>"
            <> "<button data-sn-action=\"inc\">+</button>"
            <> "</div>"
     in (html, next)
  where
    step n (WEAction "inc") = n + 1
    step n (WEAction "dec") = n - 1
    step n _ = n
```

### Registering Custom Widgets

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
