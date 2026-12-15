# slidenotes — Architecture & Design Document

> **slidenotes** (*slide notes* + *denotes*): a Pandoc-flavored Markdown, CSS, Canvas, and Haskell/Wasm presentation tool inspired by [Sli.dev](https://sli.dev), uniting human-friendly Markdown authoring with Functional Reactive Programming (FRP) and denotational animations.

---

## 1. Motivation & Design Philosophy

Existing presentation tools force an awkward choice whenever a talk needs rich visuals or stepped explanations:

- **Pure Markdown slide tools** (Marp, Reveal.js) keep text clean, but break down as soon as you need Keynote-grade build animations, Magic Move morphing, stepped derivation trees, or synchronized Canvas/SVG diagrams.
- **Component-heavy web frameworks** (Sli.dev with Vue SFCs, Remotion, custom XML/HTML view layers) can render anything, but prose rapidly gets buried in raw HTML tags, Vue directives (`v-click`, `:class="{ ... }"`), and separate template files. While an AI agent can still edit those files, humans struggle to read and tweak everyday text or layout directly.

**slidenotes** bridges this gap with four guiding principles:

1. **Markdown stays clean and XML-free.** Everyday slides—including click reveals, build animations, callouts, boxes, Magic Move anchors, math, and syntax-highlighted code—are authored in **Pandoc-flavored Markdown** (`:::`, `[...]{...}`, `{#id .class key=val}`). No separate XML view files, no mandatory HTML/Vue boilerplate.
2. **Progressive complexity (Zero-Haskell to Full-Haskell).**
   - *Pure Markdown mode* works out of the box using a prebuilt generic WebAssembly runtime—no GHC installation required for simple decks.
   - *Haskell extension mode* lets authors embed bespoke interactive widgets and procedural graphics using **FRP (`dunai`)**, **`diagrams`**, and **`Rasterific`**, compiled to WebAssembly via the GHC Wasm backend.
3. **Dual human-first and agent-first ergonomics.**
   - **Workflow A (Human-first, agent-assisted):** A human writes slides from scratch in Pandoc Markdown and either writes or asks a coding agent to create individual diagrams, animations, or interactive widgets.
   - **Workflow B (Agent-first, human-refined):** A coding agent drafts and iterates on an entire deck from notes or papers, while the human performs fine-grained edits directly on readable Markdown, clean CSS, and small modular Haskell widgets.
4. **Denotational semantics in code and presentation.** Animations and stepped diagrams are expressed as pure, composable functions of discrete steps and continuous time (`MSF` / Reanimate-style time combinators), making them testable natively in GHC without a browser.

### Minimum Expressiveness Benchmark

Every architectural choice in this document is validated against real technical lecture decks (e.g., university/study-group PL semantics talks):

- Custom visual themes (such as a Keynote-style chalkboard theme with textured backgrounds, custom image/SVG-mask/emoji bullets, and surface-aligned cutouts).
- Heavy LaTeX math (KaTeX) with reusable macro packs (`.sty` / YAML / TOML), `\htmlClass`, `\textcolor`, and `\phantom` alignment.
- Syntax-highlighted code blocks with step-by-step line highlighting and code Magic Move.
- Keynote-like builds (`pop`, `wipe-right`, `wipe-down`, `drop`, `after` delays) and cross-slide **Magic Move** transitions.
- Stepped interactive diagrams and pedagogical widgets:
  - Proof / derivation trees (`bussproofs`-style DSL with level, DFS, post-order, value propagation, and unification holes).
  - Step-by-step program execution traces and invariant checkers.
  - Progressive tables (e.g., Kleene fixed-point chains) with layout stability (hidden cells reserve space so slides never jitter).
  - Continuous, eased Canvas/SVG diagrams synced to click steps (`StepCanvas` semantics: smooth easing when advancing forward, instant snap when stepping backward or jumping, automatic HiDPI scaling, theme CSS variable reactivity, and overlaid KaTeX labels).
- Smart presenter ergonomics: fast key-repeat, `↑`/`↓` peek-and-return navigation history stack, speaker notes, LAN presenter remote, virtual laser pointer, and in-place freehand ink annotations.

---

## 2. High-Level Architecture

slidenotes splits cleanly between **build-time compilation (native GHC + Shake)** and **browser-time presentation (GHC Wasm + Miso + Dunai)**.

```mermaid
flowchart LR
  subgraph Sources["Authoring Inputs"]
    MD["slides.md<br/>(Pandoc Markdown)"]
    CFG["slidenotes.toml / .yaml<br/>(Config & Shortcuts)"]
    MAC["macros.sty / macros.yaml<br/>(TeX Macros)"]
    CSS["styles/*.css<br/>(Themes & Slidev Adapters)"]
    HS["widgets/*.hs<br/>(Optional Haskell FRP / diagrams)"]
  end

  subgraph Build["Build-Time Pipeline (Native GHC + Shake)"]
    COMP["slidenotes-compiler<br/>Pandoc + Skylighting"]
    WASMBUILD["GHC Wasm Backend<br/>(wasm32-wasi-cabal + wasm-opt)"]
  end

  subgraph Bundle["Deck Artifacts (Static or Served — No AST IR Bundled)"]
    HTML["index.html (Prerendered Slide & Note Templates\n+ Inline Runtime Manifest JSON)"]
    WASM["slidenotes.wasm\n(Prebuilt or Custom)"]
    ASSETS["runtime.js + styles.css + assets/"]
  end

  subgraph Runtime["Browser Runtime (Wasm + JSFFI)"]
    MISO["Miso App (Single Source of Truth)\nHydration, Nav, Magic Move, Shortcuts,\nPresenter, Laser, Ink"]
    DUNAI["Dunai MSF Widget Host\n(Miso.Canvas + rAFSub + diagrams)"]
    KATEX["KaTeX JSFFI Bridge"]
  end

  subgraph Live["Live Server (Optional: slidenotes serve)"]
    SRV["Warp + WebSockets\nLive Reload + LAN Remote + Optional Ink Persistence"]
  end

  MD & CFG & MAC --> COMP --> HTML
  CSS --> COMP --> ASSETS
  HS -.-> WASMBUILD --> WASM
  HTML & WASM & ASSETS --> MISO
  MISO <--> DUNAI
  MISO <--> KATEX
  MISO <--> SRV
```

### Why Build-Time Prerendering to Static HTML (No Runtime AST IR)?

`slidenotes-compiler` uses a typed **internal** IR during compilation (to resolve click counts, cascading list policies, list-item attribute lifting, Magic Move code diffs, and external `src=` includes), then emits **prerendered static HTML** directly into `dist/index.html` (with each slide and speaker-note block stored in clean `<template>` elements carrying `data-click`, `data-anim`, `data-move`, and `data-widget` attributes) plus a tiny inline JSON **runtime manifest** (`DeckManifest`: config, shortcuts, KaTeX macros, slide count, and click totals—just a few KB). **No full Slide AST IR is shipped in the static bundle.**

This gives four major advantages:

1. **Full Pandoc fidelity:** Native `pandoc` (3.14+) supports fenced divs, bracketed spans, attribute lists, `markdown_in_html_blocks`, pipe/grid tables, footnotes, citations, and math without reimplementing a parser.
2. **Smallest possible Wasm binaries:** Neither `pandoc`/`skylighting` nor a Markdown AST decoder/renderer needs to live inside `.wasm`—the runtime focuses purely on slide hydration, click stepping, Magic Move, widget mounting, and live presentation features.
3. **Clean KaTeX & Magic Move DOM stability:** Because slide prose and `skylighting` code HTML are prerendered statically, KaTeX DOM transformations and FLIP animations never fight Virtual DOM diffing.
4. **Static diagnostics & instant first paint:** Missing widget names, malformed click expressions, invalid Magic Move keys, or broken TeX macros are caught at compile time before the browser opens, and the emitted HTML is immediately readable and inspectable.

---

## 3. UI & FRP Architecture: Single Source of Truth (Miso + Dunai)

### Architectural Decision & Rationale

A key design question is how to combine DOM-based slide rendering with continuous-time FRP animations without creating two competing global state managers.

| Approach | Assessment |
|---|---|
| **Miso (`1.15`) as sole runtime + Dunai (`MSF`) as isolated widget kernel** *(Chosen)* | Miso 1.15 natively supports GHC Wasm + JSFFI and ships with `Miso.Canvas`, `Miso.Subscription.RAF` (`rAFSub`), and scoped `Component`s. Miso owns 100% of deck state and browser wiring; Dunai runs strictly inside individual FRP/animation widget components (~100 lines of glue). No dual global state. |
| **Dunai + custom/external DOM backend** | No maintained GHC-Wasm DOM backend exists for `dunai`. Writing one requires implementing keyed VDOM reconciliation, SVG namespaces, event delegation, lifecycle hooks, routing, and WebSocket management—essentially reimplementing Miso from scratch. |
| **Reflex / Reflex-DOM** | Expressive, but `reflex-dom` is outside Stackage nightly, carries a heavy `jsaddle`/`ghcjs-dom` dependency graph on GHC 9.12 + Wasm, produces large Wasm binaries, and is awkward for continuous 60fps time-easing animations compared to arrowized FRP. |
| **Custom FRP engine from scratch** | High risk of reinventing glitch-free push-pull scheduling, dynamic switching, and memory management—diverting effort from the presentation engine itself. |

### How Miso and Dunai Cooperate Without Dual State

There is **only one global state manager: Miso**.

- **Miso (`slidenotes-runtime`)** owns:
  - Navigation state (`slideIndex`, `clickIndex`, `stepDirection`, `navHistoryStack`).
  - Layout scaling (logical `1024×576` coordinate stage fitted to the viewport), auto-spread layout pass, and Magic Move FLIP transitions.
  - Keyboard shortcut dispatch (including fast repeat and `↑`/`↓` breadcrumb stack).
  - Presenter view, BroadcastChannel / WebSocket synchronization, virtual laser pointer, and in-place freehand ink overlay.
  - Mounting slide content and widgets via `Miso.Component`.
- **Dunai (`slidenotes-frp`)** lives **strictly inside** reactive animation/Canvas widgets:
  - A widget author defines a pure `MSF` (or a higher-level `StepDiagram` / `Animation` combinator built on `MSF`).
  - Miso wraps that `MSF` in a tiny, generic `msfCanvasComponent` (or `msfSvgComponent`) using `Miso.Canvas` and `Miso.Subscription.RAF`.
  - On each click update or `requestAnimationFrame` tick, Miso feeds a read-only `WidgetFrame` snapshot into the `MSF`, obtains `(RenderCmd, nextMSF)`, stores `nextMSF` as the component's local opaque model, and executes `RenderCmd` on the Canvas/SVG.
  - When a slide unmounts, Miso automatically tears down the component and cancels its `rAFSub`.

### Three Widget Authoring Tiers

Authors (and coding agents) choose the lightest tier that fits the visual:

1. **Tier 1 — Pure Step View (`WidgetEnv -> View a`):** Stateless click-reactive DOM + KaTeX widgets (e.g., `Agenda`, `StepTable`, `DerivationTree`, `CodeTrace`). No FRP boilerplate needed.
2. **Tier 2 — Interactive Miso Component (`Component parent model action`):** Stateful DOM widgets with local controls (buttons, sliders, text inputs, interactive evaluators).
3. **Tier 3 — Pure FRP / Canvas / `diagrams` Widget (`MSF (Reader ThemePalette) WidgetFrame RenderOutput`):** Continuous-time animations, interpolated diagrams, physics/simulations, and `diagrams` / `Rasterific` drawings.

### Core FRP Combinators (`Slidenotes.FRP`)

Inspired by real-world `StepCanvas` usage and `Reanimate`:

```haskell
-- Snapshot delivered to an FRP widget on each frame or step transition
data WidgetFrame = WidgetFrame
  { wfStep      :: !Int                 -- Current local step (0..steps)
  , wfDirection :: !StepDirection       -- Forward | Backward | Jump
  , wfDt        :: !Double              -- Frame delta in seconds
  , wfTime      :: !Double              -- Continuous elapsed seconds (when loop=True)
  , wfPointer   :: !(Maybe (Double, Double)) -- Logical canvas pointer coordinates
  , wfSize      :: !(Double, Double)    -- Logical CSS-pixel (width, height)
  }

-- Smoothly interpolates toward wfStep when advancing forward,
-- and snaps immediately when stepping backward or jumping into a slide.
stepProgress :: Easing -> Duration -> MSF m WidgetFrame Double

-- Reanimate-style denotational animation lifted into MSF
type Animation a = Duration -> Time -> a
playAnimation :: Animation a -> MSF m WidgetFrame a
```

Key presentation invariants guaranteed by `slidenotes-frp` and `msfCanvasComponent`:
- **Forward ease / backward snap:** Stepping forward (`wfDirection == Forward`) interpolates smoothly using the configured easing curve; stepping backward (`Backward`), jumping slides (`Jump`), or skipping clicks snaps directly to the target pose so animations never play awkwardly in reverse.
- **Automatic HiDPI scaling:** `msfCanvasComponent` automatically scales backing canvas pixels by `devicePixelRatio * slideScale` while exposing clean logical CSS-pixel coordinates to the author.
- **Reactive CSS theme tokens:** `ThemePalette` reads CSS custom properties (`--sn-*`) from the active slide container so `diagrams`, `Rasterific`, and Canvas strokes update automatically when switching themes (e.g., light, dark, chalkboard).
- **Math/DOM overlays on Canvas:** Markdown content inside a widget fenced div is rendered as positioned DOM/KaTeX overlays above the `<canvas>`, avoiding blurry rasterized math text.
- **Pure browser-free testing:** Because `MSF` widgets are pure Haskell streams over `WidgetFrame`, unit and property tests can step them deterministically in native `cabal test`.

### Graphics Backends (`diagrams` & `Rasterific`)

- **Canvas 2D backend (primary for 60fps):** Translates `diagrams-lib` primitives (or direct `Miso.Canvas` commands) into HTML5 Canvas 2D draw calls via `Miso.Canvas`.
- **Inline SVG backend (`diagrams-svg`):** Ideal for crisp vector figures that participate in CSS styling, SVG filters (e.g., chalk-stroke turbulence filters), hover interactions, or Magic Move morphing.
- **Rasterific backend (`diagrams-rasterific` / `Rasterific`):** Supported both at build time (pre-rendered PNG/WebP assets cached by Shake) and at runtime (rendering RGBA buffers into Canvas `ImageData` when custom raster effects are desired).

---

## 4. Pandoc-Flavored Markdown DSL

The Markdown syntax is designed so both humans and coding agents can read, edit, and diff slides effortlessly without wrestling with raw HTML or XML.

### Deck Structure & Frontmatter

- Slides are separated by `---` (thematic break).
- The top YAML frontmatter sets deck defaults (or references `slidenotes.toml` / `slidenotes.yaml`).
- Each slide may begin with an optional per-slide YAML block (`layout`, `transition`, `class`, `clicks`, `background`).

```markdown
---
title: "Welcome to slidenotes"
theme: chalkboard
aspectRatio: 16/9
canvasWidth: 1024
transition: fade
layout: cover
---

# Welcome to slidenotes {#hero move="chapter-title"}

[Interactive Slides with Markdown & Haskell FRP]{.subtitle}

[Your Name]{.author}

---
transition: magic-move
---

# Welcome to slidenotes {#hero move="chapter-title"}

::: {.lead .wipe-right click=1}
Write clean **Pandoc-flavored Markdown** — animate with **Keynote-style builds** and **Haskell FRP**.
:::

::: {.clicks depth=2}
- Everyday slides stay readable and XML-free
  - Built-in clicks, `.pop`, `.drop`, `.wipe-right`, and Magic Move
- [Extend any slide with `dunai` FRP and `diagrams` Canvas widgets]{.arrow}
:::

::: notes
- Walk through the transition, then demonstrate live stepping and presenter view.
:::
```

### Declarative Clicks, Per-Item Effects, Slide Transitions & Magic Move

All standard Keynote-style behaviors map to concise Pandoc attributes (no raw HTML or XML needed):

| Feature | Pandoc Markdown Syntax | Semantics |
|---|---|---|
| Sequential click reveal | `{.click}` | Reveals at `prevClick + 1` |
| Explicit click step / range | `{click=3}`, `{click="2..4"}` | Visible at step ≥ 3, or strictly during steps 2–4 |
| Always visible / pre-click | `{click=0}` or `{.always}` | Visible immediately on slide entry (even when `incremental: true`) |
| Simultaneous with previous | `{click="+0"}` | Triggers on the same click as the preceding item |
| Per-list incremental override | `::: {.incremental depth=2}` / `::: {.nonincremental}` | Turns incremental bullets on/off for a single list (aliases: `.clicks` / `.static`) |
| Keynote build animations | `{.pop}`, `{.drop}`, `{.wipe-right}`, `{.wipe-left}`, `{.wipe-down}`, `{.wipe-up}`, `{.fade}`, `{.scale}`, `{.draw}` | Built-in CSS/WAAPI entrance animations |
| Chained timing | `{after=0.5s dur=0.4s ease=spring}` | Delays/shapes build relative to its trigger click |
| Click-conditional class | `{class-at="5..6:mv-on"}` | Toggles `.mv-on` only on clicks 5–6 (replaces Vue `:class`) |
| Magic Move anchor | `{move="hero-eq"}` or `{#hero-eq .move}` | Morphs position, scale, and opacity across adjacent slides via FLIP |
| Multi-column layout | `::: {.columns ratio="2:3" gap=32}` / `::: {.column width=40%}` | Responsive Grid/Flex columns on the fixed `1024×576` logical canvas (`layout: two-cols` also supported) |
| Absolute canvas pin | `::: {.pin x=620 y=140 w=340 anchor=tl}` | Pins any block, image, span, or widget in logical `1024×576` coordinates (`x/y/left/top/right/bottom/w/h/rotate/anchor`) |
| TikZ-like anchor connector | `::: {.connect from="#a.south" to="#b.west" bend=25 arrow=end .draw click=2}` | Draws SVG paths/arrows/braces between arbitrary DOM or KaTeX `\mark` anchors on the slide overlay SVG |
| Anchor ring / highlight | `::: {.ring target="#a" shape=ellipse pad=6 .draw click=1}` | Draws an animated SVG ellipse/rounded-box highlight around a DOM or KaTeX anchor |
| Built-in box / callout | `::: {.box .red label="① Key Idea" click=1}` | Styled semantic containers without custom components |
| Inline callout bubble | `[Usually omitted]{.callout tail=left .pop click=4 after=0.5s}` | Positioned annotation callout |
| Speaker notes | `::: notes` ... `:::` or `<!-- ... -->` | Shown only in Presenter View (both syntaxes supported) |
| Scoped slide CSS | ```` ```css {.slide-style} ```` or `<style>` block | Scoped automatically to the current slide |

#### Cascading Default List-Stepping Policy (No Wrapper Boilerplate)

Wrapping every bullet list in `::: {.clicks}` is noisy when most slides reveal bullets one by one. `slidenotes` adopts a **4-level cascading policy** compatible with Pandoc/Quarto conventions:

1. **Deck default (`slidenotes.toml` `[deck.lists]` or top YAML frontmatter):** Set `incremental: true` (plus `incremental-depth: 2` and `list-animation: fade`) once for the entire deck, then write ordinary Markdown bullets (`- item`) with zero wrapper syntax.
2. **Slide override (per-slide YAML frontmatter):** Override a single slide with `incremental: false` (e.g., an overview/summary slide) or `incremental: true` / `list-animation: wipe-right`.
3. **List override (Pandoc fenced divs):** Wrap a single list in `::: {.incremental}` (alias `.clicks`) to step it, or `::: {.nonincremental}` (alias `.static`) to show it all at once.
4. **Item override (attribute lifting):** Even on an `incremental: true` slide, individual items can override timing or animation via a wrapping span (`- [Context shown immediately]{.always}`) or trailing empty attribute marker (`- Appears early []{.pop click=1}`), which `slidenotes-compiler` lifts onto the enclosing `<li>`.

#### Pandoc Reader Extensions (`markdown_in_html_blocks`) & Pandoc Filters

`slidenotes-compiler` runs Pandoc with `Ext_fenced_divs`, `Ext_bracketed_spans`, `Ext_fenced_code_attributes`, `Ext_inline_code_attributes`, `Ext_header_attributes`, `Ext_link_attributes`, `Ext_tex_math_dollars`, `Ext_raw_html`, **`Ext_markdown_in_html_blocks`**, and **`Ext_markdown_attribute`** enabled by default:

- Whenever an author uses a raw HTML escape hatch (e.g., `<div class="custom-grid">` or `<details>`), Markdown formatting, lists, `$math$`, and Pandoc spans inside the HTML block are still parsed automatically (`markdown_in_html_blocks`).
- To pass literal raw HTML verbatim without Markdown parsing, use Pandoc's fenced raw attribute block (```` ```{=html} ... ``` ````) or disable `-markdown_in_html_blocks` in `[markdown] extensions`.
- **Configurable extensions:** Deck config (`[markdown] extensions = ["+emoji", "-implicit_figures"]`) and frontmatter can enable (`+ext`) or disable (`-ext`) any Pandoc Markdown extension cleanly.
- **Pandoc Filters:** Because compilation runs on Pandoc's AST (`Pandoc`) before lowering to the compiler-internal slide IR, the pipeline is designed to accept standard Pandoc filters (`[markdown] filters = [...]` — Lua filters, JSON filters, and composable Haskell `Pandoc -> m Pandoc` transforms) prior to slide lowering.

#### Slide-to-Slide Transitions

Every slide (or the deck config) can declare a slide transition via `transition:` (and optional `transition-out:`):

- **Built-in transitions:** `fade`, `dissolve`, `magic-move`, `swap` (Keynote-style 3D card swap), `wipe-left`, `wipe-right`, `wipe-up`, `wipe-down`, `slide-left`, `slide-right`, `push`, `zoom`, `none`.
- **Custom transitions:** Any CSS `@keyframes` / View Transition name defined in the deck's stylesheet can be referenced directly by name (`transition: custom-curtain`).

#### Per-Item List Effects & Out-of-Order / Partial Reveals

**Out-of-order reveals** work uniformly across lists, blocks, headings, code blocks, images, and inline spans: assign explicit `click=1`, `click=2`, … (or `click=0` / `.always`) in any document order, and any partial phrase inside a paragraph can reveal independently (`Here is the [punchline]{.pop click=1} right up front.`).

```markdown
---
incremental: true
---

# Out-of-Order & Per-Item Effects

- [Always shown as context]{.always}
- [Revealed second, drops from above]{.drop click=2}
- [Revealed **first**, pops in early]{.pop click=1}
- Revealed third with a wipe []{.wipe-right click=3}
```

### Magic Move Implementation Strategy

When transitioning between slide $i$ and slide $i+1$ (when `transition: magic-move` is active or matching `move="key"` elements exist on both slides):

1. **Match** elements sharing the same `move` key (or `#id` with `.move`).
2. **First / Last / Invert / Play (FLIP):** Measure bounding boxes and computed styles in logical slide coordinates before and after switching, apply inverse CSS transforms/clip/opacity, then animate smoothly to the target geometry via the Web Animations API (or CSS View Transitions API where supported).
3. **Code Magic Move:** For two fenced code blocks sharing `move="key"`, diff lines at build time in Haskell (`slidenotes-compiler`) and emit per-line identities so shared lines glide smoothly into their new positions while added/removed lines fade in/out.

### Math (KaTeX), Reusable Macros & Animated Sub-Expressions

- Inline `$...$` and display `$$...$$` math are parsed natively by Pandoc (`tex_math_dollars`) and emitted cleanly as `.sn-math` hooks for the KaTeX JSFFI bridge.
- Custom TeX macros can be supplied via:
  - Standard LaTeX `.sty` files (`\newcommand`, `\renewcommand`, `\DeclareMathOperator` parsed at build time), or
  - YAML/TOML macro tables in `slidenotes.yaml` / `slidenotes.toml`.
- **KaTeX math as animation & Magic Move targets** works at two levels:
  1. **Whole equations** wrapped in a Pandoc span or div: `[$E = mc^2$]{.pop click=2 move="einstein"}` or `::: {.wipe-right click=1}` around `$$...$$`.
  2. **Sub-expressions inside a single equation** via built-in slidenotes KaTeX macros (enabled via `trust_html_class = true`):
     - `\click{2}{expr}` — reveals `expr` at click 2 (reserving layout space with `visibility: hidden` so the equation never jumps!).
     - `\anim{pop}{2}{expr}` — reveals `expr` at click 2 with the `.pop` (or `.wipe-right`, `.drop`, `.fade`) build animation.
     - `\hl{5..6}{expr}` — highlights `expr` only on clicks 5–6.
     - `\move{lhs}{expr}` — tags `expr` as a **Magic Move** anchor so an individual term inside an equation glides across slides into its new position!
     - `\mark{id}{expr}` — tags `expr` as a named **TikZ-style anchor** (`data-anchor="id"`) so `.connect` / `.arrow` / `.ring` overlays (or FRP `WidgetFrame.anchors`) can draw paths directly to/from individual sub-expressions!
     These macros expand to KaTeX `\htmlClass` / `\htmlData` wrappers that the Miso runtime automatically binds to the same click/animation/Magic Move/SVG-connector engine as ordinary DOM elements.

### Syntax Highlighting (`skylighting`)

- Powered at build time by Pandoc's pure-Haskell **`skylighting`** library (zero runtime JS highlighter dependency).
- **Theme reuse & compatibility:**
  - Ships with all built-in Skylighting styles: `pygments`, `kate`, `breezeDark`, `tango`, `zenburn`, `espresso`, `monochrome`, `haddock`.
  - Natively loads any **KDE `KSyntaxHighlighting` `.theme` JSON** file and custom **KDE `.xml` syntax definitions** (making it straightforward to highlight Lean, Agda, Coq, Haskell, IMP, etc.).
  - Emits semantic CSS classes (`.sn-code .kw`, `.dt`, `.fu`, `.co`, ...) bound to CSS custom properties (`--sn-tok-kw`, `--sn-tok-fn`, ...) so themes (including dark/light/chalkboard) can override code colors cleanly.
  - Provides a CLI helper (`slidenotes import-theme`) to convert Pygments CSS styles or VS Code TextMate color themes into `.theme` JSON / CSS variable sheets.
- **Stepped line highlighting:** Fenced code attributes support click-stepped line focus:
  ````markdown
  ```haskell {.numberLines hl="all|2-3|5" move="eval-fn"}
  eval :: Aexp -> State -> Int
  eval (Num n) _      = n
  eval (Var x) s      = s x
  eval (Add a b) s    = eval a s + eval b s
  ```
  ````

### Embedding Widgets & Rich Content Inside Widgets

Both built-in widgets and custom Haskell widgets use the same Pandoc fenced-div syntax, with **three complementary ways** to pass rich text, Markdown, math, or large source payloads into a widget:

1. **Inline Markdown & Named Slots (for concise labels, overlays, and captions):**
   Everything inside a `::: {.widget ...}` body is compiled by Pandoc + KaTeX + Skylighting into prerendered HTML `<template data-slot="...">` fragments attached to the widget mount node and exposed to the widget as click-aware slots:
   - Default body slot (`slot "default"`): ordinary Markdown prose, lists, code, or math.
   - Named slots (`::: {.slot name="header"}` / `::: {.slot name="caption"}`): structured rich-text regions rendered inside the widget.
   - Positioned overlays (`::: {.overlay top="8px" right="12px"}`): DOM/KaTeX overlays placed crisply above a `<canvas>`.

2. **Indirect Named Fragments (`content="#id"` / `slot-ref="#id"`):**
   When rich text inside a widget would be too large or noisy inline, define it outside the widget as a hidden fragment block (`::: {#proof-notes .fragment}` … `:::`) and reference it by ID (`content="#proof-notes"`).

3. **External File Includes (`src="path/to/file"`):**
   Large proofs, Markdown snippets, code listings, or data files can live in separate files (`src="proofs/stlc-app.tex"`, `src="snippets/sidebar.md"`). `slidenotes-compiler` resolves them at build time and registers them as **Shake dependencies** so editing any included file triggers an incremental rebuild and live reload automatically.

```markdown
::: {.widget name="GraphMorph" kind="lattice" steps=3 duration=600}
::: {.slot name="caption"}
**Continuous map** $f : \Omega \to \mathbb{O}$ preserving suprema.
:::
::: {.overlay top="8px" right="12px"}
[$f(\bigsqcup_n x_n) = \bigsqcup_n f(x_n)$]{.pop click=2}
:::
:::

::: {.widget name="DerivationTree" at=1 order=dfs src="proofs/stlc-app.tex"}
:::

::: {.widget name="StepCard" content="#long-explanation"}
:::

::: {#long-explanation .fragment}
Any multi-paragraph **Markdown**, equations, or code block can live cleanly here
without cluttering the widget block above.
:::
```

- Built-in widgets shipped in the generic Wasm runtime: `Box`, `Callout`, `Agenda`, `Columns`, `DerivationTree` (bussproofs-like DSL), `CodeTrace`, and `StepTable`.

### User Deck Authoring Experience (Pure Markdown vs. Cabal Widget Library)

Authoring scales cleanly from a single Markdown file to a full IDE-backed Haskell project:

1. **Pure Markdown Deck (Zero-Haskell):**
   ```text
   my-talk/
   ├── slides.md
   ├── slidenotes.toml      # optional
   ├── styles/theme.css     # optional
   └── assets/              # optional images/fonts
   ```
   No GHC or Cabal installation required—`slidenotes serve` / `slidenotes build` uses the prebuilt generic `slidenotes.wasm` runtime containing all built-in animations and widgets.

2. **Deck with Custom Haskell Widgets (Standard Cabal Library + Full HLS Support):**
   Running `slidenotes init --with-haskell` (or `slidenotes add-widgets` in an existing deck) scaffolds a standard Cabal package alongside `slides.md`:
   ```text
   my-talk/
   ├── slides.md
   ├── slidenotes.toml
   ├── cabal.project        # native GHC + HLS (with ghc-wasm-compat)
   ├── cabal-wasm.project   # wasm32-wasi-cabal target (managed by slidenotes)
   ├── hie.yaml             # zero-config HLS cradle for VS Code / Neovim / Emacs
   └── my-talk-widgets/
       ├── my-talk-widgets.cabal
       ├── src/
       │   ├── Widgets/Registry.hs   # exports deckWidgets :: WidgetRegistry
       │   └── Widgets/Orbit.hs      # custom Dunai FRP / diagrams widgets
       └── test/
           └── Test.hs               # native browser-free MSF unit/PBT tests
   ```
   Because custom widgets live in a regular Cabal library depending on `slidenotes-frp` and `slidenotes-runtime` (with `ghc-wasm-compat`), authors get full **Haskell Language Server (HLS)** autocompletion, hover types, jump-to-definition, and fast native `cabal test`—while `slidenotes build` / `slidenotes serve` compiles the library to Wasm via Shake behind the scenes.

### Authoring Agent Skill (`skills/slidenotes`)

To make Workflow A and Workflow B first-class across **Claude Code, ChatGPT/Codex, and Antigravity**, the repository will ship a dedicated, distributable **slidenotes Authoring Agent Skill** (`skills/slidenotes/SKILL.md` with compact references for the Pandoc DSL, animations/Magic Move, CSS theme tokens, and `slidenotes-frp` widget authoring):

- `slidenotes init` can scaffold `.agents/skills/slidenotes/` (and `.claude/skills/slidenotes` symlink) directly into a user's deck repository.
- Guides coding agents to write idiomatic, human-editable Pandoc Markdown (avoiding raw XML/HTML sprawl), use built-in animations/KaTeX macros before reaching for custom code, and isolate custom Haskell widgets cleanly into the deck's Cabal library.

---

## 5. Configuration, Shortcuts & Theming

### Unified Deck Configuration (`slidenotes.toml` or `slidenotes.yaml`)

Both TOML and YAML are supported (auto-detected by filename; YAML frontmatter in `slides.md` overrides deck defaults).

```toml
[deck]
title = "Programming Language Semantics"
theme = "chalkboard"          # built-in, local path, or Slidev-adapted theme
aspect_ratio = "16/9"
canvas_width = 1024
transition = "fade"
auto_spread = true            # distribute vertical whitespace automatically (opt-out: .no-spread)
auto_lang_en = true           # tag pure-English blocks lang="en" for clean hyphenation

[deck.lists]
incremental = false           # set true to reveal bullets 1-by-1 across the deck by default
depth = 2                     # auto-stepped nesting depth (1, 2, ... or "all")
animation = "fade"            # default build animation for incremental list items

[markdown]
extensions = ["+markdown_in_html_blocks", "+markdown_attribute"]
filters = []                  # optional Pandoc Lua / JSON filters run before slide lowering

[fonts]
sans = "Hiragino Maru Gothic ProN, Zen Maru Gothic, sans-serif"
serif = "Hiragino Mincho ProN, serif"
mono = "JetBrains Mono, ui-monospace, monospace"

[math]
engine = "katex"
macros_files = ["mymacros.sty", "macros/domain.yaml"]
trust_html_class = true

[code]
theme = "pygments"            # or path to a KDE .theme JSON file
syntax_defs = ["syntaxes/imp.xml"]
line_numbers = false

[presenter]
enabled = true
show_next_click = true
timer_minutes = 45
lan_remote = true
bind = "0.0.0.0"
port = 3030
annotations_file = ".slidenotes/annotations.json"

[shortcuts]
repeat_initial_ms = 260       # fast hold-to-repeat
repeat_interval_ms = 60

[shortcuts.bindings]
# Supports keyboard combos, taps (TapLeft/TapCenter/TapRight/Tap),
# double-taps (DoubleTap*), clicks (Click*), double-clicks (DoubleClick*),
# and 4-way swipes (SwipeRight/SwipeLeft/SwipeUp/SwipeDown).
next_step       = ["ArrowRight", "Space", "TapCenter", "ClickCenter", "SwipeLeft"]
prev_step       = ["ArrowLeft", "TapLeft", "ClickLeft", "SwipeRight"]
slide_start     = ["ArrowUp", "PageUp", "SwipeDown"]
slide_end       = ["ArrowDown", "PageDown", "SwipeUp"]
first_slide     = ["Home"]
last_slide      = ["End"]
toggle_laser    = ["l"]
toggle_ink      = ["p"]
clear_ink       = ["Shift+p", "Shift+d"]
toggle_overview   = ["o"]
open_presenter    = ["s"]
toggle_fullscreen = ["f"]
# Optional breadcrumb actions: peek_prev_slide, skip_or_return
```

### Styling & Sli.dev Theme Reuse

- **Design tokens via CSS Custom Properties (`--sn-*`):**
  - Palette (`--sn-bg`, `--sn-fg`, `--sn-accent`, `--sn-emph`, `--sn-muted`, `--sn-shape-1`..`6`).
  - Typography (`--sn-font-body`, `--sn-font-heading`, `--sn-font-mono`, `--sn-font-chalk`).
  - Bullets (`--sn-bullet-content`, `--sn-bullet-image`, `--sn-bullet-mask`, per-item overrides `.arrow`, `.emo`).
  - Background textures (`--sn-bg-image`, plus runtime `--sn-bg-x`/`--sn-bg-y` surface alignment for `.sn-board-fill` cutouts).
- **Slidev compatibility layer (`slidenotes-theme-slidev`):**
  - Maps standard `--slidev-*` CSS custom properties and `.slidev-layout` / `.slidev-vclick-*` selectors onto slidenotes equivalents so existing Slidev CSS themes and custom stylesheets can be reused with minimal adaptation and **without requiring Node.js or UnoCSS**.
  - Pure CSS by default; decks that explicitly want an external CSS preprocessor (Tailwind/UnoCSS/LightningCSS) can hook it into a Shake rule cleanly.

---

## 6. Presenter Display, LAN Remote, Laser Pointer & In-Place Ink

### Dual Transport Architecture

| Mode | Transport | Capabilities |
|---|---|---|
| **Live Server (`slidenotes serve`)** | Warp + WebSockets (`ws://<lan-ip>:3030/ws`) | Multi-device LAN sync (projector + presenter laptop + phone/tablet remote), QR code printed in terminal, live reload on Markdown/CSS/Haskell rebuild, ephemeral live ink (with optional persistence to disk) |
| **Standalone Static Export (`slidenotes build`)** | Browser `BroadcastChannel` API (plus optional `?ws=` relay) | Dual-window Presenter View in the same browser with zero backend; ephemeral in-memory laser pointer & ink (with optional `localStorage` persistence) |

### Sync Protocol (`Slidenotes.Protocol`)

A small typed JSON message ADT shared between `slidenotes-server` and `slidenotes-runtime`:

- `SyncNav { slide :: Int, click :: Int, direction :: StepDirection }`
- `LaserMove { active :: Bool, x :: Double, y :: Double }` (normalized `[0, 1]^2` slide coordinates)
- `InkStrokeStart | InkStrokePoint | InkStrokeEnd | InkUndo | InkClear { slide :: Int }` (vector strokes stored in logical `1024×576` coordinates so drawings align identically across projector, laptop, and tablet resolutions)
- `PresenterTimer { running :: Bool, elapsedSec :: Int }`
- `ReloadDeck { revision :: Text }` (live reload trigger from Shake)

### Presenter View (`/presenter`)

Because each slide and its speaker notes are prerendered into lightweight `<template>` blocks in `index.html`, Presenter View requires zero Markdown parsing in Wasm:

- **Current slide** (live view with synchronized laser/ink mirror) + **Next click / next slide preview** stamped independently from the slide `<template>`s.
- **Speaker notes / script** rendered from `::: notes` / `<!-- ... -->` (preserving Markdown formatting and KaTeX math) with adjustable font size.
- **Elapsed & countdown timer** + slide progress bar + clickable slide overview drawer.
- **Mobile/tablet remote layout** (responsive): swipe/tap next & prev, speaker script, touch-drag virtual laser pointer, and stylus/finger **ephemeral drawing pad** (clearable with one tap, or optionally persisted per slide) projected live onto the main screen.

### PDF Export (`?print` Mode & `slidenotes export pdf`)

Because slides are prerendered static HTML on a fixed logical canvas (`1024×576` / configured aspect ratio) and FRP widgets obey the instant-snap invariant on jumps, PDF export achieves 100% visual fidelity with browser rendering (KaTeX, CJK fonts, chalkboard textures, Canvas/`diagrams`, `skylighting`, custom CSS) without requiring Node.js or Playwright:

1. **Print layout mode (`?print`):**
   - Expands slides vertically with `@page { size: 1024px 576px; margin: 0; }`, `break-after: page`, `print-color-adjust: exact`, and disables CSS transitions/animations (`animation: none; transition: none;`).
   - Supports two click-expansion modes:
     - **Final state per slide (default, `?print`):** Renders each slide at its final click count (1 slide = 1 PDF page).
     - **Per-click steps (`?print&clicks=steps` / `--with-clicks`):** Expands clicks `0..N` of each slide into separate pages; `StepCanvas` / `dunai` widgets snap cleanly to each step's final pose.
   - Optional speaker-note handout layout (`?print&notes` / `--with-notes`).
   - Sets `window.__slidenotesReady = true` once `document.fonts.ready`, KaTeX rendering, and all Canvas/SVG widgets have completed their initial draw.
2. **Zero-Node CLI automation (`slidenotes export pdf`):**
   - Launches local Chrome/Chromium (`--headless --remote-debugging-port=0`) and drives Chrome DevTools Protocol (`Page.printToPDF` with `printBackground: true`, `preferCSSPageSize: true`) directly from Haskell via `websockets` + `aeson` after awaiting `window.__slidenotesReady`.
   - Also works manually in any browser via `?print` → Print → Save as PDF.

---

## 7. Monorepo Layout & Shake Build System

Following the `konn/cabal-scaffold` monorepo convention (`packages: */*.cabal`) and the `konn/humblr` multi-project Cabal + Shake pattern, packages live directly at top-level directories while native, WebAssembly, and Shake build configurations are cleanly separated so **Haskell Language Server (HLS)** works natively on every package (including Wasm modules via `ghc-wasm-compat`).

### Monorepo Directory Layout

```text
slidenotes/
├── cabal-scaffold.yaml           # cabal-scaffold monorepo config (template: monorepo-single)
├── cabal-common.project          # Shared constraints, source-repository-packages, flags
├── cabal.project                 # Native GHC 9.12 + HLS (packages: */*.cabal, ghc-wasm-compat)
├── cabal-wasm.project            # wasm32-wasi-ghc / wasm32-wasi-cabal target
├── cabal-shake.project           # Dedicated project file for shake-slidenotes
├── hie.yaml                      # HLS Cabal cradle
├── shake-slidenotes/             # Shake build orchestrator (dev, wasm, bundle, test, release)
├── slidenotes/                   # Umbrella CLI package (slidenotes init|dev|serve|build|check|import-theme)
├── slidenotes-core/              # Shared runtime manifest, config/shortcut types & sync protocol (native + Wasm)
├── slidenotes-frp/               # Pure Dunai FRP combinators, animations, diagrams/Rasterific bridges (native + Wasm)
├── slidenotes-compiler/          # Native Pandoc + Skylighting compiler (internal typed IR -> static HTML + manifest)
├── slidenotes-runtime/           # Miso 1.15 Wasm browser app (DOM, Canvas, Magic Move, Presenter, Laser, Ink)
├── slidenotes-server/            # Native Warp + WebSockets dev & LAN presenter server
├── themes/                       # Built-in pure-CSS themes (default, chalkboard, minimal, slidev-compat)
├── skills/
│   └── slidenotes/               # Distributable authoring Agent Skill for Claude / ChatGPT / Antigravity
├── assets/                       # Project logos (logo.svg, logo-dark.svg, icon.svg)
├── examples/                     # Public reference decks
└── docs/
    └── DESIGN.md                 # This document
```

New packages in the monorepo can be scaffolded consistently with `cabal-scaffold` using `cabal-scaffold.yaml`.

### Shake Build Pipeline (`shake-slidenotes`)

Shake orchestrates both **repository development** and **deck builds**:

- `shake build-native` — builds native compiler, server, CLI, and runs `tasty` + `doctest`.
- `shake build-wasm` — runs `wasm32-wasi-cabal build slidenotes-runtime`, invokes `post-link.mjs` (GHC Wasm JSFFI glue generator), and optimizes `.wasm` with `wasm-opt -Oz` (when available).
- `shake build-deck <dir>` — incrementally compiles `slides.md` → prerendered `dist/index.html` (with inline `DeckManifest`), compiles custom `widgets/*.hs` to Wasm (only if present; otherwise copies the prebuilt generic `slidenotes.wasm`), and bundles CSS/themes/KaTeX/assets into `dist/`.
- `shake serve <dir>` — runs incremental Shake rebuilds on file change and notifies `slidenotes-server` over WebSocket for instant live reload.
- `shake check` — runs `tilia check`, `cabal-gild -m check`, `cabal check`, and all test suites.

---

## 8. Implementation Roadmap

### Milestone 0 — Repository & Design Foundation *(Complete)*
- [x] Initialize `README.md`, `AGENTS.md`, `docs/DESIGN.md`, and `slidenotes` SVG logos.
- [x] Bundle Haskell agent skills (`.agents/skills/` and `.claude/skills/`).
- [x] Convert repository to `cabal-scaffold` monorepo layout (`packages: */*.cabal`, `cabal-scaffold.yaml`, `hie.yaml`, `ci/scripts/cabal-check-packages.sh`).

### Milestone 1 — Core Types, Pandoc-to-HTML Compiler & Shake Skeleton *(Complete)*
- [x] Set up multi-project Cabal files (`cabal-common.project`, `cabal.project`, `cabal-wasm.project`, `cabal-shake.project`) and `shake-slidenotes`.
- [x] Implement `slidenotes-core` (`DeckManifest`, `DeckConfig`, `ShortcutMap`, `StepDirection`, `SyncMessage` protocol types, JSON codecs).
- [x] Implement `slidenotes-compiler` (Pandoc parser with `markdown_in_html_blocks`, 4-level cascading list policy, list-item attribute lifting, named slots, `#fragment` references & Shake-tracked `src=` includes, internal typed IR validation & click counting, `skylighting` CSS/HTML highlighter, `.sty`/YAML macro loader, YAML/TOML config loader, and static HTML + inline manifest codegen).
- [x] Add property-based tests (`falsify`: `slidenotes-core` JSON round-trip, click-range monotonicity, fence-aware slide splitting) and golden tests (`tasty-golden`) for Markdown → static HTML output.

### Milestone 2 — Miso Wasm Runtime & Core Presentation Engine *(Complete)*
- [x] Implement `slidenotes-runtime` with Miso 1.15 (native GHC HLS typechecking/tests + `wasm32-wasi-ghc-9.12` Wasm build + `post-link.mjs` + `wasm-opt -Oz`).
- [x] Hydrate prerendered slide `<template>`s & `DeckManifest`, integrate KaTeX JSFFI bridge (including `\click`, `\anim`, `\hl`, `\move`, `\mark` sub-expression macros), logical `1024×576` viewport scaling, multi-column (`.columns`/`two-cols`) & `.pin` absolute positioning, and custom keyboard shortcuts (fast repeat + `↑`/`↓` breadcrumb stack).
- [x] Implement slide transitions (`fade`, `swap`, `wipe-*`, `slide-*`, `push`, `zoom`, `magic-move`), per-item Keynote build animations, FLIP-based **Magic Move** transitions, and the TikZ-style SVG anchor overlay engine (`.connect`/`.arrow`/`.ring` with `.draw` path animation).
- [x] Ship `default`, `chalkboard`, and `slidev-compat` CSS themes (`themes/`) and bundle themes + Wasm runtime in `slidenotes build` and `shake-slidenotes`.

### Milestone 3 — Dunai FRP Layer, User Cabal Widget Libraries & Graphics Bridges *(Complete)*
- [x] Implement `slidenotes-frp` (`WidgetFrame` including measured `anchors :: Map Text Rect`, `stepProgress`/`stepLerp`/`stepValue`, forward-ease/backward-snap invariant, easing curves, `ThemePalette` binding, and pure `diagrams`-inspired vector `Scene` targeting both inline SVG and Canvas 2D ops).
- [x] Mount Dunai `MSF` widgets cleanly inside `slidenotes-runtime` with inline Markdown slots, indirect `#fragment` references, and measured anchor injection, verified on both native GHC and `wasm32-wasi`.
- [x] Implement `slidenotes init [--with-haskell]` and `slidenotes add-widgets` scaffolding a standard Cabal widget library (`slidenotes-widgets.cabal`, `cabal.project`, `hie.yaml`, `src/Widgets.hs`) with full HLS support.
- [x] Implement generic core reusable widgets (`Box`, `Callout`, `Agenda`, `DerivationTree`, `CodeTrace`, `StepTable`) in `slidenotes-frp` and showcase demo widgets (`EasingCurve`, `StepGraph`) in standalone `examples/showcase/`, verified with deterministic `MSF` stepping & `falsify` property tests.

### Milestone 4 — Presenter Mode, LAN Remote, Laser, Ink & PDF Export *(Complete)*
- [x] Implement `slidenotes-server` (Warp + WebSockets, live reload, LAN URL + terminal QR code, optional ink persistence).
- [x] Implement Presenter View (`/presenter`), LAN Remote (`/remote`), `BroadcastChannel` + WebSocket dual sync, virtual laser pointer, and per-slide vector ink overlay (ephemeral by default; pen, highlighter, eraser, undo, clear, optional persistence).
- [x] Implement `?print` print mode (`--with-clicks`, `--with-notes`, `window.__slidenotesReady`) and pure-Haskell headless Chrome/Chromium CDP PDF exporter (`slidenotes export-pdf`).

### Milestone 5 — Authoring Agent Skill, Showcase & Standalone Custom-Widget Deck *(Complete)*
- [x] Author and bundle the distributable **`slidenotes` Authoring Agent Skill** (`skills/slidenotes/SKILL.md` + DSL/animation/widget references) for Claude Code, ChatGPT/Codex, and Antigravity.
- [x] Support deck-local custom Wasm runtimes (`<deck>/_build/wasm/`) and `custom.css` in `slidenotes build`/`serve`/`export-pdf` and `slidenotes init --with-haskell`.
- [x] Build a public showcase deck (`examples/showcase/`) and a standalone custom-widget slide project (`examples/cdcl-sat-solvers/`) exercising interactive Haskell/Wasm Dunai widgets.
