<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="./assets/logo-dark.svg" />
    <source media="(prefers-color-scheme: light)" srcset="./assets/logo.svg" />
    <img src="./assets/logo.svg" alt="slidenotes" width="330" />
  </picture>
</p>

<p align="center">
  <strong>Interactive browser presentations written in Pandoc-flavored Markdown, CSS, Canvas, and Haskell (FRP + Wasm).</strong><br/>
  <em>slide notes</em> + <em>denotes</em> (denotational semantics) — a Haskell counterpart to <a href="https://sli.dev">Sli.dev</a>.
</p>

---

## Why slidenotes?

Modern slide tools often pull authors in two opposing directions:

- **Plain Markdown tools** are pleasant to edit, but hit a wall when you need Keynote-style build animations, Magic Move transitions, stepped proof trees, or reactive Canvas diagrams.
- **Component/XML-heavy tools** can render anything, but quickly bury slide text under raw HTML, framework directives, and separate view templates—making simple human edits painful even when an AI agent helped write the deck.

**slidenotes** is designed for **both human-first and agent-first authoring**:

- **Clean Pandoc-flavored Markdown, zero XML:** Write ordinary slides, click reveals, Keynote-like builds (`pop`, `wipe-right`, `drop`, `after`), Magic Move anchors, math, and syntax-highlighted code with concise Pandoc divs, spans, and attributes (`:::`, `[...]{...}`, `{#id .class key=val}`).
- **Progressive power (Pure Markdown → Haskell FRP + Wasm):**
  - *Pure Markdown mode* works with a prebuilt generic WebAssembly runtime—no GHC needed for standard decks.
  - *Haskell mode* lets you build custom interactive widgets and procedural graphics with **`dunai` FRP**, **`diagrams`**, and **`Rasterific`**, compiled to WebAssembly via the **GHC Wasm backend** and **Miso**.
- **Built for real technical talks:** KaTeX with reusable `.sty`/YAML macros, Pandoc `skylighting` code highlighting (with Pygments/KDE `.theme` support and stepped line highlights), themeable CSS variables (with a Sli.dev theme compatibility layer), customizable TOML/YAML shortcuts, LAN presenter remote, virtual laser pointer, and in-place freehand ink annotations.
- **Standalone distribution:** Export self-contained HTML/CSS/JS/Wasm decks ready for GitHub Pages, Cloudflare Pages, or any static file server—preserving interactive widgets in Chrome and Safari.

---

## A Taste of slidenotes

### 1. Pandoc-Flavored Markdown (No XML or Vue Boilerplate)

````markdown
---
title: "Welcome to slidenotes"
theme: default
transition: fade
layout: cover
---

# Welcome to slidenotes {#hero move="main-title"}

[Markdown, CSS, Canvas, and Haskell FRP in the browser]{.subtitle}

---
transition: magic-move
---

# Welcome to slidenotes {#hero move="main-title"}

::: {.lead .wipe-right click=1}
Write clean **Pandoc-flavored Markdown** — animate with **Keynote-style builds** and **Haskell FRP**.
:::

::: {.clicks depth=2}
- Zero XML view files: clicks, animations, and Magic Move live right in Markdown attributes
  - Built-in effects: `.fade`, `.pop`, `.drop`, `.wipe-right`, `.scale`, and `move="..."`
- [Drop into Haskell + `dunai` + `diagrams` whenever you want interactive Canvas graphics]{.arrow}
:::

[Tip: press `p` for Presenter View, `l` for laser, `d` for ink]{.callout .pop click=4 after=0.3s}

```haskell {.numberLines hl="all|2|3"}
stepProgress :: Easing -> Duration -> MSF m WidgetFrame Double
stepProgress ease dur = -- smoothly eases forward on click advance,
                        -- snaps instantly when stepping back or jumping
```

::: {.widget name="EasingCurve" steps=3 duration=600}
[$\text{ease}(t) = 1 - (1 - t)^3$]{style="top: 12px; right: 16px"}
:::

::: notes
Highlight how the title glides smoothly via Magic Move, then step through the bullets and live easing widget.
:::
````

### 2. Optional Haskell FRP / Canvas / `diagrams` Widgets

When a slide needs continuous-time animation, stepped Canvas interpolation, or interactive simulations, write a pure `dunai` (`MSF`) widget in Haskell and reference it by name from Markdown:

```haskell
-- Smoothly eases forward on click advance, snaps instantly on step-back or jump,
-- and reacts automatically to CSS theme variables (--sn-*).
easingCurveWidget :: StepDiagram
easingCurveWidget =
  stepCanvas $ proc frame -> do
    progress <- stepProgress easeOutCubic 0.6 -< frame
    palette  <- themePalette                -< ()
    returnA -< renderEasingCurve palette progress
```

---

## Core Features

| Area | Capabilities |
|---|---|
| **Authoring** | Pandoc-flavored Markdown (fenced divs, bracketed spans, attributes), speaker notes (`::: notes` or `<!-- ... -->`), scoped slide CSS, inline Markdown slots, `#fragment` references & Shake-tracked `src=` file includes |
| **Animations** | Slide transitions (`fade`, `swap`, `wipe-*`, `slide-*`, `push`, `zoom`, `magic-move`), per-item & out-of-order Keynote builds (`pop`, `drop`, `wipe-*`, `scale`, `draw`, `after`), FLIP **Magic Move** (DOM, code diffs & math terms) |
| **Math & Code** | KaTeX with `.sty` / YAML / TOML macros and animated sub-expressions (`\click`, `\anim`, `\hl`, `\move`); Pandoc **`skylighting`** highlighting (`pygments`, `kate`, `breezeDark`, KDE `.theme` JSON, custom `.xml` syntaxes, stepped line highlights) |
| **FRP & Graphics** | Single-runtime **Miso (1.15)** Wasm app hosting isolated **`dunai` FRP** widgets via `Miso.Canvas` + `Miso.Subscription.RAF`, **`diagrams`** / **`Rasterific`** bridges, and Cabal-based user widget libraries with full HLS/IDE support |
| **Agent-Ready** | Designed for both human-first and agent-first authoring, with a planned distributable **`slidenotes` Authoring Agent Skill** (`skills/slidenotes/`) for Claude, ChatGPT/Codex, and Antigravity |
| **Config & Themes** | TOML / YAML configuration for presenter display, transitions, and keyboard shortcuts (fast repeat, `↑`/`↓` peek-and-return stack); pure-CSS `--sn-*` themes with a **Sli.dev** CSS/layout compatibility layer |
| **Live Dev & Delivery** | Real-time `slidenotes dev` file watcher with zero-reload CSS/HTML HMR, floating error overlay, default **`GHCI_BROWSER=1`** live Haskell widget hot-swap (`--no-ghci` for fast `-O0` Wasm), presenter view (`/presenter`), LAN remote over WebSocket (`slidenotes serve`), laser pointer, ink overlay, and headless Chrome CDP **PDF export** |
| **Build Pipeline** | Incremental **Shake** build system (`shake-slidenotes`) with multi-project Cabal files (`cabal.project`, `cabal-wasm.project`, `cabal-shake.project`) and `ghc-wasm-compat` for native HLS support |

---

## Architecture & Documentation

- **[`docs/DESIGN.md`](docs/DESIGN.md)** — Full architectural design, Miso + Dunai single-source-of-truth rationale, Pandoc Markdown DSL specification, theming, presenter protocol, Shake/Wasm pipeline, and milestones.
- **[`AGENTS.md`](AGENTS.md)** — Contributor and coding-agent guidelines, bundled Haskell skills, formatting (`tilia`, `cabal-gild`), testing, and soundness gates.
- **[`skills/slidenotes/SKILL.md`](skills/slidenotes/SKILL.md)** — Distributable Authoring Agent Skill for Claude Code, ChatGPT/Codex, and Antigravity.
- **[`examples/showcase/`](examples/showcase/)** — Pure-Markdown showcase deck exercising layouts, KaTeX macros, anchor connectors, stepped code highlights, and built-in Dunai FRP widgets.
- **[`examples/cdcl-sat-solvers/`](examples/cdcl-sat-solvers/)** — Standalone custom-widget slide project (independent `.cabal` package + custom Wasm runtime + native unit tests) recreating a full Japanese CDCL SAT solver lecture with three interactive Haskell/Wasm demos.

---

## Project Status

All core milestones (**Milestone 0 through Milestone 5**) are implemented:

1. **M1 — Core Types, Pandoc-to-HTML Compiler & Shake Skeleton *(Complete)*:** Multi-package Cabal + Shake setup, `slidenotes-core`, and `slidenotes-compiler` (Pandoc + `skylighting` + `.sty`/YAML macros + TOML/YAML config + 4-level cascading list policy → prerendered static HTML).
2. **M2 — Miso Wasm Runtime & Core Engine *(Complete)*:** `slidenotes-runtime` (Miso 1.15 on native GHC & `wasm32-wasi`), KaTeX bridge, Keynote builds, FLIP Magic Move, TikZ-style SVG anchor overlays, customizable shortcuts, built-in & Slidev-compatible themes.
3. **M3 — Dunai FRP, Cabal Widget Libraries & Graphics Bridges *(Complete)*:** `slidenotes-frp` (`StepCanvas`, easing curves, `Scene`, `WidgetEvent` interactive routing, `statefulWidget`), `slidenotes init --with-haskell` / `slidenotes add-widgets`, and built-in pedagogical widgets.
4. **M4 — Live Presenter, Remote & PDF Export *(Complete)*:** `slidenotes-server` (Warp + WebSockets), Presenter View (`/presenter`), LAN Remote (`/remote`), `BroadcastChannel` + WebSocket sync, virtual laser pointer, vector ink overlay, and `?print` / `slidenotes export-pdf` (zero-Node headless Chrome CDP).
5. **M5 — Authoring Agent Skill, Showcase & Standalone Custom-Widget Deck *(Complete)*:** Distributable `skills/slidenotes/` Agent Skill, `examples/showcase/`, and standalone `examples/cdcl-sat-solvers/` interactive CDCL deck project.

---

## Quick Start & Development

Prerequisites:

- **GHC 9.12.4** and **Cabal 3.14+** (see `cabal.project.freeze`)
- **GHC WebAssembly backend** (`wasm32-wasi-ghc` / `wasm32-wasi-cabal`, for Wasm runtime builds)
- **`tilia`** (Haskell source formatting, configured via `tilia.toml`)
- **`cabal-gild`** (`.cabal` and `cabal.project` formatting and module discovery)

```sh
# Format before building
tilia inplace

# Run native test suites across the monorepo
cabal test -j5 all

# Build the generic Wasm browser runtime via Shake
cabal run -j5 shake-slidenotes -- build-wasm

# Build, check, serve, or export a deck
cabal run -j5 slidenotes -- build examples/showcase/slides.md -o _build/showcase-dist
cabal run -j5 slidenotes -- serve examples/showcase/slides.md --port 3030
cabal run -j5 slidenotes -- export-pdf examples/showcase/slides.md -o showcase.pdf
```

---

## License

BSD-3-Clause © 2026 Hiromi ISHII. See [`LICENSE`](LICENSE) for details.
