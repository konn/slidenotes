---
name: slidenotes
description: Author, structure, style, build, serve, and export interactive presentations with slidenotes (Pandoc-flavored Markdown, CSS, KaTeX, TikZ-style anchor connectors, Magic Move, and Dunai FRP Haskell/Wasm widgets). Use when creating or editing a slidenotes deck (slides.md, slidenotes.toml), adding animations, layouts, custom CSS themes, or Haskell/Wasm interactive widgets.
---

# `slidenotes` Authoring Skill

`slidenotes` is a Haskell + WebAssembly presentation compiler and browser engine inspired by Sli.dev. Decks are authored in clean **Pandoc-flavored Markdown** (no XML or JSX view boilerplate) and compiled at build time into prerendered static HTML + a thin JSON `DeckManifest` hydrated by a Miso 1.15 WebAssembly runtime.

---

## 1. Choosing a Project Mode

| Mode | When to use | Command |
|---|---|---|
| **Pure Markdown** | Standard slides, Keynote builds, Magic Move, KaTeX math, anchor arrows, built-in widgets, custom CSS | `slidenotes init my-talk` |
| **Markdown + Custom Haskell Widgets** | Interactive playgrounds, domain-specific diagrams, live simulations, custom Dunai FRP widgets | `slidenotes init my-talk --with-haskell` (or `slidenotes add-widgets` later) |

### Essential CLI Commands

```bash
slidenotes check slides.md                 # Static lint: slide count, clicks, macros, anchors, widgets
slidenotes build slides.md -o dist/        # Compile deck -> static HTML + CSS + Wasm bundle
slidenotes dev slides.md --port 3030       # Live dev mode: file watcher, instant CSS/HTML HMR, default GHCi Wasm (--no-ghci for -O0 Wasm)
slidenotes serve slides.md --port 3030     # LAN presenter server (+ /presenter + /remote; pass --watch for live reload)
slidenotes export-pdf slides.md -o out.pdf # Headless Chrome CDP PDF export (add --with-clicks for stepped PDF)
```

---

## 2. Authoring Principles (Human-First & Agent-First)

1. **Keep prose in idiomatic Pandoc Markdown.** Never emit raw HTML tables or div soup when fenced divs (`:::`), bracketed spans (`[...]{...}`), or standard Markdown tables work.
2. **Use semantic CSS custom properties (`--sn-*`)** instead of inline `style="..."` clutter so humans can restyle or switch themes (`default`, `chalkboard`, `slidev-compat`) cleanly.
3. **Prefer the 4-level cascading list policy** over repeating `{.click}` on every bullet:
   - Deck default in `slidenotes.toml` (`[deck.lists]`, `incremental = true`, `depth = 1`, `animation = "fade"`)
   - Per-slide YAML frontmatter (`incremental: false`, `incremental-depth: 2`, `list-animation: drop`)
   - Per-list fence (`::: {.incremental}` or `::: {.all-at-once}`)
   - Per-item override (`- [Always visible]{.always}` or `- Item []{.pop}`)
4. **Respect the `StepCanvas` presentation invariant:** forward clicks ease smoothly; backward steps and slide jumps snap instantaneously.
5. **Keep custom Haskell widgets isolated** in `widgets/src/` with pure logic testable on native GHC via `runWidgetFrames`.

---

## 3. Quick Syntax Cheatsheet

### Slide Boundaries, Transitions & Speaker Notes

```markdown
---
title: My Talk
theme: default
---

# Title Slide

---
transition: wipe-left
incremental: true
incremental-depth: 1
---

## Slide Title

- First point (appears on click 1)
- Second point (appears on click 2) []{.drop}

::: notes
Speaker script rendered in `/presenter` and `/remote` (supports Markdown & KaTeX).
:::
```

### Clicks, Animations & Magic Move

- Reveal at click `k` or range: `[text]{click=2}`, `::: {.click click=2..4 anim=pop}`, `{click=3 anim=drop dur=0.5s delay=0.1s}`
- Build animations (`anim=`): `fade`, `pop`, `drop`, `scale`, `wipe-right`, `wipe-left`, `wipe-down`, `wipe-up`, `draw` (for SVG connectors/rings)
- Magic Move across slides: give matching elements the same `move="id"` on consecutive slides (e.g., `::: {#eq1 move="formula"}` or `\move{formula}{...}` in KaTeX)
- Stepped code line highlights:
  ````markdown
  ```haskell {hl="1|2-4|5"}
  ...
  ```
  ````

### KaTeX Sub-Expression Macros (Built-In)

| Macro | Effect |
|---|---|
| `\click{2}{x + y}` | Reveal sub-expression at click 2 |
| `\anim{pop}{2}{x + y}` | Reveal at click 2 with `pop` animation |
| `\hl{3}{accent}{x}` | Highlight sub-expression at click 3 |
| `\move{id}{expr}` | Magic Move FLIP target across slides |
| `\mark{id}{expr}` | Anchor point targetable by `.connect` / `.ring` |

### Layouts & TikZ-Style Anchor Overlays

```markdown
:::: {.columns ratio="1.2:1" gap="24px"}
::: {.column}
Left column with an anchored span [premise]{#prem}.
:::
::: {.column}
Right column with [conclusion]{#conc}.
:::
::::

::: {.pin x="72%" y="18%" anchor="top-right" rotate="-2"}
Floating callout badge
:::

::: {.connect from="prem" to="conc" bend="20" arrow="end" color="accent" click=2 anim=draw}
implies
:::

::: {.ring target="conc" shape="ellipse" color="red" click=3 anim=draw}
:::
```

### Built-In & Custom Widgets

Mount any widget via `::: {.widget name="<WidgetName>" ...}`:

- Built-in widgets: `Box`, `Callout`, `Agenda`, `DerivationTree`, `CodeTrace`, `StepTable`, `EasingCurve`, `StepGraph`
- Custom interactive Haskell/Wasm widgets: create a deck-local Cabal library (`slidenotes init --with-haskell` or `slidenotes add-widgets`), register your widgets with `startSlidenotesWith`, and compile your deck's Wasm runtime.
- **Recommended graphics & HTML authoring style for custom widgets:**
  - **Declarative Graphics (`diagrams` + FRP):** A signature strength of `slidenotes` is combining **`diagrams` (`diagrams-lib` + `diagrams-svg`)** with **Dunai FRP** (`StepCanvas`, `WidgetEvent`) to build composable, animated, interactive vector diagrams that compile straight to Wasm.
  - **HTML Composition:** Widgets simply return `Text`, so any HTML/SVG generation approach (including small handwritten snippets) works. For maintainable decks, prefer keeping prose and math in **Pandoc Markdown slots** (`::: {.slot}`, `#fragment`, `src=`) compiled by `slidenotes`, and composing interactive widget UI with an established HTML combinator library such as **`lucid2`** or **`blaze-html`**.
- Indirect content slots: inline `::: {.slot name="..."}`, `#fragment` references (`::: {.fragment #note}` + `body="#note"`), or external files (`src="snippet.hs"`).

---

## 4. Detailed References

- Full DSL, config (`slidenotes.toml`), macro loading (`.sty` / YAML), shortcuts, and theme CSS variables: read [`references/dsl-reference.md`](references/dsl-reference.md).
- Custom Haskell Dunai FRP widgets, `WidgetEvent` interactivity, `Scene` vector graphics, and native testing: read [`references/widgets-and-frp.md`](references/widgets-and-frp.md).
