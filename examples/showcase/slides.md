---
title: "slidenotes Showcase"
layout: cover
---

![slidenotes](assets/logo.svg){.hero-logo .hero-logo-light}
![slidenotes](assets/logo-dark.svg){.hero-logo .hero-logo-dark}

**Markdown-first, FRP-extensible interactive presentations**
powered by **Pandoc**, **Miso 1.15**, **Dunai**, and **GHC WebAssembly**.

::: {.pin x="72%" y="83%" anchor="center"}
::: {.widget name="Callout" tail="left"}
Press `→` / `Space` to step, `f` for fullscreen, `o` for overview, `s` for presenter, `l` for laser, `p` for pen!
:::
:::

::: notes
Welcome to the slidenotes showcase deck. Every feature on these slides is compiled from plain Pandoc-flavored Markdown into static HTML + a Miso WebAssembly runtime.
:::

---
transition: wipe-left
incremental: true
incremental-depth: 1
---

## Why slidenotes?

- **Pure Pandoc Markdown** for prose, lists, tables, code, and KaTeX — no XML or JSX boilerplate.
- **4-Level Cascading List Policy**: configure incremental bullets per deck, per slide, per fence, or per item. []{.drop}
- **Keynote-grade Motion**: Magic Move FLIP transitions, stepped code highlights, and TikZ-style anchor overlays. []{.pop}
- **Dunai FRP Widgets in Wasm**: interactive Haskell diagrams & playgrounds compiled straight to the browser. []{.scale}

::: notes
Notice how this slide sets `incremental: true` in its slide frontmatter so every bullet steps automatically without repeating `{.click}`.
:::

---
transition: magic-move
---

## Spatial Layout & TikZ-Style Anchor Overlays

:::: {.columns ratio="1:1" gap="28px"}
::: {.column}
::: {#build-box .widget name="Box" color="blue" label="Build Time (Native GHC)"}
Pandoc Markdown + Skylighting + `.sty` macros compile into
[prerendered HTML `<template>`s]{#build-out} and a thin JSON `DeckManifest`.
:::
:::
::: {.column}
::: {#wasm-box .widget name="Box" color="green" label="Browser Time (GHC Wasm)"}
[Miso 1.15 + Dunai FRP]{#wasm-rt} hydrate slides, scale the logical canvas,
and drive animations & interactive widgets at 60 fps.
:::
:::
::::

::: {.connect from="build-box:bottom" to="wasm-box:bottom" bend="28" arrow="end" color="accent" click=1 anim=draw}
zero Markdown parser in Wasm
:::

::: {.ring target="wasm-rt" shape="rounded" color="green" click=2 anim=draw}
:::

---
transition: fade
---

## KaTeX Sub-Expression Animations & Inference Rules

$$\sem{\mark{expr}{e_1 + e_2}}\,\rho = \click{1}{\sem{e_1}\,\rho + \sem{e_2}\,\rho} \quad \hl{2}{\in \Nat}$$

::: {#deriv-rule .widget name="DerivationTree" premises="e_1 \Eval v_1 | e_2 \Eval v_2" conclusion="e_1 + e_2 \Eval v_1 + v_2" rule="(E-Add)" click=3 anim=pop}
:::

::: {.connect from="expr:bottom" to="deriv-rule:top" bend="-18" arrow="end" color="purple" click=3 anim=draw}
evaluated by
:::

---
transition: swap
clicks: 3
---

## Stepped Code Highlighting & FRP Animations

:::: {.columns ratio="1.3:1" gap="24px"}
::: {.column}
```haskell {hl="1-2|4-6|8-9"}
-- Pure Dunai StepCanvas widget
progressMSF :: WidgetMSF Double
progressMSF =
  stepProgress 1 0.45 easeOutCubic
    -- Forward click: smooth easing
    -- Backward / jump: instant snap

render :: Double -> Text
render t = renderSvg (circle (lerp 16 48 t))
```
:::
::: {.column}
::: {.widget name="EasingCurve" easing="easeOutCubic" steps=3}
:::
:::
::::

::: notes
Forward clicks step through highlighted code lines and ease the Dunai FRP EasingCurve widget smoothly; stepping backward snaps immediately.
:::

---
transition: fade
clicks: 2
---

## Stepped Graph Morphing in Pure Dunai FRP

Deck-local custom Dunai FRP widgets like `StepGraph` (in `examples/showcase/src/Showcase/Widgets.hs`) share the same pure `WidgetMSF` interface and `StepCanvas` invariant:

::: {.widget name="StepGraph" steps=2}
:::

::: notes
For deck-specific interactive playgrounds (freehand drawing, custom simulations, domain visualizations), scaffold a standalone Cabal widget project via `slidenotes init --with-haskell` or see `examples/cdcl-sat-solvers/`.
:::
