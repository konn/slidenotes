# AGENTS.md — Coding Agent Guide for `slidenotes`

This repository develops **slidenotes**, a Haskell + WebAssembly interactive presentation tool inspired by Sli.dev, built around Pandoc-flavored Markdown, CSS, Canvas, Miso, Dunai FRP, `diagrams`/`Rasterific`, and Shake.

Read [`docs/DESIGN.md`](docs/DESIGN.md) before making architectural changes.

---

## 1. Bundled Haskell Agent Skills

This repository bundles the Haskell skill suite from `konn/haskell-claude-marketplace` under `.agents/skills/` (with symlinks in `.claude/skills/`):

| Skill | Path | When to use |
|---|---|---|
| `/haskell` | `.agents/skills/haskell/SKILL.md` | **Entry point for all Haskell coding, testing, and soundness reviews.** Also read `references/testing.md` and `references/soundness.md`. |
| `/haskell-format` | `.agents/skills/haskell-format/SKILL.md` | Generic Haskell formatter skill (note: **this repository overrides the formatter with `tilia`**, configured via `tilia.toml`). |
| `/haskell-cabal-gild` | `.agents/skills/haskell-cabal-gild/SKILL.md` | Formatting `.cabal` / `cabal.project*` files and refreshing `-- cabal-gild: discover` module lists. |
| `/haddock` | `.agents/skills/haddock/SKILL.md` | Inspecting local Haddock HTML docs and dependency source code before hitting Hackage. |

Always follow `/haskell`'s workflow and **Completion Gate** before declaring any Haskell task complete.

---

## 2. Architectural Guardrails

### Single Source of Truth (Miso + Dunai)
- **Miso (`1.15`) is the sole browser state manager** for slide navigation, click stepping, keyboard shortcuts, layout scaling, Magic Move FLIP transitions, presenter view, BroadcastChannel/WebSocket sync, laser pointer, and ink overlay.
- **Dunai (`MSF`) is strictly scoped to individual FRP/animation widgets** (`slidenotes-frp`), mounted inside isolated Miso `Component`s via `Miso.Canvas` + `Miso.Subscription.RAF`. **Never** introduce a second global state manager alongside Miso.
- Keep `slidenotes-core` and `slidenotes-frp` **pure and browser-independent** so they compile and test cleanly on native GHC without a browser or JSFFI runtime.

### Build-Time vs. Browser-Time Split
- **Build time (native GHC + Shake):** Parse Pandoc-flavored Markdown (`pandoc` with `markdown_in_html_blocks`), resolve clicks/list policies via a compiler-internal typed IR, highlight code (`skylighting`), parse `.sty`/YAML TeX macros, validate attributes/widget references, and emit **prerendered static HTML** (`<template>` slide/note fragments + thin inline `DeckManifest` JSON). Do **not** pull `pandoc`, `skylighting`, or a full Slide AST IR into the Wasm runtime.
- **Browser time (GHC Wasm + JSFFI):** Hydrate prerendered slide HTML & `DeckManifest`, render KaTeX, drive animations/Magic Move/FRP widgets, and coordinate live presentation features (presenter script, LAN remote, laser, ephemeral/persistent ink).
- Maintain native GHC / HLS compatibility for `slidenotes-runtime` and bundled example decks by preferring `ghc-wasm-compat` (`-fplugin=GHC.Wasm.FFI.Plugin` enabled under `if !arch(wasm32)` in `.cabal`); fall back to `#ifdef wasm32_HOST_ARCH` CPP only if `ghc-wasm-compat` cannot be used in a given environment.
- **Never assemble HTML or SVG via raw string concatenation** in Haskell modules: use `diagrams-lib` + `diagrams-svg` (or typed `svg-builder`) for SVG vector graphics and `lucid2` / `blaze-html` / Miso DOM combinators for HTML.

### Generic Core vs. Deck-Specific Demos & Examples
- Core libraries (`slidenotes-core`, `slidenotes-frp`, `slidenotes-compiler`, `slidenotes-runtime`, `slidenotes-server`, `slidenotes`) and built-in themes (`themes/`) MUST stay **strictly generic and domain-agnostic**.
- **Never** place talk-specific or domain-specific widgets, demo logic, or custom CSS (e.g., CDCL SAT solver demos, domain puzzles, or one-off visualizations) inside core library source trees (`slidenotes-frp/src/`, `slidenotes-runtime/src/`, `themes/base.css`, etc.).
- If a small package-coupled demo component must live inside a package, isolate it in a separate non-default Cabal component (e.g., an internal sublibrary or executable gated behind a `flag` with `default: False`, `manual: True`) so it is never built or exposed by default.
- Substantial demos and real presentation decks MUST live as **independent projects under `examples/<deck-name>/`** with their own `.cabal`, `cabal.project`, `cabal-wasm.project`, `hie.yaml`, `custom.css`, `src/`, `app/Main.hs` (invoking `startSlidenotesWith`), and `test/`—consuming `slidenotes-frp` and `slidenotes-runtime` exactly as an end user does.

### Dual Human-First & Agent-First Authoring Ergonomics
When designing DSL syntax, themes, built-in widgets, or example decks, optimize for **both**:
1. Humans writing Markdown from scratch and adding diagrams/widgets incrementally (by hand or via an agent).
2. Coding agents scaffolding/iterating on an entire deck while humans make direct fine-grained edits afterward.

Concretely:
- Prefer clean Pandoc-flavored Markdown (`:::`, `[...]{...}`, `{#id .class key=val}`) over raw HTML or XML.
- Keep CSS readable and driven by semantic custom properties (`--sn-*`) with Slidev compatibility adapters rather than opaque generated class soup.
- Keep user-authored custom Haskell widgets in a standard Cabal library (`slidenotes init --with-haskell`) with `ghc-wasm-compat` and `hie.yaml` so HLS/IDE tooling works cleanly for deck authors too.
- Keep custom Haskell widgets small, declarative, and cleanly separated from slide prose; support inline Markdown slots, indirect `#fragment` references, and Shake-tracked `src=` external files inside widgets.
- Preserve the **`StepCanvas` presentation invariant**: advancing clicks forward eases smoothly; stepping backward, jumping slides, or skipping clicks snaps immediately to the target state.
- Maintain the planned distributable authoring skill (`skills/slidenotes/SKILL.md`) in sync with the Pandoc DSL and widget APIs.

---

## 3. Build System, Formatting & Conventions

### Cabal Monorepo & Shake
- **Cabal nix-style builds only.** Never use `stack` or invoke bare `ghc`.
- **Monorepo layout (`cabal-scaffold`):** Packages live at top-level directories (`packages: */*.cabal` in `cabal.project`, configured via `cabal-scaffold.yaml` with `template: monorepo-single`). Scaffold new subpackages with `cabal-scaffold` so metadata, `source-repository` `subdir`, and `cabal-gild` pragmas stay uniform.
- Follow the `konn/humblr` multi-project layout as packages are added:
  - `cabal-common.project` — shared package constraints and flags.
  - `cabal.project` — native GHC 9.12.4 + HLS (`packages: */*.cabal`, source of truth for IDE & native tests).
  - `cabal-wasm.project` — `wasm32-wasi-ghc` / `wasm32-wasi-cabal` target.
  - `cabal-shake.project` — dedicated project file for `shake-slidenotes`.
- Build **package by package** (`cabal build -j5 <pkg>`) in monorepo mode, using LSP diagnostics before full builds.
- **Throttle GHC concurrency:** Cap `cabal build` / `cabal test` concurrency to roughly half the available CPU cores (e.g., `-j5` on a 10-core machine; never unbounded `-j`), and **never** run multiple `cabal` or `tilia` processes concurrently so GHC does not saturate CPU/RAM.
- Orchestrate cross-target builds, Wasm post-linking (`post-link.mjs`, `wasm-opt`), deck bundling, and checks through **Shake** (`shake-slidenotes`).
- Check all `.cabal` files across the monorepo with `bash ./ci/scripts/cabal-check-packages.sh`.

### Code Style & Formatting
- **Format before compiling:**
  - Haskell sources: **`tilia inplace`** (configured via `tilia.toml`: 2-space indent, leading commas, leading arrows, GHC2021; check mode: `tilia check`). *Note: This repository uses `tilia` instead of `fourmolu`.*
  - Cabal files: `cabal-gild --io <file>` (required whenever adding/removing modules so `-- cabal-gild: discover` lists stay in sync).
- **Record field naming & extensions:**
  - Do **not** prefix record fields with type abbreviations (e.g., avoid `dcTitle`, `smIndex`, `lpDepth`) to dodge name clashes.
  - Enable `OverloadedRecordDot`, `DuplicateRecordFields`, `DisambiguateRecordFields`, `NamedFieldPuns`, and `NoFieldSelectors` in `common defaults` across all packages, and use clean unprefixed field names (`title`, `index`, `depth`, `x`, `y`, etc.) accessed via dot notation (`cfg.title`) or `NamedFieldPuns`.
  - Prefer named record syntax (`Foo{field = val, ...}`) over positional constructor application whenever constructing record types (especially multi-field records or records with boolean/text fields).
  - When deep nested record updates or traversals are needed, use `lens` / `generic-lens` (or `optics-core`).
- Compiler flags (`defaults` common stanza): `-Wall -Wcompat -Widentities -Wincomplete-record-updates -Wincomplete-uni-patterns -Wmissing-export-lists -Wmissing-home-modules -Wpartial-fields -Wredundant-constraints -Wunused-packages`. Keep builds warning-clean.
- Use `(<>)` instead of `(++)` for all concatenation (including `String` and lists).
- Prefer explicit module export lists and avoid partial functions (`head`, `fromJust`, etc.).

---

## 4. Testing Guidelines

Follow `.agents/skills/haskell/references/testing.md`:

- **Existing test tooling:** `tasty` + `tasty-discover` (`test/`) and `doctest-parallel` (`doctest/`). Stay consistent with `tasty-*` packages; confirm with the user before introducing a new PBT library (prefer `falsify` or `QuickCheck` when adding property-based tests).
- **Property-based testing first:** Test algebraic laws and core invariants rather than brittle implementation snapshots:
  - `slidenotes-core`: JSON round-trip (`decode . encode == Right`), shortcut normalization, and sync protocol codecs.
  - `slidenotes-compiler`: Click-range monotonicity, 4-level incremental list policy tests, and Pandoc Markdown → prerendered HTML golden tests (stored as external files under `test/golden/`, never huge inline strings) + diagnostics tests.
  - `slidenotes-frp`: Deterministic `MSF` stepping tests verifying forward easing, backward/jump instant snap, and easing boundary values (`t = 0 -> 0`, `t = 1 -> 1`).
- **Deferred type-error tests:** Always isolate ill-typed snippets in a separate `-fdefer-type-errors` module and deeply evaluate them inside `try` from a normal test module (never `expectFailure`).

---

## 5. Soundness & Safety Completion Gate

Before marking **any** Haskell change complete, verify every item from `.agents/skills/haskell/references/soundness.md`:

- [ ] No `undefined`, placeholder `error "TODO"` / `error "not implemented"`, or omitted required class methods.
- [ ] No unintended self-loops (`x = x`, `f x = f x`) or self-referential `DerivingVia`.
- [ ] Every new/edited typeclass instance obeys its laws (up to safe-API observational equivalence).
- [ ] No unjustified `unsafe*` calls, `.Unsafe`/`.Internal` imports, GHC internal `IO`/`ST`/`STM`/primop imports, or `IncoherentInstances`. Every retained JSFFI / FFI / `unsafe*` boundary has a concrete `-- SAFETY: ...` comment.
- [ ] Safe public modules do not leak invariant-breaking constructors, and abstract types with instance-dependent or phantom invariants declare `type role ... nominal`.
