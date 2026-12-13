---
description: 'Super-skill for developing, testing, and reviewing Haskell projects with cabal nix-style builds. Orchestrates the Haskell Language Server, Haddock, Hoogle, formatters, testing guidelines, and soundness review guidelines into one workflow instead of duplicating them. Use when: (1) writing/editing/refactoring Haskell (.hs/.lhs/.hsig/.cabal/package.yaml) code, (2) building or typechecking a cabal project, (3) fixing compiler or type errors, (4) renaming or looking up symbols, (5) adding or changing dependencies, (6) writing, organizing, or reviewing Haskell tests (property-based testing with falsify/QuickCheck, inspection/golden/doctest, deferred type-error tests), (7) reviewing Haskell code for soundness, auditing `unsafe*` / `.Internal` / `.Unsafe` usage, checking type-safety invariants or roles, or distinguishing library soundness bugs from user contract violations. Treats cabal.project as the source of truth, prefers the LSP before full builds, and local docs over remote. Trigger: "/haskell" or any Haskell development, testing, or soundness review task.'
metadata:
    github-path: haskell-skill/skills/haskell
    github-ref: refs/heads/main
    github-repo: https://github.com/konn/haskell-claude-marketplace
    github-tree-sha: d08d93b4e12bf6cb5f64179861c5c9501e251127
name: haskell
---
# Haskell Development Super-Skill

The entry point for Haskell development, testing, and code review. It **coordinates**
the companion Haskell tools and skills (LSP, Haddock, Hoogle, formatters) rather than
reimplementing them, and enforces Haskell testing and soundness guidelines when
implementing, testing, or auditing code.

## Ground rules
- **cabal nix-style builds only.** `cabal.project` (+ `cabal.project.local`) is the source of
  truth. Do not use stack or invoke `ghc` directly.
- **Package by package.** In a multi-package project, work on and build one package at a time
  (`cabal build <pkg>`), getting it green before moving on — not `cabal build all`.
- **Format before compiling.** Format changed source files with `/haskell-format` (fourmolu /
  ormolu / stylish-haskell) and changed `.cabal` / `cabal.project` files with
  `/haskell-cabal-gild` before building. Both also run automatically via their on-save hooks.
- **`(<>)` over `(++)`** for all concatenation, including lists and strings.
- After editing any `package.yaml`, run `hpack` to regenerate the `.cabal` file.

## Workflow
1. **Edit** the code (format first).
2. **Typecheck with the LSP before any full build.** With `haskell-lsp-plugin` installed, use
   the Haskell Language Server via the LSP tools for diagnostics, hover/types,
   go-to-definition, find-references, and rename. This is far faster than `cabal build` and is
   the default for quick feedback and refactors — reach for it *before* a full-scale build.
3. **Look up APIs** when you need a signature, instance, or implementation. Prefer local
   information over remote to avoid loading Haskell's public infrastructure:
   - `/haddock <pkg> [module]` — local Haddock docs and source for project dependencies (preferred).
   - `/hoogle:search` — search by name or type signature.
   - `/hoogle:remote` — remote Hoogle, only when local search is insufficient.
4. **Build** with cabal once the LSP is clean: `cabal build <pkg>`. Fix errors, then move to the
   next package.
5. **Test**: Run `cabal test <pkg>` (or `cabal run <pkg>:<test-suite>`). When adding,
   refactoring, or debugging tests, follow [Testing](#testing) below and read
   [`references/testing.md`](./references/testing.md).
6. **Completion gate — verify no contract violations or unsoundness.** Do **not** declare any
   Haskell coding task finished until the diff passes the **Completion gate** in
   [Soundness & safety](#soundness--safety) below (even when soundness was not explicitly
   asked for). A green build and passing tests do **not** suffice if the code sneaks in
   bottoms, self-loops, unlawful instances, or unjustified unsafe code.

## Adding / changing dependencies
- Edit `package.yaml` / `*.cabal` (or `cabal.project` for `source-repository-package`s), run
  `hpack` if the project uses hpack, reformat the cabal/project files with `/haskell-cabal-gild`
  (or let its on-save hook do it), then run `cabal build all` once so the build plan and local
  docs refresh.
- After dependencies change, `/haddock` will not resolve new packages locally until
  `cabal build all` has run (and `documentation: True` is set).

## Testing

Read [`references/testing.md`](./references/testing.md) before writing, reorganizing, or
reviewing Haskell tests. Core principles to always apply:

- **Match existing tooling, or confirm before introducing new tooling:** If the project
  already has tests, use libraries compatible and consistent with the existing test
  tooling. If none exists, ask the user's preference first; if they have none, propose
  **`tasty`** + **`falsify`** (or **`QuickCheck`**) and get their confirmation before
  using/adding them.
- **Property-based testing first (selective regressions):** A concise regression test for
  a bug's minimal reproducer is still valuable, but do not pile on many similar
  regression tests — first check whether a general property covers the behavior.
- **Test behavior, not brittle snapshots:** Do not add regression tests for every minor
  change (removed imports, routine type refactors, etc.) that merely pin the current
  implementation and explode test count.
- **Organize & name by scope:** Keep single-module API tests separated per module,
  multi-module integration tests in dedicated module(s) (using multi-step APIs like
  `tasty-hunit`'s `testCaseSteps` when supported), and optimization/performance checks in
  `inspection-testing`. Give tests names that accurately reflect what they test (concise
  equations/laws are fine for equational/order properties). Use framework auto-discovery
  (`tasty-discover`, etc.), `doctest` when doctest comments exist, and golden files
  instead of hardcoding large test data.
- **Deferred type-error tests (`-fdefer-type-errors`):** Isolate ill-typed snippets in a
  dedicated `-fdefer-type-errors` module and evaluate them deeply from a normal test
  module via `try`, asserting both `TypeError` and its expected message — **never** use
  `expectFailure` to test compile-time type errors.
- **GHC version differences:** Branch on a small `GHCVer` utility module covering only the
  package's `tested-with` major versions with lower/upper out-of-range sentinels (see
  [`references/testing.md`](./references/testing.md)).

## Soundness & safety

### Completion gate (required before declaring *any* Haskell task done)
Even during routine coding (when no explicit soundness review was requested), inspect your
changed Haskell code against every item below before finishing. If any item fails, fix it
first (or consult [`references/soundness.md`](./references/soundness.md) for edge cases):

- [ ] **No unintended infinite loops or self-`DerivingVia`:** No nullary self-recursion
  (`x = x`), unchanged-argument recursion (`f x = f x`), or `deriving C via T` on `T`
  itself.
- [ ] **No `undefined`, placeholder `error` stubs, or missing class members:** No
  `undefined` or non-error placeholder `error` calls (`error "TODO"`,
  `error "not implemented"`, etc.) used to satisfy the typechecker, and no omitted
  required typeclass methods or associated types lacking valid defaults.
- [ ] **No unlawful instances:** Every new or edited typeclass / type-family instance
  obeys its expected laws (judged up to safe-API observational equivalence or the
  class's documented law strength).
- [ ] **No unjustified unsafe / internal APIs or `IncoherentInstances`:** No calls to
  `unsafe*` functions, no imports of `.Unsafe` / `.Internal` modules or GHC internal
  `IO`/`ST`/`STM`/primop definitions (`GHC.Exts`, `GHC.Base`, `GHC.IO`, `GHC.ST`,
  `GHC.Prim`, etc.), and no `IncoherentInstances` / `INCOHERENT` unless genuinely
  necessary — every retained usage must carry an explicit `-- SAFETY: ...` rationale
  (and `IncoherentInstances` must not be used outside library implementation).
- [ ] **Library public-API invariants intact** *(when authoring or editing a library)*:
  Safe public modules do not leak internal constructors (`Type(..)` bypassing invariants),
  abstract types with instance-dependent invariants declare `type role ... nominal`, and
  any `unsafePerformIO` / FFI / `unsafeFreeze` usage satisfies the GHC safety checklist.

### Explicit soundness reviews & deeper rules
Read [`references/soundness.md`](./references/soundness.md) before performing any soundness
review, designing safe vs. `.Internal`/`.Unsafe` module boundaries, or writing/auditing
`unsafe*` primitives, GHC internal imports, `type role` annotations, or
`IncoherentInstances`.

- **Preserve safe-API soundness:** Combining only safe public modules under their
  documented contracts must never yield arbitrary coercion (`a -> b`), non-bottom `Void`,
  unintended non-termination, memory unsafety (SEGV), broken referential transparency, or
  violations of library-promised invariants (leak freedom, race freedom, etc.).
- **Separate library bugs from user contract violations:** Do not blame a library for
  unsoundness triggered by caller violations. Classify review findings into **Library
  Soundness Bug**, **User Contract Violation**, **Unjustified Unsafe Usage**, or
  **Ordinary Bug** per [`references/soundness.md`](./references/soundness.md).

## Companion tools
| Need | Use |
| --- | --- |
| Typecheck, types, definitions, references, rename | `haskell-lsp-plugin` (LSP tools) |
| Format `.hs`/`.lhs`/`.hsig` sources | `/haskell-format` |
| Format `.cabal` / `cabal.project` files | `/haskell-cabal-gild` |
| Docs / source of a dependency | `/haddock` |
| Find a function by name or type | `/hoogle:search`, then `/hoogle:remote` |
| Writing, organizing, or reviewing tests | [`references/testing.md`](./references/testing.md) |
| Soundness review, unsafe audits, API safety contracts | [`references/soundness.md`](./references/soundness.md) |
