# Haskell Testing Guide

This guide defines how to design, organize, and maintain Haskell tests across cabal
projects — favoring behavioral specifications over brittle snapshots, isolating deferred
type-error checks cleanly, and handling GHC version differences gracefully.

---

## 1. Core Philosophy — Test Behavior, Not Implementation Snapshots

- **Prefer property-based testing (PBT) first — use regression tests selectively.**
  Regression tests are *not* bad in themselves: when fixing a reported bug with a
  minimal reproducer, adding a concise regression test for that minimal repro (kept
  reasonably small) is still valuable so the exact bug never recurs. What to avoid is
  piling on large numbers of similar, overlapping regression tests — before adding
  multiple example-based regression cases, ask whether a general property (algebraic
  laws, round-trip invariants, model equivalence, preservation of data-structure
  invariants, etc.) can cover the entire class of failures.
  - **Tooling & library choice:** Stay consistent with existing test tooling if the
    project already has tests (and prefer the user's preferred PBT library). When setting
    up tests from scratch with no existing tooling, ask the user's preference first; if
    they have none, propose **`tasty`** + **`falsify`** (or **`QuickCheck`**) and wait
    for explicit confirmation before adding them (see Section 4).
- **Do not write brittle tests that over-constrain the current state.** Good tests verify
  the *behavior and contracts* a module must uphold — they should not rigidly pin
  incidental details of the current implementation.
- **Avoid regression-test explosion.** Keep adding tests where they protect real
  behavioral contracts (including concise minimal-repro regressions), but do **not**
  reflexively add a regression test for every minor refactor (such as removing an unused
  import, renaming internal helpers, or adjusting a type signature) or duplicate dozens
  of near-identical regression cases. Doing so quickly causes the test suite to balloon
  into high-maintenance noise.

---

## 2. Test Organization & Categories

Structure test modules by what they verify:

| Kind of test | Where it lives / tool to use |
| --- | --- |
| **Single-module API tests** | Separate test module per library module (mirroring the source module layout, e.g. `Foo.Bar` → `Foo.BarSpec` / `Test.Foo.Bar`). |
| **Multi-module integration tests** | Dedicated integration test module(s) (e.g. `Test.Integration.*`), kept separate from single-module unit/property tests. For multi-step flows, use explicit step reporting when supported (see Section 4). |
| **Performance & optimization checks** | **Inspection testing** (`inspection-testing` / `tasty-inspection-testing`) to assert GHC Core properties (fusion, specialization, absence of allocations/dictionaries, inlining, etc.) rather than fragile timing benchmarks. |
| **Documentation examples** | **`doctest`** (or `cabal-docspec`, `doctest-parallel`, etc) whenever modules include doctest (`>>>`) examples. |
| **Large inputs / outputs** | **Golden testing** (`tasty-golden`, `hspec-golden`, etc.) backed by external files (see Section 4). |

---

## 3. Testing Expected Type Errors (`-fdefer-type-errors`)

Sometimes you genuinely need to verify a **negative compile-time property** — for example,
confirming that a safe public module does not export an internal data constructor or that
a `type role ... nominal` annotation blocks `Data.Coerce.coerce` (see
[`soundness.md`](./soundness.md) for safe API boundary invariants).

### Recommended Technique: Deferred Type Errors + Deep Evaluation

1. Write a case that should fail to typecheck — for instance, attempting
   `Data.Coerce.coerce` across an abstract type whose constructor must remain hidden —
   under `{-# OPTIONS_GHC -fdefer-type-errors #-}`.
2. Force the expression **deeply** at runtime (e.g. via `Control.Exception.evaluate` +
   `Control.DeepSeq.force` / `NFData`, or strict evaluation down to the offending thunk)
   so GHC's deferred type error triggers a runtime `Control.Exception.TypeError`.

### Mandatory Two-Module Split

**Never** enable `-fdefer-type-errors` on the test runner module itself. Doing so defers
accidental type errors inside your test assertions and harness code as well!

Always split deferred type-error tests into two modules:

1. **Ill-typed snippets module** (compiled *with* `{-# OPTIONS_GHC -fdefer-type-errors #-}`
   and optionally `-Wno-deferred-type-errors` to keep build logs clean): holds *only* the
   collection of expressions expected to fail typechecking.
2. **Test runner module** (compiled normally, *without* `-fdefer-type-errors`): imports
   those definitions, evaluates them deeply inside `try`, and asserts on the caught
   `TypeError`.

```haskell
-- test/Test/Foo/DeferredTypeErrors.hs
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

module Test.Foo.DeferredTypeErrors (badCoerce) where

import Data.Coerce (coerce)
import Foo (AbstractType) -- Safe public API; constructor must not be exposed

badCoerce :: Int -> AbstractType
badCoerce = coerce
```

```haskell
-- test/Test/Foo/TypeErrorSpec.hs  (NO -fdefer-type-errors here!)
module Test.Foo.TypeErrorSpec (spec_badCoerce) where

import Control.DeepSeq (NFData, force)
import Control.Exception (TypeError (..), evaluate, try)
import Data.List (isInfixOf)
import Test.Foo.DeferredTypeErrors (badCoerce)

assertTypeError :: (NFData a) => (String -> Bool) -> a -> IO ()
assertTypeError matchesMsg expr = do
  res <- try (evaluate (force expr))
  case res of
    Left (TypeError msg)
      | matchesMsg msg -> pure ()
      | otherwise -> fail ("Unexpected TypeError message: " <> msg)
    Right _ -> fail "Expected a deferred TypeError, but evaluation succeeded"

spec_badCoerce :: IO ()
spec_badCoerce =
  assertTypeError ("Couldn't match representation" `isInfixOf`) (badCoerce 42)
-- If `NFData` is unavailable for the target type, force the expression strictly
-- down to the deferred error site so laziness cannot hide the exception.
```

### Required Assertion Rules & Pitfalls

- **Verify the exception type *and* message, not just "some exception happened".** Catch
  `Control.Exception.TypeError` explicitly with `try` and assert that its message matches
  the expected type error (e.g. `"Couldn't match representation"`), rather than accepting
  any `SomeException` or arbitrary `TypeError`.
- **Never use `expectFailure` for type-error tests.** Test-framework combinators like
  `expectFailure` (e.g. `tasty-expected-failure`, QuickCheck's `expectFailure`) assert
  that *the test fails*, not that *typechecking fails* — an unrelated runtime bug or
  assertion error would spuriously make the test pass.
- **Understand the limitations of `-fdefer-type-errors`.** It is not a silver bullet:
  some compile-time errors cannot be deferred cleanly, and GHC laziness or dead-code
  elimination can drop an unevaluated offending expression so no exception is ever raised.
  Always force the expression deeply enough to reach the deferred error site, and confirm
  the test genuinely fails if you temporarily expose the forbidden constructor/instance.

---

## 4. Tooling Selection, Naming & Test Data Management

- **Stay consistent with existing test tooling.** If the repository already has a test
  suite, choose libraries and helpers that fit seamlessly with its existing framework and
  ecosystem (e.g. `tasty-*` packages for a `tasty` suite, `hspec-*` for an `hspec` suite,
  or the project's existing PBT library) rather than introducing competing frameworks.
- **Confirm before introducing new test tooling.** When no test suite exists yet (or when
  adding a new framework / PBT library), **ask the user for their preference first**. If
  they have no preference, propose **`tasty`** as the test framework and **`falsify`**
  for property-based testing (with **`QuickCheck`** as an alternative if appropriate), and
  **wait for the user's agreement before adding those dependencies or writing tests with
  them**.
- **Give tests accurate, meaningful names.** Name each test after what it actually verifies
  (and keep the name updated if the assertion changes). When testing equational or
  order-theoretic properties, using the equation or inequality directly as the test name
  is good practice as long as it stays concise (e.g. `"decode . encode == id"`,
  `"a <> (b <> c) == (a <> b) <> c"`, `"x <= y ==> f x <= f y"`).
- **Use multi-step test APIs for multi-step integration tests.** When an integration test
  runs through multiple sequential stages and the test library provides multi-step test
  support — such as `testCaseSteps` in `tasty-hunit` — use it to announce each step
  explicitly (`step "..."`) so failures immediately show which stage broke.
- **Use test auto-discovery when available.** If the project's test framework supports
  automatic discovery (e.g. `tasty-discover` for `tasty`, `hspec-discover` for `hspec`),
  use it so new test modules are picked up cleanly without maintaining error-prone manual
  lists.
- **Consider `doctest` when doctest comments exist.** If source modules already contain
  `>>>` doctest examples, wire up or run `doctest` so documentation stays executable and
  verified.
- **Use golden files for large test data.** Do **not** hardcode large fixtures, sample
  documents, or expected outputs inline in Haskell source files. When a golden testing
  framework is available (e.g. `tasty-golden`, `hspec-golden`), store them in external
  files under the test directory and compare against them.

---

## 5. Handling GHC Version Differences

Some test assertions legitimately vary across GHC major releases — most commonly:

- Compiler error message wording checked by `-fdefer-type-errors` tests.
- Core / optimization details checked by `inspection-testing`.

When version-dependent branching is needed, introduce a small shared test utility module
defining an ordered `GHCVer` type and a CPP-selected `ghcVer` constant:

- **Enumerate only the supported major versions** (top two digits of
  `__GLASGOW_HASKELL__`, e.g. `910`, `912`, `914`) listed in the package's `tested-with`
  stanza in `*.cabal` — do not list unrelated historical versions.
- **Bound the range with lower/upper sentinels instead of calling `error`.** Using
  `BelowMinGHC` and `AboveMaxGHC` (ordered with `deriving (Show, Eq, Ord)`) lets tests
  compare with `<` / `>=` cleanly and keeps the suite working when someone runs an older
  or newer GHC outside `tested-with`.

```haskell
{-# LANGUAGE CPP #-}

module Test.GHCVer
  ( GHCVer (..)
  , ghcVer
  ) where

-- Keep only the major versions from the package's `tested-with` field,
-- bounded by below-min / above-max sentinels for safe `Ord` comparisons.
data GHCVer
  = BelowMinGHC
  | GHC9_10
  | GHC9_12
  | GHC9_14
  | AboveMaxGHC
  deriving (Show, Eq, Ord, Enum, Bounded)

ghcVer :: GHCVer
#if __GLASGOW_HASKELL__ < 910
ghcVer = BelowMinGHC
#elif __GLASGOW_HASKELL__ < 912
ghcVer = GHC9_10
#elif __GLASGOW_HASKELL__ < 914
ghcVer = GHC9_12
#elif __GLASGOW_HASKELL__ == 914
ghcVer = GHC9_14
#else
ghcVer = AboveMaxGHC
#endif
```

Usage example:

```haskell
expectedCoerceErr :: String
expectedCoerceErr
  | ghcVer >= GHC9_12 = "..."
  | otherwise = "..."
```
