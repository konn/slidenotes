# Haskell Soundness & Safety Review Guide

This guide defines how to design sound Haskell libraries, write safe Haskell code (serving
as a **pre-completion contract-violation gate** for everyday Haskell development), and
review existing code for soundness issues — especially how to distinguish **library
soundness bugs** from **user contract violations**.

---

## 1. The Safe vs. Unsafe Trust Boundary

Haskell libraries generally separate their module surface into two tiers:

- **Safe public API modules** — regular exposed modules intended for general callers.
- **Unsafe / internal modules** — modules named `*.Internal`, `*.Unsafe`, explicitly
  marked as unsafe/internal, or GHC internal modules (`GHC.Exts`, `GHC.Base`, `GHC.IO`,
  `GHC.ST`, `GHC.Conc.*`, `GHC.Prim`, etc.) when used to access internal representations
  of `IO`, `ST`, `STM`, etc. (`IO(..)`, `ST(..)`, `STM(..)`) or raw primops. These are
  intended for library authors, low-level extensions, or callers willing to manually
  discharge safety proof obligations.

**Core soundness property:** Combining *only* types and functions from safe public API
modules — while respecting their documented preconditions and contracts — must never
lead to unsoundness.

### Roles Are Reversible

"Library provider" and "user" are relative roles that flip at every dependency boundary:

- **As a library provider**, you must guarantee that callers who stick to your safe API
  and obey your preconditions and laws cannot trigger unsoundness.
- **As a user of another library** (including inside your own library's implementation),
  you are bound by that dependency's contracts. Do not invoke unsafe or unsound
  operations unless truly necessary and backed by a verifiable safety argument.
- **Pragmatism:** Writing type-safe *and* efficient Haskell libraries sometimes requires
  defining or calling `unsafe*` primitives. This is acceptable only when necessary and
  only when accompanied by a clear, auditable justification of why the implementation
  remains safe.

---

## 2. What Counts as Unsoundness

An API or program is **unsound** when safe API calls alone (with valid, non-bottom user
inputs that satisfy documented contracts) can violate either an **absolute criterion** or
a **library-specific safety guarantee**.

### Absolute Criteria

1. **Arbitrary coercion / uninhabited-type inhabitation**
   - Constructing a non-bottom coercion function `a -> b` for arbitrary types `a` and `b`.
   - Constructing a non-bottom inhabitant of `Void` (or a forged type-equality witness
     such as `Int :~: Bool` reducing to `Refl`) using only safe APIs.
   - *(Note: Trivial bottoms such as `undefined :: Void` or `const undefined :: a -> b`
     exist in any non-total language and do not by themselves indicate a library bug;
     soundness is violated when safe APIs allow constructing a non-bottom value or
     coercion.)*
2. **Non-termination where termination is guaranteed**
   - A safe operation whose specification or API contract assumes termination diverges.
3. **Memory unsafety and runtime crashes**
   - Segmentation faults (SEGV), out-of-bounds memory reads/writes, use-after-free, or
     other undefined runtime behavior.
   - Deadlocks can also be severe runtime failures, though unless a library explicitly
     promises deadlock-freedom they are generally triaged as **Ordinary Bugs** rather
     than soundness bugs.
4. **Violation of referential transparency**
   - A pure expression constructed from safe APIs does not consistently evaluate to the
     same value across evaluations — in particular, observable non-determinism in pure
     code.

### Library-Specific Safety Guarantees

Beyond the absolute criteria, a library may explicitly promise stronger safety properties,
such as:

- **Resource leak freedom** (e.g. region-based or bracketed handle management)
- **Data-race freedom**
- **Deadlock freedom**
- **Data-structure or domain invariants** (e.g. balanced/ordered `Set`/`Map`, valid UTF-8
  in `Text`, strictly positive numbers, verified protocol states)

Breaking a guarantee that a library explicitly promises through its safe API is a
**Library Soundness Bug**.

---

## 3. User Contract Violations (Not Library Soundness Bugs)

Because Haskell permits bottoms (`undefined`, non-termination) and arbitrary user-defined
instances, a caller can break type safety or invariants even when calling only safe APIs.
When unsoundness occurs solely due to the following caller actions, it is a **User
Contract Violation**, not a flaw in the library being called:

1. **Unintended infinite recursion / self-loops**
   - Writing a nullary recursive value (`x = x`) or a function that recurses on itself
     with unchanged arguments (`f x = f x`) in a context where divergence is not intended.
   - **`DerivingVia` self-reference:** Deriving an instance for type `T` `via T` itself
     (e.g. `deriving C via T` on `T`). This silently generates an infinite self-call loop
     that fakes an implementation and must be rejected.
2. **Stubbing / forging witnesses with `undefined` or placeholder `error` (bottom)**
   - Supplying `undefined` — or calling `error` (e.g. `error "TODO"`,
     `error "not implemented"`) to fill in a placeholder where no genuine error condition
     exists — where a real implementation or witness is required, thereby forging
     evidence.
   - **Passing `undefined` (or placeholder `error`) into safe APIs:** Passing `undefined`
     or a bottom stub to a safe function is the caller's fault; even if it results in a
     SEGV or broken invariant, the library is not obligated to defend against bottom
     arguments. *(Optional hardening: if a library author explicitly wants to guard
     against forged tokens/witnesses created with `undefined` / `error`, forcing the
     witness to WHNF via strict pattern matching or `seq` can be an effective defensive
     measure.)*
   - **Omitting required class methods or associated types:** Leaving out a typeclass
     method or associated type declaration that lacks a valid default implementation is
     equivalent to supplying `undefined` (GHC fills in bottom) and counts as a user
     contract violation. Omitting methods that are legitimately derived from defaults
     (satisfying `MINIMAL`) is fine.
3. **Calling `unsafe*` functions or importing `.Unsafe` / `.Internal` / GHC internal definitions**
   - Calling `unsafePerformIO`, `unsafeIOToST`, `unsafeCoerce`, `unsafeFreeze`,
     `unsafeThaw`, `unsafeDupablePerformIO`, or any `unsafe`-prefixed function — or
     importing `.Unsafe` / `.Internal` modules or GHC internal modules (`GHC.Exts`,
     `GHC.Base`, `GHC.IO`, `GHC.ST`, `GHC.Conc.*`, `GHC.Prim`, etc.) to access internal
     definitions of `IO`, `ST`, `STM`, or raw primops — shifts the proof obligation onto
     the caller. If the usage is not actually sound, the fault lies with the caller.
4. **Violating typeclass or type-family laws**
   - Writing instances that deliberately or carelessly break the axioms expected by a
     class or type family — even without `undefined` or infinite recursion. Examples:
     - A `Monoid` / `Semigroup` instance that violates associativity or identity.
     - An `Ord` instance that is not a consistent total order.
     - A `Generic` instance where `from` and `to` do not form an isomorphism.
   - **Practical & observational standards for laws:**
     - *Do not be overly rigid on standard approximations:* Numeric types such as
       floating-point numbers do not satisfy exact algebraic associativity due to rounding
       error, yet are legitimately treated as `Monoid`-like / algebraic instances when
       they satisfy the laws in an appropriate practical sense. Conversely, when exact
       corner cases *do* affect soundness, the class/library must explicitly document how
       strictly the laws are required.
     - *Observational equivalence via the safe API:* Equality and isomorphism are judged
       only through operations observable via the safe API. For instance, two binary
       search trees with different internal balancing that are indistinguishable under
       `fromList`, `toList`, `insert`, `delete`, `lookup`, etc. are considered equal. If a
       class or library explicitly documents a stricter notion of equality (e.g.
       structural equality), that specification takes precedence.
5. **Improper use of incoherent instances (`-XIncoherentInstances` / `{-# INCOHERENT #-}`)**
   - Do **not** use `IncoherentInstances` / `INCOHERENT` outside library implementation.
   - Even inside library implementation, only use them when genuinely unavoidable and with
     great care: breaking typeclass coherence allows instance selection — and thus
     runtime behavior — to vary depending on type specialization at call sites.
   - *(Orphan instances: when packages strictly follow the PVP, orphan-instance clashes
     can be closed off through versioning, so orphan instances are generally not a primary
     soundness focus unless they actively break coherence in the codebase under review.)*

---

## 4. GHC & Haskell Soundness Checklists

Use these concrete checklists when implementing a library or auditing existing code.

### A. Role Annotations, `Coercible`, and Deriving

- [ ] **Check `type role` on every abstract type with an instance-dependent invariant**
  (e.g. `Set a`, `Map k v`, `HashMap k v`, sorted vectors, indexed witnesses):
  - If a parameter's invariant depends on a typeclass instance (`Ord`, `Eq`, `Hashable`,
    `Storable`, etc.), its role **must** be `nominal`.
  - Leaving it `representational` lets callers use **safe** `Data.Coerce.coerce` or
    `GeneralizedNewtypeDeriving` to swap e.g. `Set (Down a)` into `Set a` with a
    different `Ord` instance, corrupting internal invariants — a **Library Soundness
    Bug**.
- [ ] **Check `phantom` roles on tagged / witness types:** If a phantom type parameter
  encodes a capability, unit, region, or proof (e.g. `Tagged Verified ByteString`),
  ensure `type role ... nominal` so safe `coerce` cannot forge the tag.
- [ ] **Check `DerivingVia` clauses:** Reject any self-referential `deriving C via T` on
  `T` (or cyclic `via` chains).

### B. `unsafePerformIO`, GHC Optimizer, and RTS Pitfalls

- [ ] **No polymorphic top-level mutable cells (value restriction):** Never create a
  polymorphic `IORef`, `MVar`, or mutable array via `unsafePerformIO` (e.g.
  `ref :: IORef a`). Writing at type `Int` and reading at type `String` immediately
  yields arbitrary `unsafeCoerce :: a -> b`.
- [ ] **`NOINLINE` and CSE / full-laziness protection:** Top-level `unsafePerformIO`
  bindings (global `IORef`s, `MVar`s, FFI initialization handles) **must** carry
  `{-# NOINLINE name #-}` and guard against GHC's CSE and full-laziness passes
  (e.g. `-fno-cse`, `-fno-full-laziness` in the module or appropriate barriers) so
  distinct cells are never merged and effects are never duplicated or floated.
- [ ] **`unsafeDupablePerformIO`:** Remember GHC may run the action simultaneously on
  multiple HECs/threads and discard one result. Only use it when the action is strictly
  idempotent, thread-safe, and free of observable side effects (including foreign memory
  corruption or double-free).
- [ ] **GC liveness across FFI / raw pointers:** When extracting a `Ptr` from a
  `ForeignPtr` (`unsafeForeignPtrToPtr`) or passing `ByteArray#` / pinned memory to FFI,
  ensure the owning object is kept alive for the entire access window via
  `withForeignPtr`, `touchForeignPtr`, `keepAlive#`, or `touch#`. Missing liveness
  guards cause intermittent use-after-free / SEGV.
- [ ] **Aliasing on `unsafeFreeze` / `unsafeThaw`:**
  - After `unsafeFreeze`, the mutable reference must never be mutated again.
  - Before `unsafeThaw`, the immutable structure must be uniquely owned and never
    observed again through any immutable alias.
  - Violating either breaks referential transparency.

### C. Safe API Boundary & Constructor Leaks

- [ ] **No leaked internal constructors:** Export abstract types as `Type` (not
  `Type(..)`) in safe public modules whenever constructing values directly could bypass
  smart constructors, bounds checks, or proof obligations.
- [ ] **Audit re-exports:** Check module export lists so internal constructors, raw
  pointers, or `unsafe*` helpers are not accidentally exposed via wildcard re-exports
  (`module Foo.Internal`).
- [ ] **Separate `.Internal` / `.Unsafe` cleanly:** Place invariant-breaking constructors
  and low-level primitives in dedicated `.Internal` / `.Unsafe` modules with prominent
  Haddock warnings that callers assume the safety proof obligation.
- [ ] **Document contracts and law strength:** In Haddock for safe modules, explicitly
  document:
  - Caller preconditions (if any).
  - Required typeclass laws and what notion of equality applies (observational via safe
    API vs. exact structural/algebraic).
  - Any library-specific safety guarantees (leak freedom, race freedom, termination,
    domain invariants).

---

## 5. Mandatory Safety Justification Rule

Whenever code calls an `unsafe*` function, imports a `*.Unsafe` / `*.Internal` module,
imports internal definitions of `IO`/`ST`/`STM` or raw primops from GHC internal modules
(`GHC.Exts`, `GHC.Base`, `GHC.IO`, `GHC.ST`, `GHC.Conc.*`, `GHC.Prim`, etc.), or uses
`IncoherentInstances`:

1. **Eliminate if unnecessary.** If a safe alternative exists without unacceptable
   performance or architectural cost, prefer the safe code.
2. **Require a `SAFETY:` rationale.** Every retained unsafe boundary must have an
   adjacent `-- SAFETY: ...` comment (and Haddock note if exported) explaining:
   - **Why** the unsafe operation is necessary.
   - **What invariant** guarantees soundness (referencing concrete mechanisms: bounds
     check, unique ownership, `NOINLINE` + monomorphic ref, `keepAlive#`, nominal role,
     etc.).
   - **What preconditions** (if any) are assumed — and, if exposed via a safe API, why
     callers cannot violate them through safe exports.

---

## 6. Pre-Completion Gate, Review Procedure & Triage Taxonomy

### Pre-Completion Contract Gate (Everyday Coding)

Before declaring **any** Haskell implementation or edit complete — even when soundness was
not explicitly mentioned in the task — check your diff against Sections 3–5 as a hard
completion gate (passing `cabal build` and tests is necessary but not sufficient):

1. **No bottom stubs or omitted obligations:** Verify no `undefined`, no placeholder
   `error` calls (`error "TODO"`, `error "not implemented"`, etc.) where no genuine error
   condition exists, and no omitted required class methods or associated types lacking
   valid defaults.
2. **No self-loops or self-`DerivingVia`:** Verify no unintended infinite recursion
   (`x = x`, `f x = f x`) and no `deriving C via T` on `T` itself.
3. **No unlawful instances:** Check every added or modified instance against the laws of
   its class/type family (up to safe-API observational equivalence or documented strictness).
4. **No unjustified unsafe / internal APIs:** Verify every `unsafe*` call,
   `.Unsafe`/`.Internal` import, GHC internal `IO`/`ST`/`STM`/primop import (`GHC.Exts`,
   `GHC.Base`, `GHC.IO`, `GHC.ST`, `GHC.Prim`, etc.), or `IncoherentInstances` pragma is
   genuinely necessary, permitted in context (`IncoherentInstances` in library code only),
   and documented with a verifiable `-- SAFETY: ...` comment.
5. **Library boundary check (when editing a library):** Confirm no internal constructors
   leaked into safe exports, no missing `type role ... nominal` annotations, and no
   GHC optimizer / GC liveness / aliasing hazards (Section 4).

If any check fails, remediate it before concluding the task.

### Step-by-Step Soundness Review

1. **Map the trust boundary:** Identify which modules are safe public APIs versus
   `.Internal` / `.Unsafe` modules, and note any library-specific safety promises.
2. **Scan the unsafe and type-system surface:** Check for `unsafe*`, `*.Unsafe` /
   `*.Internal` imports, GHC internal imports (`GHC.Exts`, `GHC.Base`, `GHC.IO`, `GHC.ST`,
   `GHC.Conc.*`, `GHC.Prim`, etc. exposing `IO`/`ST`/`STM` internals or primops),
   `Data.Coerce.coerce`, `GeneralizedNewtypeDeriving`, `DerivingVia`,
   `IncoherentInstances`, `RULES` pragmas, FFI imports, `type role` omissions, and
   exported data constructors (`Type(..)`).
3. **Audit each unsafe boundary:** Verify against the checklists in Section 4 and confirm
   each usage has a sound `SAFETY:` justification (Section 5).
4. **Separate provider bugs from caller violations:** Apply Sections 2 and 3 to decide
   whether an issue can be triggered via valid safe-API usage or requires a user contract
   violation.
5. **Classify every finding** using the triage taxonomy below.

### Triage Categories

Always classify soundness review findings into one of these four categories:

| Category | Meaning | Action |
| --- | --- | --- |
| **Library Soundness Bug** | Safe public APIs alone, used within their documented contracts and without user-supplied bottoms, can violate an absolute soundness criterion or a library-promised safety guarantee. | Must be fixed in the library (fix invariant, add `type role nominal`, hide constructor, fix `unsafePerformIO` / liveness, or move to `.Unsafe`). |
| **User Contract Violation** | Unsoundness occurs only because caller code violated its obligations (unintended infinite loop / self-`DerivingVia`, using/passing `undefined` or placeholder `error` stubs or omitting required class members, unjustified `unsafe*` or `.Unsafe`/`.Internal`/GHC-internal usage, unlawful instances beyond practical/observational equivalence, or improper `IncoherentInstances`). | Not a library soundness bug; fix the offending caller code (and clarify library docs only if the contract was ambiguous). |
| **Unjustified Unsafe Usage** | Code uses `unsafe*`, `.Unsafe`/`.Internal`, GHC internal definitions (`GHC.Exts`, `GHC.Base`, `GHC.IO`, `GHC.ST`, `GHC.Prim`, etc. for `IO`/`ST`/`STM` internals or primops), or `IncoherentInstances` without a clear, verifiable `SAFETY:` rationale (even if no concrete counterexample is shown). | Replace with safe code, or add a concrete, auditable `SAFETY:` proof comment. |
| **Ordinary Bug** | Functional bug, logic error, performance issue, or typical deadlock that does not compromise type safety, memory safety, referential transparency, or stated safety guarantees. | Fix as a normal defect; do not mislabel as unsoundness. |
