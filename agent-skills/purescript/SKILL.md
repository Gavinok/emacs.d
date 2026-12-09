---
name: purescript
description: Guide for writing, reviewing, and architecting PureScript (0.15.x, spago, registry package sets) code: syntax, type classes, Effect/Aff, FFI, JSON, testing, application architecture, and general Haskell-style functional design rules. Use whenever working with .purs files, spago.yaml, or PureScript FFI .js modules.
---

# PureScript skill

Distilled from *PureScript by Example* (book.purescript.org) and Jordan Martinez's *purescript-jordans-reference*, plus general Haskell-tradition architecture advice. Targets `purs` 0.15.x with `spago` (the new `spago.yaml` workflow) and ES-module FFI.

## How to use

Read only what the task needs:

| Task                                                                                                                   | Read                                       |
|------------------------------------------------------------------------------------------------------------------------|--------------------------------------------|
| Design a module/app, review, refactor, "how should I structure this"                                                   | `references/architecture-principles.md`    |
| Syntax, records/rows, pattern matching, ADTs, layout errors, gotchas                                                   | `references/language-and-prelude.md`       |
| Type class hierarchy and laws, kinds, type-level, rebindable do, spago/purs tooling, Haskell differences               | `references/syntax-typeclasses-tooling.md` |
| Applicative/Monad/Traversable, validation, Effect/Aff/ST/Ref, FFI, JSON, transformers, QuickCheck, DSLs                | `references/effects-ffi-json-testing.md`   |
| App monad (ReaderT/capabilities), MTL, Free/Run, error handling ladder, stack safety, debugging, testing, benchmarking | `references/app-patterns.md`               |

Notes: reference files marked `[link-only]` or "(+)" contain material the sources only mention or that comes from general ecosystem knowledge. Snippets were not all compiled; if unsure, compile.

## Workflow for agents

1. **Inspect the project first**: `spago.yaml` (dependencies, package set `registry` version, test config), existing modules, formatting (`.tidyrc.json` -> `purs-tidy`), and conventions. Match them.
2. **Types first**: write the data types and signatures, then bodies, then wire the effectful edge.
3. **Build constantly**: `spago build` (add `-q`/`--quiet` for brevity), `spago test`, `spago run`. Read the compiler error; PureScript errors are precise. Fix the first error first.
4. **Dependencies**: add with `spago install <pkg>` (or edit `spago.yaml`). Packages come from the registry package set; a missing import usually means a missing dependency in `spago.yaml`, not a typo. Don't guess APIs; check `spago docs`, Pursuit (pursuit.purescript.org), or `.spago/p/<pkg>/src` for the real signatures.
5. **Format** with `purs-tidy format-in-place src test` if the project uses it.
6. **Verify** with tests; add QuickCheck properties for laws and round-trips, `spec` for examples.

## Hard rules (most common agent mistakes)

- PureScript is **strict**, not lazy. No infinite lists by default; use `Data.Lazy`/`defer`/`Data.List.Lazy` deliberately. Deep non-tail recursion overflows the JS stack: use `foldl`, `tailRecM`, or `Aff`.
- **Not Haskell**: `Prelude` is small (import `Data.Maybe`, `Data.Either`, `Data.Foldable`, `Data.Traversable`, `Data.Tuple`, `Effect`, `Effect.Console` explicitly); `Int` is 32-bit, `Number` is a JS double; `String` is UTF-16 (use `Data.String.CodeUnits`/`CodePoints`); records are structural row types (`r.field`, `r { f = 1 }`, `_.field`) and are not Haskell data records; `forall` is explicit; there is no `deriving (...)` clause, use `derive instance Eq T`, `derive newtype instance`, `derive instance Generic T _`; `Show` is NOT derivable directly for ADTs (use `Generic` + `genericShow` or write it); orphan instances are rejected by the compiler; instance names are optional in 0.15; there is no `++` (`<>` appends), no `return` (`pure`), no `mapM_` (`traverse_`/`for_`), no `Text`; type class constraints use `=>` and class definitions use `<=` for superclasses (`class Eq a <= Ord a`).
- Operators: `<>` Semigroup, `<$>`, `<*>`, `>>=`, `<<<`/`>>>` composition, `#` flipped apply, `$` apply. `<>` on `Array` appends; no `++`.
- `do` blocks: all statements share one monad. `let` in `do` needs no `in`. Indentation matters; a nested `where` or `case ... of` branch must be indented more than its binding. Use `ado ... in` for independent (Applicative) bindings.
- Use `pure unit`/`void`, not `return`. `main :: Effect Unit`.
- `Maybe`/`Either` from `Data.Maybe`/`Data.Either`; `fromMaybe`, `maybe`, `either`, `hush`, `note` (`Data.Either`).
- FFI: ES modules (`export const f = ...`) in a `.js` file next to the `.purs`; `foreign import f :: ...`. `Effect a` values are zero-argument functions; use `EffectFn1..N`/`Fn1..N` for uncurried. See `effects-ffi-json-testing.md`.
- Never use `unsafePartial`, `unsafeCoerce`, or `unsafePerformEffect` to "make it compile". Fix the types.
- Don't invent APIs. If a function isn't known to exist, grep `.spago/` or search Pursuit.

## Architecture in one paragraph

Pure domain types and functions at the centre; parse raw input to precise types at the boundary (smart constructors, newtypes, `V`/`Either`); errors as typed values; `Effect`/`Aff` only at the edge; applications use `ReaderT Env Aff` (or a capability-class `AppM`) rather than deep transformer stacks; state as `step :: State -> Event -> State`; interfaces as records of functions or one-capability classes; test the core with properties and plain inputs, no mocks. Details and a review checklist: `references/architecture-principles.md`.

## Quick decision guide

- Might fail, reason irrelevant -> `Maybe`. Reason matters -> `Either DomainError`. Want all errors -> `V`.
- Combine independent effects/validations -> `ado`/`traverse`. Dependent steps -> `do`.
- Local mutation in a pure function -> `ST`. Shared cell -> `Ref` (Effect) or `AVar` (Aff concurrency).
- Async/concurrency/cancellation -> `Aff`. Callback API -> `makeAff`. Promise -> `Control.Promise`/`js-promise-aff`.
- Several implementations of one interface -> record of functions or capability class; several interpreters of a DSL -> `Free`/`Run`.
- Row-polymorphic input -> `{ name :: String | r }`. Open error union -> `Variant` (sparingly).
- Large collections: `Array` (JS loops), `Map`/`Set`, `NonEmptyArray`; avoid repeated `snoc`.
