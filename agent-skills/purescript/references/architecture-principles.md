# Architecting a purely functional PureScript codebase

General rules of thumb from the Haskell tradition, adapted to PureScript. Not from the two source sites; they are the author's synthesis.

## 1. Shape of the program
- **Functional core, imperative shell.** Pure modules hold domain types and logic. `Effect`/`Aff` appear only in thin outer modules (`Main`, adapters, FFI wrappers).
- **Layers, dependencies point inward:** `Domain` (types, pure logic) <- `Application` (use cases, capability classes or records) <- `Infrastructure` (HTTP, DB, FS, FFI) <- `Main` (wiring). Domain never imports Infrastructure.
- **Push effects to the leaves.** Prefer `parse :: String -> Either E Cfg` plus `run :: Cfg -> Effect Unit` over one function that reads, parses, and acts.
- **Describe, then interpret.** Return data (commands, events, an AST) from pure code and let the shell execute it. This makes the core testable without mocks.
- **State machines:** `step :: State -> Event -> State` (or `-> Tuple State (Array Effect)`). Drive it from a single `foldl` or an Aff loop with a `Ref`/`AVar` at the edge.

## 2. Types first
- Write the types and signatures before the bodies. Top-level signatures are mandatory style; they also give better errors.
- **Make illegal states unrepresentable:** sum types instead of `Boolean` + `Maybe` combos; `NonEmptyArray` instead of "array that must not be empty"; a record per state instead of one record with many `Maybe`s.
- **Parse, don't validate.** Convert raw input into a precise type once at the boundary (smart constructor returning `Maybe`/`Either`/`V`). Interior code takes the refined type and does not recheck.
- **Newtypes for every domain primitive** (`UserId`, `Email`, `Cents`). They are zero-cost at runtime. Keep the constructor unexported (`module M (Email, mkEmail, unEmail) where`) when there is an invariant.
- **Don't export constructors by accident.** Export `T` (abstract) vs `T(..)` deliberately; export lists are the module's API.
- Phantom types for state/units/permissions (`Id :: Type -> Type`, `Door Open`).
- Avoid `String` as error type, as key, and as enum. Use ADTs; derive `Eq`, `Ord`, `Show`, `Generic` as needed.
- Prefer records with named fields over positional tuples or long constructor arguments. Use row-polymorphic functions (`{ name :: String | r }`) to accept "at least these fields".
- Use `Variant` only when you truly need open unions; closed ADTs are simpler and exhaustive.

## 3. Totality and errors
- Total functions. Avoid `unsafePartial`, `unsafeCoerce`, `unsafeCrashWith`, `fromJust`, `unsafeIndex`. If you must, confine to one tiny audited function with a comment stating the invariant.
- Match exhaustively; avoid `_ ->` catch-alls on your own sum types, so adding a constructor makes the compiler point at every site.
- Error ladder: refine inputs so errors cannot happen > `Maybe` > `Either DomainError` > `V` (accumulate) > exception (bugs, FFI edge only).
- Errors are domain ADTs, not `String`. Map low-level errors to domain errors at layer boundaries (`lmap`, `withExceptT`).
- Use `traverse`/`sequence` to turn `Array (Either e a)` into `Either e (Array a)`; use `V` with `ado` to collect every validation error.
- Don't swallow errors with `either (const default) identity` unless the default is genuinely correct.

## 4. Functions
- Small, single-purpose, named for what they return. Compose with `<<<`, `>>>`, `#`, `<#>`, `<$>`.
- Argument order: the "data" argument last (so partial application and `#`/`<<<` pipelines work). `foo config options subject`.
- Prefer point-free only when it reads better; name intermediate steps with `where`/`let` rather than 6-deep compositions.
- Prefer folds/`traverse`/`map`/`filter` over hand-rolled recursion; where recursion is needed make it tail-recursive or use `tailRecM`.
- Generalize signatures to the weakest class needed (`Foldable f`, `Traversable t`, `Applicative m`, `Monoid m`) when it costs nothing; keep concrete types at API edges where inference matters.
- Use `Semigroup`/`Monoid` for combining results instead of ad-hoc merge functions. Pick a newtype (`Additive`, `Conj`, `First`) to choose behaviour.
- Use `Applicative` (`ado`) when steps are independent (parallelism, error accumulation); `Monad` (`do`) only when later steps depend on earlier results.
- `where` for helper definitions local to one function; do not export helpers; keep modules cohesive.

## 5. Effects and application monads
- Don't thread `Effect` everywhere. Make domain functions polymorphic in the monad with capability classes (`class Monad m <= MonadLogger m`) or take dependencies as a record of functions.
- Default recommendation for an application: **ReaderT Env Aff** (`newtype AppM a = AppM (ReaderT Env Aff a)`, `derive newtype` the instances) with capability classes. Use transformer stacks only to the depth needed; deep stacks cost readability and speed.
- Don't use `StateT` for state shared across fibers; use `Ref`/`AVar`. `StateT` is for pure, single-thread, local state.
- Use `ST` for local mutation inside an otherwise pure function (escape-safe), `Ref` for app-level mutable cells; keep both private to a module.
- `Aff`: bracket resources (`bracket`, `finally`), set timeouts with `parallel`/`race`, handle `Error` at the edge, never `launchAff_` in the middle of logic.
- Free/Run for DSL interpreters where you need multiple interpreters (prod/test); it is heavier than ReaderT + classes: justify it.
- Interface = record of functions (dictionary passing) is a fine, simple alternative to type classes when there can be several implementations (type classes demand one instance per type; avoid orphan instances).

## 6. Type classes
- Classes are for **laws**; a class without laws is usually a record of functions. State the laws in a comment and test them with QuickCheck (`checkLaws`/properties).
- Coherence: one instance per type. Put instances with the type or the class; avoid orphans. Use newtypes to get a second instance.
- Prefer `derive instance` / `derive newtype instance` / `Generic`-based over hand-written instances.
- Avoid overly polymorphic code that destroys inference: add annotations or `@Type`/`Proxy` when ambiguity arises.
- Keep class hierarchies shallow; no "God" capability classes. One capability per class (`MonadLog`, `MonadHttp`).

## 7. Module and package design
- One concept per module; module = type + its operations. Name modules `Domain.User`, `App.Env`, `Infra.Http`; import qualified with `as` for collision-prone modules (`Data.Map as Map`, `Data.Array as Array`).
- Explicit import lists or qualified imports; avoid importing whole `Prelude`-like modules unqualified except Prelude.
- Export lists on every module. Internal modules under `Internal.*`.
- No cyclic imports: if two modules need each other, lift the shared types into a third.
- Keep FFI in small `Foo.purs` + `Foo.js` pairs with typed wrappers; do not leak `Foreign`/`unsafeCoerce` beyond the module. Decode foreign data at the boundary (`yoga-json`, `argonaut`, `Foreign`).
- Dependencies: choose from the registry package set; pin with spago; keep the dependency list minimal and correct (spago warns about unused/transitive).

## 8. Data structures
- Default: `Array` for small/indexed, `List` for stack-like/pattern matching, `Map`/`Set` (`ordered-collections`) for lookups, `NonEmptyArray`/`NonEmptyList` when emptiness is invalid, `Seq`(`sequences`) for queues/deque. `Array` append is O(n); don't build large arrays by repeated `snoc` in a loop (use `foldl`+`ST`, `List`, or `Array.fromFoldable`).
- Immutable updates by copy: record update syntax `r { a = 1 }`, `Map.insert`, never mutate FFI-returned structures.
- `Data.Map` keys require `Ord`; derive it on newtypes.
- Strings: `Data.String.CodeUnits` vs `CodePoints` matter for Unicode; indexing is code-unit by default.

## 9. Laziness, performance and stack safety (PureScript is strict!)
- PureScript is **strict**, unlike Haskell. Infinite lists, `where`-bound unused expensive values, and `foldr`-based tricks behave differently. Use `Data.Lazy`/`defer` or `Data.List.Lazy` for laziness explicitly.
- `foldr` and non-tail recursion can overflow the JS stack on large inputs (~10k frames). Prefer `foldl`, `tailRecM`, `Array` functions (JS loops), or `Aff` (stack-safe).
- `foldM`/`traverse` over long arrays in `Effect` or transformers can overflow; use `tailRecM`/`forE`/`traverse_` on `Aff`.
- Newtype wrappers are free; records of functions are cheap; type class dictionaries are passed at runtime unless specialised: put hot loops in monomorphic functions.
- Measure before optimising (`benchotron`/`performance.now`).

## 10. Testing
- The pure core makes tests plain `input -> expected`. No mocks: swap interpreters (record of functions, test monad over `Identity`/`State`/`Writer`).
- Property tests (`quickcheck`) for laws: round-trip (`decode <<< encode == Just`), idempotence, associativity/identity of your Monoid instances, invariants of smart constructors. Derive `Arbitrary` via newtype wrappers/Generic.
- Example tests with `spec` (`purescript-spec` + `spec-node`/`spec-discovery`); keep effectful tests thin.
- Golden tests for serialisers/pretty-printers.
- The compiler is test #1: leaned-on types plus `compile-fail` fixtures (see repo's `compile-fail/` dir) to ensure invalid states are rejected.

## 11. Review checklist (flag each with location and fix)
- Effect or `unsafe*` inside a "pure" function
- Reassigned/mutated state shared outside its function
- Boolean flags or `Maybe` combos where a sum type fits
- `String`/`Int` where a newtype belongs
- Catch-all `_` on a closed ADT; partial functions; `fromJust`
- Errors as `String` or thrown for expected failures
- Monad (`do`) where Applicative (`ado`) suffices (loses accumulation/parallelism)
- Orphan or law-breaking instances
- Giant transformer stack or `Free` with a single interpreter
- Non-tail recursion over potentially large input
- Exported constructors that bypass an invariant
- Hand-written instances replaceable by `derive`
