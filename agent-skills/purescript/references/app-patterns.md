# PureScript Practical Reference (distilled from Jordan Martinez's purescript-jordans-reference: 21-Hello-World + 31-Design-Patterns)

Targets PureScript 0.15.x / spago. Items marked **[link-only]** are things the source only references (not explained); keep them brief.
Snippets are short; `Proxy`, `@T` visible type applications are 0.15 style.

---------------------------------------------------------------------
## 0. Mental model: "bind outputs the same box-like type it receives"
- `bind :: m a -> (a -> m b) -> m b`: inside one `do`, every statement must be in the SAME monad `m`.
- Workarounds (all of this reference's architecture chapter is about these):
  1. **Lift** via natural transformation: `liftEffect :: Effect ~> m` (`MonadEffect`), `liftAff`, `lift` (`MonadTrans`).
  2. **Monad transformers / MTL** (final encoding): stack newtyped function-monads; capabilities = type classes.
  3. **Free/Run** (initial encoding): one monad (`Free`/`Run`), build an AST of a DSL, interpret with a natural transformation `~>` into a base monad.
- `~>` : `type f ~> g = forall a. f a -> g a` (Data.NaturalTransformation). Use it in signatures like `runAppM :: Env -> AppM ~> Aff`.
- "Final" = provide implementation as argument (type classes / transformers). "Initial" = produce data, interpret later (Free).
- Forgot `do`? Error looks like `Could not match type Effect with type Function (String -> Effect Unit)`.

### Core control-flow monads (railway style)
```purescript
-- Maybe: short-circuit on Nothing. Either: short-circuit on first Left. Array/List: nested loops (cartesian).
example :: Maybe Int
example = do
  x <- Array.index arr 4
  y <- Map.lookup "k" m
  pure (x + y)
```
- Prefer `Maybe` when the reason for failure is irrelevant; `Either e` when it matters; `V` (validation) to accumulate all errors.
- `Identity`/`Box` = trivial monad. `Trampoline`, `Identity` are base monads for pure tests.

### Handy Prelude functions
- `const`, `flip`, `$` (apply), `#` (applyFlipped, reads top→bottom), `on (+) f a b`, `applyN`, `<$>`, `<#>`(flipped map), `<$` (voidRight), `$>`, `void`.
- Semigroup `<>` / Monoid `mempty`. Newtype wrappers choose the monoid: `Additive`, `Multiplicative`, `Conj`, `Disj`, `First`, `Last`, `Endo`, `Dual`.
  `ala Additive foldMap [1,2,3]` (Data.Newtype) = 6.
- Law vocabulary: reflexive, irreflexive, symmetric, antisymmetric, asymmetric, transitive.

---------------------------------------------------------------------
## 1. Effect, Aff, ST, Ref

### Effect
- `Effect a` = a suspended native side-effect (like `Unit -> a`). `main :: Effect Unit`. `unsafePerformEffect` only at the very edge (never in normal code).
- Not stack-safe for deep monadic recursion (use `tailRecM`, `whileE/forE/untilE`, or Aff).
- Package map: `effect` (Effect), `console` (`Effect.Console.log`), `random` (`randomInt lo hi`), `now`, `js-timers` (`setTimeout`/`setInterval` return IDs, `clearTimeout`), `refs` (`Effect.Ref`), `st` (`Control.Monad.ST`).
- History: `Eff` (extensible effects rows) was dropped in 0.12 → `Effect`. Aff = async effects.

### Ref (global mutable state, in Effect)
```purescript
import Effect.Ref as Ref
box <- Ref.new 0
Ref.write 5 box
x <- Ref.read box
Ref.modify_ (_ + 1) box
new <- Ref.modify (_ + 1) box                       -- returns new state
v <- Ref.modify' (\s -> { state: s*10, value: 30 }) box  -- returns `value`
```
- Ref + `whileE/forE/untilE` (Effect.whileE etc.) = stack-safe, no thunk allocation in Effect loops.

### ST (local mutable state, pure result)
```purescript
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
result = ST.run do
  r <- STRef.new 0
  _ <- STRef.modify (_ + 1) r
  STRef.read r            -- ref can't escape (phantom region type)
```
- ST has NO `MonadEffect` instance on purpose (purity). Can't `log` inside; use `Debug.traceM` while prototyping.
- Rule: need local mutability inside pure function → ST. Need shared/global → Ref in Effect.

### Aff (async effects; use in apps instead of raw Effect)
- Advantages: no callback hell, concurrency (not parallelism; JS single-threaded), **stack-safe monad**, cancellation, error handling. Like Promises as a monad.
- Run an Aff from Effect:
```purescript
main = launchAff_ do          -- fire and forget; returns Unit
  delay (Milliseconds 1000.0)
  liftEffect (log "hi")       -- Effect → Aff via MonadEffect
runAff_ (either (log <<< show) (\a -> ...)) affValue   -- handle result/error in Effect
```
- `launchAff :: Aff a -> Effect (Fiber a)`; `launchSuspendedAff` doesn't start until joined.
- Fibers:
  - `forkAff` starts immediately; `suspendAff` creates a fiber that starts when first `joinFiber`'d.
  - `joinFiber` returns cached result (computation not rerun when joined twice).
  - `killFiber (error "...") fiber` cancels.
- Convert callback API → Aff with `makeAff`:
```purescript
makeAff :: ((Either Error a -> Effect Unit) -> Effect Canceler) -> Aff a
affQuestion msg iface = makeAff \cb ->
  nonCanceler <$ question msg (cb <<< Right) iface
-- Canceler = cleanup on cancel/failure (e.g. clearTimeout); nonCanceler = no-op
```
- Mixing: running many Aff from Effect has unpredictable interleaving; running Effect inside Aff (`liftEffect`) is predictable.
- Aff-based libs: `aff-bus`, `aff-retry`, `aff-promise` (Promise interop), `aff-parallel`/`Parallel` (`parallel`/`sequential`, `parTraverse`), `aff-reattempt`, `aff-throttler`, `aff-coroutines`, `affjax`, `avar` (`AVar` = Aff-level MVar), `concurrent-queues`, `node-fs-aff`.
- Don't study Aff's JS internals.

### Resource safety **(partially source; standard API)**
```purescript
bracket acquire release \res -> use res       -- Effect.Aff.bracket, release always runs
finally cleanup action; try action :: Aff (Either Error a); throwError / catchError
```
- Also `MonadError.withResource acquire release use` (generic) and `MonadError.try`.
- `Parallel`/`race`/`killFiber`+bracket is how timeouts/cancellation clean up.

---------------------------------------------------------------------
## 2. Error handling ladder
Prefer (safest → most dangerous):
1. **Total function with refined input type** (newtype + smart constructor): `safeDiv :: Int -> NonZeroInt -> Int`.
2. **`Maybe a`** (don't care why), **`Either E a`** with a custom error ADT (not `String`), **`V errs a`** for accumulating validation.
3. **Default value**: `headOrDefault :: List Int -> Int -> Int`.
4. **`Partial =>`** + `unsafePartial` (crash) – last resort. If asserting, prefer explicit `case` + `unsafeCrashWith "why"` over `unsafePartial fromJust` (better message).
```purescript
data DivisionError = DividedByZero
safeDiv :: Int -> Int -> Either DivisionError Int
safeDiv _ 0 = Left DividedByZero
safeDiv x y = Right (x / y)
```
- Typed errors as open rows: `Variant`, `purescript-veither` (`Veither errorRows a`) **[link-only]**. See "The Problem with Typed Errors" article (prefer ADTs unless you truly need open unions).
- Exceptions in Effect: `Effect.Exception` (`throw`, `catchException`, `try`, `error`, `message`); `unsafeThrow`.
- **Better TODO**: stub with compile-time warning + runtime throw:
```purescript
foo :: Warn (Text "Implement foo later") => Int -> Foo
foo _ = unsafeThrow "Implement foo later"      -- Prim.TypeError (Warn, Text, Fail)
```
- Custom type errors: `Warn` (compiles, warns; for soft deprecation/debug), `Fail` (compile error; for impossible instances). Nullary-class trick used by `Debug`: `class DebugWarning; instance Warn (Text "Debug usage") => DebugWarning`, then constrain each fn with `DebugWarning =>`.

### Applicative validation (accumulate errors)
```purescript
validate a = mk <$> (check a.x *> pure a.x) <*> (check a.y *> pure a.y)  -- V (Array Err) ValidData
```
- `Either`'s `<*>` stops at first Left; `V`'s `<*>` appends errors via `Semigroup`. Use `V (NonEmptyArray Err)` or `Array`.

---------------------------------------------------------------------
## 3. Foldable / Traversable / Filterable / Unfoldable
(0.15.6+: `derive instance Foldable T`, `Traversable T`; 0.15.7+: Bifoldable/Bitraversable.)

### Foldable (reduce / iterate)
- Members: `foldl`, `foldr`, `foldMap` (any one suffices; use `foldlDefault`, `foldrDefault`, `foldMapDefaultL/R`).
- `foldl` is stack-safe-ish (left, evaluates eagerly); `foldr` builds nested thunks (not always stack-safe).
- Derived: `fold`, `intercalate`, `surround`, `and/or/all/any`, `sum/product`, `oneOf/oneOfMap` (Alt/Plus), `elem/notElem`, `find/findMap`, `minimum(By)/maximum(By)`, `null`, `length`, `indexl/indexr`.
- Loops: `for_ xs f`, `traverse_ f xs`, `sequence_ [..]` (results must be Unit). `foldM f init xs` = monadic fold (NOT generally stack-safe).
- Patterns: reduce-to-one (`foldl (<>) mempty`), build Map (`foldl (\m x -> Map.insert (show x) x m) Map.empty`), run effects.
- Variants: `*WithIndex` (FunctorWithIndex/FoldableWithIndex/TraversableWithIndex: `mapWithIndex`, `foldlWithIndex`, `forWithIndex_`), `Foldable1/Traversable1` (non-empty, only `Apply` needed; `foldMap1`, `fold1`), `Bifoldable/Bitraversable`.

### Traversable ("the answer is always traverse")
```purescript
sequence [Just 1, Just 2] == Just [1,2]        -- swap boxes; Nothing if any Nothing
xs' <- traverse (\n -> randomInt 1 n) [8,20]  -- run all, collect in same container
for [8,20] \n -> randomInt 1 n                  -- flipped traverse
```
- `traverse f = sequence <<< map f`; `sequence = traverse identity`. Defaults: `traverseDefault`, `sequenceDefault`.
- `scanl/scanr` show every accumulator; `mapAccumL/R` give `{ accum, value }` (final state AND per-step outputs).

### Filterable / Witherable (`filterable` package)
- `Compactable`: `compact :: f (Maybe a) -> f a`, `separate :: f (Either l r) -> {left::f l, right::f r}`.
- `Filterable`: `filter`, `filterMap`, `partition`, `partitionMap`.
- `Witherable`: `wither :: (a -> m (Maybe b)) -> t a -> m (t b)`, `wilt`; `withered`, `wilted`.

### Unfoldable (generators / while-loop)
- `unfoldr :: (b -> Maybe (Tuple a b)) -> b -> t a`. Returning `Just` forever = infinite loop.
- Derived: `replicate n a`, `replicateA n effect`, `fromMaybe`, `singleton`, `range` (Unfoldable1: at least 1 elem; `replicate1`, `replicate1A`).

### Array vs List
- Array: O(1) index/length, O(n) update (copies), compact memory, faster folds. Build once/read many → Array.
- List: cheap prepend/uncons, structural sharing, worse memory layout; O(n) elsewhere. Frequent head manipulation/recursion → List. `fromFoldable`/`toUnfoldable` convert.
- NonEmpty: `NonEmptyArray`/`NonEmptyList`/`NonEmpty f a` (head + tail) give total `head`/`maximum`.
- Data.Map/Set: ordered by `Ord`; `Map.insertWith`, `Map.alter`, `Map.lookup`, `Map.unionWith`, `Map.fromFoldable`; `Set.member/insert`; both Foldable/Traversable (Map folds over values; `foldlWithIndex`/`foldSubmap` for keys).

---------------------------------------------------------------------
## 4. Application architecture ("onion"/layers)
| Layer | Content |
|---|---|
| 4 Core | strong types, pure total fns (smart constructors) |
| 3 Domain | business logic polymorphic in `m` using capability classes (or `Run r`) |
| 2 API | production monad `AppM`/ test monad `TestM` linking capabilities to impl |
| 1 Infrastructure | platform libs (Node readline, Halogen/React, Affjax) |
| 0 Machine | base monad: prod `Effect`/`Aff`; test `Identity`/`Trampoline` |
Benefits: types=docs; impure logic expressed purely → testable; swap platforms.

Properties for comparing approaches (Extensible, Composable(lawful), Efficient, Terse, Inferrable):
- MTL: extensible via capability classes; downside n² instances, boilerplate classes.
- Free/Run: extensible via open `VariantF`/rows, boilerplate smart constructors; Free can't model parallelism/racing/alternatives well.
- Author's recommendation: **ReaderT/capability pattern for apps**; Free/Run optional ("wouldn't recommend").
- Use **monad transformer stack** only "in the small" (one complex computation); **ReaderT (newtype AppM) in the large**.

---------------------------------------------------------------------
## 5. MTL: classes and default transformers
Pair each effect class with its default impl:
| Effect | Class (needs) | Default | Key functions |
|---|---|---|---|
| read-only env | `MonadAsk r m` → `MonadReader r m` (adds `local`) | `ReaderT r m a = r -> m a` | `ask`, `asks f`, `local f m` |
| state | `MonadState s m` (fundep `m -> s`) | `StateT s m a = s -> m (Tuple a s)` | `get`, `gets f`, `put`, `modify`, `modify_`, `state` |
| output | `MonadTell w m` (Monoid w) → `MonadWriter` | `WriterT w m` | `tell`, `listen`, `listens`, `pass`, `censor` |
| error | `MonadThrow e m` → `MonadError e m` | `ExceptT e m a = m (Either e a)` | `throwError`, `catchError`, `try`, `catchJust`, `withResource` |
| continuation | `MonadCont` | `ContT r m` | `callCC` (escape / de-callback) |
| other | `MaybeT`, `ListT`, `RWS(T)`, `MonadRec`, `MonadGen`, `MonadTrans` | | |
- Run functions: `runState c s0 :: Tuple a s`, `evalState`, `execState`, `runStateT`; `runReader c r`, `runReaderT`; `runWriter`; `runExcept`, `runExceptT`; `runMaybeT`; `runContT c k`.
```purescript
prog :: forall m. MonadState Int m => MonadAsk Config m => m String
prog = do
  modify_ (_ + 1)
  cfg <- ask
  gets show
```
- `MonadTrans.lift :: Monad m => m a -> t m a` lifts one layer. Each class has instances for each transformer by delegation → that's why n² instances.
- Stack: top-most transformer gets run first; `runIndexN` nest outermost→innermost; results are nested `Tuple`s (ExceptT/MaybeT produce Either/Maybe).
- **Order matters**: `WriterT w (State s)` vs `StateT s (Writer w)` give different result tuple shapes; with `ExceptT` placement changes whether state/log survive errors (state & writer are lost on a runtime *exception*; with `ExceptT` over `State`, state persists across `Left`).
- MaybeT/ExceptT fix pyramid of doom in effectful code:
```purescript
r <- runMaybeT do
  n <- MaybeT getName     -- Effect (Maybe String)
  a <- MaybeT getAge
  pure { n, a }
```
- State-like ways: ReaderT (`local`, top-down), WriterT (`tell`, bottom-up), StateT (both), ST/Ref (mutable).

### Drawbacks of MTL (know them)
- `MonadState` has fundep: only ONE state type per monad. Fix: one record state + lenses (`use`/`modifying` in profunctor-lenses), or tagged classes/`Run` with symbols.
- WriterT/RWST leak space (Monoid accumulation) → prefer StateT/Ref.
- State/Writer lost on runtime errors (exceptions).
- ~n² instances when adding a new transformer class.
- Stack types get hairy; stack order matters semantically.
- ⇒ Use `ReaderT Env` where Env holds `Ref`s for mutable state.

---------------------------------------------------------------------
## 6. ReaderT / Capability / AppM pattern (recommended)
```purescript
-- Layer 3: capability classes + polymorphic domain code
class Monad m <= LogToScreen m where logToScreen :: String -> m Unit
class Monad m <= GenerateRandomInt m where generateRandomInt :: m Int

program :: forall m. LogToScreen m => GenerateRandomInt m => MonadAsk Env m => m Unit
program = do
  n <- generateRandomInt
  hard <- asks _.hardCodedInt
  logToScreen (show hard <> " vs " <> show n)

-- Layer 2: app monad
type Env = { hardCodedInt :: HardCodedInt }
newtype AppM a = AppM (ReaderT Env Effect a)
runAppM :: Env -> AppM ~> Effect
runAppM env (AppM m) = runReaderT m env

derive newtype instance Functor AppM
derive newtype instance Apply AppM
derive newtype instance Applicative AppM
derive newtype instance Bind AppM
derive newtype instance Monad AppM
derive newtype instance MonadEffect AppM     -- (+ MonadAff AppM when base is Aff)

instance TypeEquals e Env => MonadAsk e AppM where   -- idiom: lets `ask` be polymorphic
  ask = AppM $ asks from                              -- Type.Equality (TypeEquals, from)

-- Layer 1: implementations
instance LogToScreen AppM where logToScreen = liftEffect <<< Console.log
instance GenerateRandomInt AppM where generateRandomInt = liftEffect $ randomInt bottom top
main = runAppM { hardCodedInt: HardCodedInt 4 } program
```
- Test monad: `newtype TestM a = TestM (Reader Env a)` (or `ReaderT Env Identity`), instances with pure stubs (`logToScreen _ = pure unit`), `runTestM env (TestM p) = unwrap (runReaderT p env)`; assert on pure result.
- `Env` record: read-only config + `Ref`s/AVars for mutable state + handles.
- Capability = "what" (class), implementation = "how" (instance on AppM). Keep capability classes narrow (one job), name by action (`LogToScreen`, `GetUserName`), avoid one god-class (Halogen real-world app style: `MonadAsk`, `Now`, `LogMessages`, `ManageUser`...).
- Add class constraints to functions as needed; unrelated code stays unchanged (extensible).
- `derive newtype instance` needs `Newtype`-style unwrapped repr; `derive instance Newtype AppM _` also enables `unwrap`.
- Newtype helpers: `unwrap`, `wrap`, `un Name`, `over`, `ala`, `alaF`, `derive newtype instance Semiring Foo`.

### Project Prelude
- Make `AppPrelude.purs`: `module AppPrelude (module Exports) where` + `import X (a, b) as Exports`. Re-export Prelude contents too (Prelude's re-exports must be re-listed). Then `import AppPrelude` everywhere.

---------------------------------------------------------------------
## 7. Free, Coyoneda, FreeAp, Run (initial encoding)
- "Free X" = data structure modeling members of class X: Monoid→List, Functor→Coyoneda, Applicative→FreeAp, Monad→Free (works for any Functor), Semigroup/Monoid pattern: add `Append l r`/`Empty` constructors to your ADT to get a lawful Monoid (**incorporating free structures**).
- Use `Free` from `purescript-free` (reflection-without-remorse; original naive Free was slow). `Free f a`, `liftF :: f a -> Free f a`, `foldFree :: MonadRec m => (f ~> m) -> Free f ~> m`.
- DSL pattern (functor with continuation):
```purescript
data Log a = Log String a              -- command, then next
data GetInt a = GetInt (Int -> a)      -- command that returns value (reply continuation)
derive instance Functor Log
```
- Data Types à la Carte: sum DSLs with `Coproduct`/`Either` (closed) → `VariantF` (open, extensible). Solves the Expression Problem.
- **Run** = `newtype Run r a = Run (Free (VariantF r) a)`. Row-typed effect list; use `+` from `Type.Row`:
```purescript
data LogToScreen a = LogToScreen String a
derive instance Functor LogToScreen
_log = Proxy :: Proxy "logToScreen"
type LOG r = (logToScreen :: LogToScreen | r)
logToScreen :: forall r. String -> Run (LOG + r) Unit
logToScreen s = Run.lift _log (LogToScreen s unit)   -- smart constructor

program :: forall r. Run (READER Env + LOG + RAND + r) Unit

runProgram env p = p
  # runReader env                                    -- built-in effect handlers
  # interpret (case_ # on _log logEff # on _rand randEff)   -- Run.interpret + Data.Functor.Variant (on, case_)
-- handlers :: LogToScreen ~> Effect ; reply via the continuation field
```
- Run ships `READER`, `STATE`, `WRITER`, `EXCEPT`, `FAIL`, `EFFECT`, `AFF` (ALL-CAPS row aliases) and `...At` variants taking a custom `Proxy` symbol (→ two independent States in one program, impossible in plain MTL).
- `Run.run`/`runRec`/`runBaseEffect`/`runBaseAff'` require `MonadRec` for stack-safety. `extract :: Run () a -> a`, `peel`.
- Benefits: pure AST, layered compilers (high-level → low-level → base), inspectable programs. Costs: boilerplate smart constructors, performance, no parallelism/racing/alternatives (see John De Goes "Beyond Free Monads"), harder for beginners.

---------------------------------------------------------------------
## 8. Type-class derivation, Newtype, Generics
- Derive: `derive instance Eq T`, `Ord T`, `Functor T`, `Foldable`, `Traversable`, `Newtype T _`, `derive newtype instance Semiring Age`, `derive instance Generic T _`.
- **Generics**: compiler derives `Generic` (`from`/`to` to a sum-of-products rep: `Sum`/`Product`/`Constructor`/`Argument`/`NoArguments`); libraries implement type-class logic once over the rep, then you call e.g. `genericShow`, `genericEq`, `genericCompare`, `genericBottom/Top`, `genericEnum`. Typical: 
```purescript
derive instance Generic Fruit _
instance Show Fruit where show = genericShow
```
- Records: type alias `{...}` is best; `newtype` over a record if you need instances; `data` wrapping record + more unboxes at runtime.
- Keyword-argument pattern: library exports `defaultOptions :: Options`; user writes `defaultOptions { port = 2020 }` (Halogen `H.defaultEval`, Affjax `defaultRequest`).
- `Internal` modules: unsafe guts; don't import unless you must.
- Voidable Sum Type: `data T p = A | B | C p`; `T Void` makes `C` uninhabitable (`absurd`); `T Unit` enables it. Avoids two near-duplicate ADTs (used in PS CST, Dhall).
- Or-patterns missing: duplicate branches, or use first-class pattern guards (CPS).
- No "actual vs expected" distinction in type errors; `{ a :: T }` vs `Record (a :: T)` error difference = whole-type mismatch vs missing/extra labels.

---------------------------------------------------------------------
## 9. Smart constructors, refined types, phantom types
```purescript
module SmallInt (SmallInt, zero, one, mkSmall) where   -- constructor NOT exported
newtype SmallInt = SmallInt Int
mkSmall :: Int -> Maybe SmallInt
mkSmall n | n >= 0 && n <= 3 = Just (SmallInt n)
          | otherwise = Nothing
```
- Export type without constructors (`Type`, not `Type(..)`). Gives invariants; internal code can then `unsafeCrashWith` on impossible cases.
- **Phantom types**: type param unused in constructors; use to restrict args, track state (units, validated/unvalidated, file/dir, abs/rel path), or prevent escape (ST region).
```purescript
newtype AttributeKey a = AttributeKey String      -- phantom `a`
attribute :: forall a. Show a => AttributeKey a -> a -> Attribute
width :: AttributeKey Int
-- ("width" := 40) ok; (width := "x") type error
```
- Phantom as proofs: "Ghosts of Departed Proofs" **[link-only]**; indexed monads track world state.
- Boolean blindness: replace `Boolean` flags with meaningful sum types.
- Fairbairn threshold: don't name `map2`, `map3`; `map (map f)` is clearer.

---------------------------------------------------------------------
## 10. Higher-kinded data (HKD) & rows
```purescript
type Person f = ( name :: f String, age :: f Int )          -- row param by functor
type PersonRec = Record (Person Identity-ish/Unlift)         -- type Unlift a = a
type PersonOpt = Record (Person Maybe)                       -- partial form data
type PersonErrs = Record (Person (Compose Maybe ErrType))
```
- Choose f: `Unlift`/`Identity` (plain), `Const Boolean` (flags per field), `Maybe` (optional), `Either e`, `List`, `NonEmpty`, `Function a`, `Op`, `Compose`.
- `Record` (product) vs `Variant` (sum) over the same row: `HKD_Row Record` vs `HKD_Row Variant`. halogen-formless uses `type ErrorType e i o = e` selector types to reuse labels for error/input/output.
- Existential types: hide a type via `forall hidden. ... -> r` continuation + `unsafeCoerce`; prefer pursuit `exists`/`Data.Exists`. Possibly an anti-pattern vs a record of functions.
- GADTs: no direct support; use approximations (Leibniz equality, `Type.Equality.TypeEquals`) **[link-only]**.

---------------------------------------------------------------------
## 11. Type-level programming (Row, Symbol, RowList)
- Modules: `Prim.Row` (`Cons`, `Lacks`, `Nub`, `Union`), `Prim.RowList` (`RowToList`, `Cons`, `Nil`), `Prim.Symbol` (`Append`, `Cons`, `Compare`), `Prim.Int`, `Prim.Ordering`, `Prim.Boolean`, `Type.Proxy`, `Type.Row (type (+))`, `Type.Data.Symbol`, `Heterogeneous.Mapping` (`purescript-heterogeneous`: map/fold over records).
- Type-level functions = type classes with functional dependencies (`| a b -> c`); instances by pattern-matching on type structure; `Row.Cons sym t rest full` splits/ builds rows.
- Use `@Type` visible type applications (0.15) instead of `Proxy` in many places: `g @row1 @row2 ...`.
- Typical RowList recursion:
```purescript
class MapRows (rl :: RL.RowList Type) (i :: Row Type) (o :: Row Type) | rl i -> o
instance MapRows RL.Nil () ()
instance (Row.Cons s a i' i, Row.Cons s' a o' o, MapRows rest i' o') => MapRows (RL.Cons s a rest) i o
```
- Costs: slower compilation; boilerplate. Use `sized-vectors` for length-indexed arrays.
- Records ↔ Variants: `Variant.inj (Proxy :: _ "foo") 1`, `Variant.match`/`case_ # on`, `VariantF` for functors. **[link-only for Variant itself]**

---------------------------------------------------------------------
## 12. Stack safety
- Recursion in tail position (single recursive call as final branch) → compiled to a loop automatically (pure fns). Use accumulator args (`go n 1`).
- Multiple recursive branches / not-last: `tailRec` + `Step`:
```purescript
data Step a b = Loop a | Done b            -- Control.Monad.Rec.Class
factorial n = tailRec go { left: n, acc: 1 } where
  go { left: 1, acc } = Done acc
  go { left, acc } = Loop { left: left - 1, acc: left * acc }
```
- Monadic recursion: `tailRecM :: MonadRec m => (a -> m (Step a b)) -> a -> m b`. Wrap `Step` in the monad.
```purescript
loop 0 = pure (Done unit)
loop n = do log "x"; pure (Loop (n - 1))
main = tailRecM loop 10000
```
- Caveats: boxing overhead; only `MonadRec` types (Effect, Aff, Identity, Trampoline, StateT, ReaderT, ExceptT, Run/Free…); trades stack for heap (heap can still blow: write output in chunks or use `Ref` + `whileE/forE`).
- `purescript-safely`: wrap existing recursive monadic code (`safely`), easiest, highest overhead.
- `Trampoline` (`Control.Monad.Free.Trampoline`): `done a` / `delay \_ -> next`, run with `runTrampoline`. Free-monad based; uses heap.
- `Aff` is already stack-safe. `Effect` loops: `whileE`, `untilE`, `forE`, `foreachE`.
- `foldl` safer than `foldr`; `foldM` not generally stack-safe; use `tailRecM`.
- **Defunctionalization** (manual stack): replace implicit call stack with explicit data (`List a`/`Either`), loop tail-recursively:
```purescript
go stack = case _ of
  Left (Cons h t) -> go (h : stack) (Left t)       -- descend: push
  Left Nil        -> go stack (Right Nil)
  Right acc -> case stack of
    Cons a rest -> go rest (Right (f a : acc))     -- ascend: pop & build
    Nil -> acc
```
- Principles: (1) write simple correct version (e.g. `reverse <<< map f <<< reverse`); (2) write unsafe recursive; (3) make tail-recursive on all branches but one; (4) defunctionalize with explicit step constructors (`Visit`/`Emit` for graph topo-sort); (5) figure out what the stack holds.
- Talk: "Taming the Stack" (Nate Faubion).

---------------------------------------------------------------------
## 13. Debugging
- `Debug` package: `spy "label" x` (returns x, prints), `trace msg \_ -> a`, `traceM "msg"` (works in ANY monad incl. ST/pure). Dev only; unreliable under concurrent Aff; emits `Warn` so you remember to remove it.
```purescript
foo x = spy "x" x + 1
bar = do { traceM ("v=" <> show v); pure v }
let _ = spy "four" 4
```
- Typed holes: `?name` shows expected type + candidate bindings (`?help $ doX c`). Wildcards: `(expr :: _)`; omit signature to get inferred type warning; `_` in signatures.
- `spago build --verbose-errors` (`-v`) for full unification traces.
- Error "Could not match type Effect with Function ..." = missing `do`.
- Minimize FFI crossings; test FFI in REPL/automated tests; browser breakpoints + Debug.Trace.
- `purescript-debugger` exists **[link-only]**.
- Prefer REPL (`spago repl`) for logic experiments (not for Debug demo/warn code).
- Type errors from compile-time: user-defined `Fail`/`Warn` messages: `Text "..."`, `Quote t`, `Beside`, `Above`, `QuoteLabel`.

---------------------------------------------------------------------
## 14. Testing
Conventions: `src/Foo/Bar.purs` ↔ `test/Foo/Bar.purs` module `Test.Foo.Bar`; `spago test`.
### Spec (unit; Aff-based)
```purescript
main = launchAff_ $ runSpec [consoleReporter] do      -- Test.Spec.Runner
  describe "reverse" do
    it "works" do reverse "ab" `shouldEqual` "ba"      -- Test.Spec.Assertions
    pending "todo"
  focus $ describe "only me" ...                       -- or `focus`/`it`
```
- Reporters: `consoleReporter`, `specReporter`, `dotReporter`, `tapReporter`, `xunit`; compose specs: `Spec1.spec; Spec2.spec` under one runner. Also `spec-discovery`, `spec-quickcheck`, `spec-mocha`. `test-unit` is an alt lib.
- Golden tests: store expected output in files.
### Property tests (QuickCheck)
```purescript
quickCheck \(xs :: Array Int) -> reverse (reverse xs) == xs
quickCheck' 1000 \(i :: Int) -> i + 1 == 1 + i
quickCheck \i -> (i + 1 > (i :: Int)) <?> "custom msg"       -- ==? , ===, /=?, <?, <=? give messages
```
- Annotate the type (QuickCheck can't infer): `\(x :: Int) -> ...` or call a typed function.
- Failure prints the **seed**; rerun with `quickCheckWithSeed`; save seeds of fixed bugs. Shrinking in PS QuickCheck: limited (type-directed); Hedgehog-style integrated shrinking n/a.
- `Gen`/`MonadGen`: `chooseInt`, `elements (NEA)`, `oneOf`, `frequency`, `vectorOf n gen`, `arrayOf`, `genString` (Test.QuickCheck.Gen / Data.String.Gen), LCG over `Seed`.
- `Arbitrary a` instance gives `arbitrary :: Gen a`; to avoid overlapping/orphan instances, either newtype or skip the class and use `quickCheckGen do { ... ; pure (prop) }` (`quickCheckGen'`, `quickCheckGenWithSeed`).
- **quickcheck-laws**: check your instances' laws:
```purescript
checkLaws "Box" do
  Data.checkEq (Proxy :: _ (Box A)); Data.checkOrd (Proxy :: _ (Box A))
  Data.checkFunctor (Proxy :: _ Box)
  Control.checkApply (Proxy :: _ Box); Control.checkMonad (Proxy :: _ Box)
```
  (`A`,`B`,`C` filler types; use `*Gen` variants with custom generators.)
- Libraries: StrongCheck (smallCheck exhaustive, statCheck; slower), Jack (Hedgehog-like; broken in 0.12+).
- Policy: **property tests when possible** (round-trip, inverse, idempotence, invariants, oracle, "reverse twice"), then state-machine testing, else unit tests. Exhaustive for finite types (Boolean).
- Pure `TestM` (Identity base) with stub capability instances makes domain logic property-testable.

---------------------------------------------------------------------
## 15. Benchmarking
- `benchotron` (Benchmark.js bindings; Node only; QuickCheck `Gen` for inputs; graphs), `minibench` (quick estimates), `purescript-benchmark` (outdated).
```purescript
main = runSuite [bench]
bench = mkBenchmark
  { slug: "fold", title: "foldr vs foldMap"
  , sizes: [1000, 2000], sizeInterpretation: "array length"
  , inputsPerSize: 1
  , gen: \n -> vectorOf n arbitrary
  , functions: [ benchFn "foldr" (foldr (+) 0), benchFn "foldMap" (ala Additive foldMap) ] }
```
- Need `npm install benchmark` locally. Minibench: `bench \_ -> f x` / `benchWith n`.

---------------------------------------------------------------------
## 16. Parsing, codecs, serialization **(mostly link-only in source)**
- Parser combinators (parsing): `purescript-parsing` (`Text.Parsing.Parser` / now `Parsing`); avoid left recursion (rewrite grammar / use `fix`, `chainl`); `try a <|> b` backtracking caveat (Parsec). Parse at the input boundary into strong types ("parse, don't validate"). `Alt` (`<|>`), `many/some`, `sepBy`.
- Serialization: either **type-class codecs** (`argonaut-*` `EncodeJson/DecodeJson`, `simple-json`, generic deriving) or **handwritten profunctor codecs** (`codec`, `codec-argonaut`: one value serves encode+decode, no orphans, easy per-field control) — author prefers profunctor codecs ("Thoughts on Type Class Codecs"). `tidy-codegen` can generate either.
```purescript
-- codec-argonaut style (one description, both directions)
personCodec = CAR.object "Person" (CAR.record { name: CA.string, age: CA.int })
-- CA.encode personCodec p ; CA.decode personCodec json :: Either CA.JsonDecodeError Person
```
- Type-class codecs problem: one instance per type globally (can't have two encodings; newtype wrappers needed).

---------------------------------------------------------------------
## 17. Misc patterns / structures
- **Zipper**: focus + context for efficient local navigation/modification (`purescript-pointed-list`; cursors for editors; maze, file-system).
- **Optics/Lenses**: nested update boilerplate (`user.config.privacy { x = ..}`) → `Lens'`, `Traversal`, `Prism`, `_Just`; `purescript-profunctor-lenses`; `tidy-codegen-lens` generates; read "Practical Profunctor Lenses & Optics in PureScript" (Honeyman). Use `view`, `set`, `over`, `^.`, `.~`, `%~`; `prop (Proxy :: _ "name")` for record lenses; `use`/`assign`/`modifying` inside MonadState.
- **Recursion schemes** (`matryoshka`): cata/ana/hylo over `Fix f`; F-algebras.
- **Church encoding**: represent data by its fold/visitor (`forall r. (a -> r) -> r -> r`); visitor pattern ≈ Church encoding.
- **Continuation passing / ContT**: de-invert callbacks; `callCC` for early exit.
- **Coroutines/Streams**: `purescript-coroutines` (producers/consumers/transformers over a base monad), `aff-coroutines` for async; `purescript-lazy` (`Lazy`, `defer \_ -> ..`, `force`; memoized thunks; `Data.Lazy`, `Control.Lazy.fix` for knot-tying) — **link/skim only in source**.
- **Hyperfunctions**, Free Boolean Cube, GADTs, Existentials: curiosities (links only).
- **Newtype over function for contravariant/comonad** stuff (CoMonad transformers: CoMonadAsk/Env/Store/Traced) exist; rarely needed.

---------------------------------------------------------------------
## 18. Web/UI architecture (as covered)
- Source treats Halogen/React as **Layer 1 infrastructure**: the same domain logic (`program :: forall m. ...`) runs on Node console and in a browser by swapping the AppM/interpreter. Example projects to imitate: Thomas Honeyman's *Halogen Real World App*, Jonas Buntinx's React Real World App, hdgarrood `MultiPac`, jaspervdj `Beeraffe`, AndrewBrownK `Minesweeper CLI`, `aftok`, `purescript-halogen-formless` (HKD forms).
- Halogen pattern (not detailed in source): components are `H.mkComponent { initialState, render, eval: H.mkEval (H.defaultEval { handleAction = ... }) }` run under `H.hoist`ed AppM: `hoist (runAppM env) rootComponent` where AppM = `ReaderT Env Aff` newtype with `MonadAff`.
- Keyword-arg `H.defaultEval` override style; capability classes for Navigate/ManageUser/etc. implemented on AppM so components stay testable.
- React: `jonasbuntinx/purescript-react-realworld`.

---------------------------------------------------------------------
## 19. Quick decision guide
| Need | Use |
|---|---|
| Entry point | `main :: Effect Unit`; apps use `launchAff_` |
| Async, concurrency, cancel | `Aff`, `forkAff`, `joinFiber`, `bracket`, `parallel` |
| Local mutation in pure fn | `ST` |
| Shared mutable | `Effect.Ref` (in Env of ReaderT) |
| App-wide config/DI | `newtype AppM = ReaderT Env Aff` + capability classes |
| Test domain logic | `TestM = Reader Env` (Identity base), stub instances |
| Small complex local computation | transformer stack / `MaybeT`/`ExceptT` |
| Recoverable failure | `Maybe`/`Either E`/`ExceptT`; validate with `V` |
| Impossible invariants | smart constructors / refined newtypes / phantom types |
| Multiple independent states / interpretable DSL | `Run` (accepts boilerplate) |
| Deep recursion | `tailRec`/`tailRecM`, defunctionalize, `Ref+whileE` |
| Reduce class boilerplate | `Generic`, `derive` |
| Log/debug in pure code | `Debug.spy`/`traceM` (remove before ship) |
| Verify instances | `quickcheck-laws` |
| Property tests | `quickCheck`, `Gen` via `quickCheckGen`, record seeds |
