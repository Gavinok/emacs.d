# PureScript reference (from "PureScript by Example", applicative validation → end)

Covers: Applicative/Traversable/validation, Monad, Effect, ST, Ref, exceptions, React hooks UI, Aff, parallel, FFI, JSON (argonaut), runtime representation, transformers/mtl classes, Alternative, RWS, optparse, canvas, QuickCheck, DSLs (smart constructors, phantom types, Free).
Book targets PureScript 0.15 (ES modules), spago, `Effect` (not old `Eff`).

---
## 1. Functor / Apply / Applicative / Bind / Monad

```purescript
class Functor f where map :: (a -> b) -> f a -> f b            -- <$>
class Functor f <= Apply f where apply :: f (a -> b) -> f a -> f b   -- <*>
class Apply f <= Applicative f where pure :: a -> f a
class Apply m <= Bind m where bind :: m a -> (a -> m b) -> m b       -- >>=
class (Applicative m, Bind m) <= Monad m
```
- `Data.Function.apply` (`$`) ≠ `Apply.apply` (`<*>`). Don't confuse.
- Lift N-ary fn: `f <$> x <*> y <*> z`, or `lift3 f x y z` (`Control.Apply`, lift2..lift5), or **ado**:
```purescript
ado
  a <- x     -- bindings independent of each other (Applicative only)
  b <- y
  in f a b   -- `in`, not final expr/pure
```
- `do` needs Monad; later lines may depend on earlier results. `ado` bindings may NOT depend on each other. `ado` result is final expr after `in` (no `pure`).
- Every Monad is Apply via `ap`; Monad can't run in parallel (sequential dependencies); Applicative can (Aff `parallel`, `V` validation).
- do desugars to `bind m \x -> ...`. Monad laws: left id (`pure x >>= f = f x`), right id (`m >>= pure = m`), assoc.
- Array monad = non-determinism: `do x <- 1 .. 6; y <- 1 .. 6; guard (x+y==n); pure [x,y]` (`guard` from `Control.Alternative`/`Control.MonadPlus`; `Control.Plus (empty)` for failure).
- Maybe monad short-circuits on Nothing; `Either e` short-circuits on first Left (`Left` = error).
- `foldM :: Monad m => (a -> b -> m a) -> a -> List b -> m a` in `Control.Monad`/`Data.Foldable` (works for any Foldable in current libs). `filterM`, `replicateM`, `when`, `unless`, `void`, `forever` live in `Control.Monad`, `Data.Foldable` (`for_`, `traverse_`, `sequence_`).
- `void :: f a -> f Unit` — idiomatic to make `main :: Effect Unit`.
- Common combinator cheats: `for_ xs \x -> ...` (Foldable, discard), `traverse_ f xs`, `for xs \x -> ...` (Traversable, keep results), `Data.Array ((..))` range `1 .. 5`.
- `traverse_ f (Just x)` = run f only if Just: `traverse_ setValue maybeStr`.
- `lmap` (`Data.Bifunctor`) maps over the Left side: `lmap ("ctx: " <> _) eitherVal`.

---
## 2. Applicative validation (`validation` package)

```purescript
import Data.Validation.Semigroup (V, invalid)   -- also Data.Validation.Semiring
import Data.Traversable (traverse)
type Errors = Array String

nonEmpty :: String -> String -> V Errors String
nonEmpty field "" = invalid [ field <> " cannot be empty" ]
nonEmpty _ v      = pure v

validateAddress :: Address -> V Errors Address
validateAddress a = ado
  street <- nonEmpty "Street" a.street
  city   <- nonEmpty "City" a.city
  in address street city a.state
```
- `V e` is Applicative but **not a Monad** (accumulates errors via Semigroup `e`). `Either e` is a Monad but stops at first error. Choose by need.
- Unwrap with `unV :: (e -> r) -> (a -> r) -> V e a -> r`, or `toEither`.
- `traverse validateOne arrayOfThings :: V Errors (Array _)` validates every element and collects ALL errors.
- Optional field: `traverse validate maybeField` (Maybe is Traversable; Nothing → `pure Nothing`).
- Record fields that are PureScript keywords: `pn."type"` access; construct `{ "type": x }`.
- Regex: `Data.String.Regex (Regex, test, regex)`, `Data.String.Regex.Flags (noFlags)`; `regex :: String -> RegexFlags -> Either String Regex`; use `unsafeRegex` from `Data.String.Regex.Unsafe` for literals.

### Traversable
```purescript
class (Functor t, Foldable t) <= Traversable t where
  traverse :: Applicative m => (a -> m b) -> t a -> m (t b)
  sequence :: Applicative m => t (m a) -> m (t a)
```
- `sequence = traverse identity`; `traverse f = sequence <<< map f`. Instance needs Functor + Foldable + one of the two.
- Instances: Array, List, Maybe, Either a, Tuple a, Map k, NonEmpty, Identity, etc.
- `List (Maybe a)` → `Maybe (List a)` via `sequence`. Combining effects in traversal order (left-to-right).
- Custom Tree traversal: `traverse f (Branch l x r) = ado l' <- traverse f l; x' <- f x; r' <- traverse f r; in Branch l' x' r'` (in-order; reorder lines for pre/post-order).
- `derive instance Functor Tree`, `Foldable`, `Traversable` need `derive instance Traversable Tree` along with Functor & Foldable (all derivable; Traversable requires the other two instances declared).
- Parallel: `Control.Parallel (parallel, sequential, parTraverse, parSequence, parSequence_, parTraverse_, parOneOf)`.

---
## 3. Effect

- `Effect a` = native side effects (console, random, exceptions, DOM, Ref, FS). Runtime: a JS function of **zero args**.
- `main :: Effect Unit`. `spago run [--main Mod]` runs it.
- `Effect.Console (log, logShow, warn, error)`; `Effect.Class.Console (log)` is the MonadEffect-generic version (works in Aff / transformer stacks).
- `Effect.Random (random, randomInt)` — `random :: Effect Number` in [0,1).
- Exceptions (`Effect.Exception`):
```purescript
import Effect.Exception (try, throw, throwException, error, message, catchException)
r <- try (readTextFile UTF8 "x.md")   -- Effect (Either Error String)
case r of Right s -> log s; Left e -> log (message e)
throwException (error "empty")        -- or  throw "msg" :: Effect a
```
- Prefer `Maybe`/`Either`/`ExceptT` for domain errors in pure code; `Effect` exceptions only for real JS exceptions/IO.
- `Effect` is a `MonadRec`; use `Control.Monad.Rec.Class (tailRecM)` for deep loops; `for_ (1 .. n)` fine.
- Monadic chaining helpers: `doc <- document =<< window`.
- `Effect.Ref` (global mutable cell): `Ref.new 0`, `Ref.read r`, `Ref.write v r`, `Ref.modify (_ + 1) r` (returns new value), `Ref.modify_`. Use sparingly. Package `refs`.

### ST (local mutation, pure result)
```purescript
import Control.Monad.ST (ST, run, for, foreach, while)   -- ST.run :: (forall r. ST r a) -> a
import Control.Monad.ST.Ref as STRef                       -- new, read, write, modify
sumTo :: Int -> Int
sumTo n = run do
  ref <- STRef.new 0
  for 0 n \i -> void $ STRef.modify (_ + i) ref
  STRef.read ref
```
- `STRef.new :: a -> ST r (STRef r a)`; `modify :: (a -> a) -> STRef r a -> ST r a` (fn FIRST, ref LAST); `write :: a -> STRef r a -> ST r a`.
- Rank-N `forall r.` in `run` prevents ref escaping; function type `forall r. ... -> ST r a` for helpers.
- Inlining `run do ...` lets compiler emit a plain `var`; compiles to loops with `for`/`foreach`/`while` → efficient JS.
- `Data.Array.ST` (STArray, `thaw`, `unsafeFreeze`, `withArray`, `peek`, `poke`, `push`) for array mutation.

---
## 4. Aff (async) — packages `aff`, `affjax`, `affjax-web`/`affjax-node`, `node-fs-aff`, `parallel`, `aff-promise`
```purescript
import Effect.Aff (Aff, launchAff_, attempt, delay, Milliseconds(..), try, catchError, forkAff, joinFiber, killFiber, bracket, finally, makeAff, runAff_, supervise)
main :: Effect Unit
main = launchAff_ do
  r <- attempt (copyFile "a" "b")      -- Aff (Either Error a)
  case r of Left e -> log (message e); Right _ -> pure unit
```
- Aff does not run until launched: `launchAff_ :: Aff a -> Effect Unit`, `launchAff`(returns Fiber), `runAff_ (callback :: Either Error a -> Effect Unit)`. `main` must be `Effect`, so wrap.
- In REPL also use `launchAff_`.
- `Aff` is a MonadEffect: `liftEffect :: Effect a -> Aff a` (Effect.Class). `log` from `Effect.Class.Console` works directly.
- Errors: `throwError (error "x")` (Control.Monad.Error.Class), `attempt`, `try`, `catchError`. Aff errors are `Error` (JS exceptions).
- `Milliseconds 10.0` newtype for `delay`/timeouts.
- Parallelism (via `Parallel` class: `Aff` ⇄ `ParAff`):
```purescript
import Control.Parallel (parTraverse, parSequence_, parOneOf, parallel, sequential)
res <- parTraverse getUrl urls        -- like traverse but concurrent
parSequence_ (replicate 100 (delay (Milliseconds 10.0)))
sequential (f <$> parallel a1 <*> parallel a2)   -- manual
```
- Timeout idiom: `parOneOf [Just <$> req, Nothing <$ delay (Milliseconds ms)]` (first to finish wins, other cancelled).
- Affjax:
```purescript
import Affjax.Node as AN        -- or Affjax.Web as AW in browser
import Affjax.ResponseFormat as RF
res <- AN.get RF.string url     -- Aff (Either Affjax.Error (Response String))
case res of Left err -> AN.printError err ; Right r -> r.body
```
- Node FS: `Node.FS.Aff (readTextFile, writeTextFile)`, `Node.Encoding (Encoding(..))` (UTF8), `Node.Path (FilePath)`.
- Node-only note: affjax-node needs `xhr2` npm in older versions.
- Prefer Aff-based APIs over Node.FS.Sync / Async-callback versions.
- Do NOT use `traverse` expecting concurrency — it's sequential; use `parTraverse`.

---
## 5. FFI (JavaScript) — most important conventions

### Files & ES modules (0.15+)
- `src/Foo/Bar.purs` ↔ `src/Foo/Bar.js` (same dir, same name, `.js`). One foreign JS module per PureScript module.
- Use ES `export` (not `exports.x =` / CommonJS):
```purescript
module Foo.Bar where
foreign import square :: Number -> Number
foreign import data Handle :: Type            -- opaque foreign type
foreign import data Container :: Type -> Type
```
```js
export const square = n => n * n;
```
- Every `foreign import` name must be exported by the `.js` with the same name. Exporting with other names (e.g. `_encodeURIComponent = encodeURIComponent`) is fine.
- JS can import other npm/ES modules at top of the `.js`: `import fs from "fs";`.
- Foreign JS must not import compiled PureScript modules' internal details (`Data_Maybe.Just.create`) — brittle; pass constructors in instead.
- Use arrow functions freely in own FFI code (library authors may keep ES5-style for old browsers).

### Curried by default
PureScript functions are 1-arg curried:
```js
export const diagonal = w => h => Math.sqrt(w*w + h*h);
```
```purescript
foreign import diagonal :: Number -> Number -> Number
```
### Uncurried (`Data.Function.Uncurried`)
```purescript
foreign import diagonalU :: Fn2 Number Number Number   -- JS: export const diagonalU = (w, h) => ...
x = runFn2 diagonalU 3.0 4.0
f = mkFn2 \a b -> a + b          -- make uncurried from PS; fully applied runFnN/mkFnN are inlined
```
`Fn0`..`Fn10`, `runFn1..10`, `mkFn1..10`. Use for wrapping existing multi-arg JS APIs / perf.

### Effects: zero-arg thunk
```js
export const log = msg => () => console.log(msg);       // String -> Effect Unit
export const getItem = k => () => window.localStorage.getItem(k);
export const random = Math.random;                      // Effect Number (the fn itself)
```
```purescript
foreign import log :: String -> Effect Unit
```
- Forgetting the final `() =>` makes it a pure value — a classic bug (runs at definition time / never when expected).
- Uncurried effect wrappers: `Effect.Uncurried (EffectFn1..EffectFn10, runEffectFn1.., mkEffectFn1..)`:
```purescript
foreign import diagonalLog :: EffectFn2 Number Number Number  -- JS: (w, h) => { ...; return r; }  (NO extra () => needed)
x <- runEffectFn2 diagonalLog 3.0 4.0
```
- `EffectFn` JS is a plain multi-arg function that performs effects directly when called (no thunk wrapper).
- Callbacks passed from PS: `(a -> Effect Unit)` arrives as `a => () => ...` curried-thunk; call it `cb(x)()`. Use `mkEffectFn1` on the PS side (`EffectFn1 a Unit`) so JS can call `cb(x)` directly.

### Promises → Aff (`aff-promise`)
```purescript
import Control.Promise (Promise, toAffE)
foreign import sleepImpl :: Int -> Effect (Promise Unit)
sleep :: Int -> Aff Unit
sleep = sleepImpl >>> toAffE
```
```js
export const sleepImpl = ms => () => new Promise(r => setTimeout(r, ms));  // return Promise from an Effect thunk
```
Promise must be created inside the thunk (otherwise it starts eagerly, once). Pass args curried, then `()`.
Alternative: `makeAff` in PS for callback APIs: `makeAff \cb -> do ...; pure nonCanceler`.

### Types that cross as-is
| PureScript | JS |
|---|---|
| Boolean/String/Number | same |
| Int | number (32-bit integer) |
| Array a | Array |
| Record | Object (labels = keys; `Record` keys are strings) |
| Unit | `undefined` recommended |
| newtype | same as wrapped type |
| Effect a | `() => a` |
| function | curried 1-arg function |
| data (ADT) | opaque object w/ `value0..` — don't rely on it |
| type-class constrained fn | extra leading **dictionary arg** |
- No PureScript expression of type Boolean/Int/Number/String/Array/Record is ever null/undefined. FFI code must guarantee that.
- ADT runtime: `data T = A | B x` → classes with `.value` (nullary) / `.create` (curried) and fields `value0, value1…` — avoid depending on it.
- Names: JS keywords escaped `$$null`; `foo'` → `foo$prime`. Provide alphanumeric names for operators used from JS.
- Calling PS from JS: `import { gcd } from "./output/Test/index.js"; gcd(15)(20)`. Constrained functions need dictionary: `shout(showNumber)(42)`.

### Handling Maybe/null/undefined in FFI — pass constructors
```js
export const maybeHeadImpl = just => nothing => arr => arr.length ? just(arr[0]) : nothing;
```
```purescript
foreign import maybeHeadImpl :: forall a. (forall x. x -> Maybe x) -> (forall x. Maybe x) -> Array a -> Maybe a
maybeHead :: forall a. Array a -> Maybe a
maybeHead = maybeHeadImpl Just Nothing
```
- The rank-2 (`forall x.`) types stop callers passing wrong stand-ins. Name FFI wrappers `fooImpl`/`_foo`, don't export Impl; export a typed wrapper.
- `Data.Nullable (Nullable, toMaybe, toNullable, null, notNull)` for JS null; `Data.Maybe` via `toMaybe`. `Undefined` can be a custom foreign type + `isUndefined` check; or use `Data.Undefined.NoProblem` (`Opt`, `opt`) from `undefined-is-not-a-problem` package.
- Keep foreign functions tiny; put logic in PureScript.
- Throwing JS errors from "pure" FFI is allowed but name it `unsafeX`.

### Passing type-class methods into FFI
```js
export const boldImpl = show => x => show(x).toUpperCase() + "!!!";
```
```purescript
foreign import boldImpl :: forall a. (a -> String) -> a -> String
bold :: forall a. Show a => a -> String
bold = boldImpl show        -- multi-arg: showEqualityImpl eq show
```

### Foreign data: opaque types & kinds
```purescript
foreign import data Undefined :: Type -> Type
foreign import isUndefined :: forall a. Undefined a -> Boolean
```
- `foreign import data X :: Type` declares opaque type; give kind signature (`Type`, `Type -> Type`, `Row Type -> Type`…).
- Unsafe coercion: `Unsafe.Coerce (unsafeCoerce)` — escape hatch, use only with validated data.
- `Foreign` (`Foreign`, `Foreign.Index`, `readString`, `readInt`, `readArray`, `readProp`/`index`, `unsafeFromForeign`) in `foreign` package for dynamic data; runs in `F`/`Except`: `runExcept (readString f)`. For JSON prefer argonaut/`simple-json`.
- Typical DOM packages: `web-dom`, `web-html`, `web-events`, `web-storage`; `Web.HTML (window)`, `Web.HTML.Window (document, localStorage)`, `Web.Storage.Storage (getItem, setItem)` — prefer over hand-rolled FFI.

### Safe JSON-boundary pattern
Return `Json` from FFI and decode in PureScript so bugs in JS are caught:
```purescript
foreign import sumsJson :: Array Int -> Json
sums :: Array Int -> Either JsonDecodeError (Array Int)
sums = sumsJson >>> decodeJson
```
Use `encodeJson` → FFI(Json->Json) → `decodeJson` to pass Map/Set/ADTs (JS: `new Map(j)`, `Array.from(m)`).

---
## 6. JSON — argonaut (`argonaut`, `argonaut-codecs`, `argonaut-core`, `argonaut-generic`)
```purescript
import Data.Argonaut (Json, class EncodeJson, class DecodeJson, encodeJson, decodeJson, stringify, jsonParser, JsonDecodeError, printJsonDecodeError)
jsonParser :: String -> Either String Json
decodeJson :: DecodeJson a => Json -> Either JsonDecodeError a
encodeJson :: EncodeJson a => a -> Json
stringify :: Json -> String                -- also: stringifyWithIndent 2
```
- Built-in instances: Int, Number, String, Boolean, Array, Maybe (null), Tuple, Either, Map, Set, records, Unit, NonEmptyArray, etc. Records of encodable fields work automatically.
- Derive generically (data types):
```purescript
import Data.Generic.Rep (class Generic)
import Data.Argonaut.Encode.Generic (genericEncodeJson)
import Data.Argonaut.Decode.Generic (genericDecodeJson)
derive instance Generic PhoneType _
instance EncodeJson PhoneType where encodeJson = genericEncodeJson
instance DecodeJson PhoneType where decodeJson = genericDecodeJson
```
(Missing `EncodeJson` instance → "No type class instance Data.Argonaut.Encode.Class.EncodeJson X".)
- Chain with Either do + context via `lmap`:
```purescript
processItem :: Json -> Either String Person
processItem item = do
  s <- lmap ("not string: " <> _) (decodeJson item)  -- JsonDecodeError → use printJsonDecodeError if you need String
  j <- lmap ("bad json: " <> _) (jsonParser s)
  lmap ("bad person: " <> _) (decodeJson j)
```
(In current argonaut `decodeJson` error type is `JsonDecodeError`; book shows Strings — convert with `printJsonDecodeError`.)
- Fallback decoding: `decodeJson j <|> ...` (`Control.Alt`) e.g. IntOrString: `(IntOrString_Int <$> decodeJson j) <|> (IntOrString_String <$> decodeJson j)`.
- Custom instance for orphan-prone types: wrap in a newtype (avoid orphan instance); `deriving newtype`.
- Field access helpers: `Data.Argonaut.Decode.Combinators ((.:), (.:?))`, `Data.Argonaut.Encode.Combinators ((:=), (~>))`, `Data.Argonaut.Core (jsonNull)`.
- Alternative codec libs: `codec-argonaut` (Data.Codec.Argonaut — bidirectional codecs `CA.object "Name" (CAR.record {...})`), `simple-json` (`readJSON`, `writeJSON`, row-type driven). Choose one per project.

---
## 7. Type classes advanced bits used in this part
- Multi-param + fundeps: `class MonadState s m | m -> s`, `class (Monad m, Applicative f) <= Parallel f m | m -> f, f -> m`.
- Superclass syntax: `class Superclass a <= Sub a`.
- Constraint at runtime = dictionary argument (matters for FFI).
- Instance syntax 0.15: `instance Show Foo where show = ...` (no instance name needed); `derive instance Eq Foo`; `derive instance Generic Foo _`; `derive newtype instance ...`.
- Orphan instances disallowed: wrap in your own newtype.
- Type annotation to fix ambiguous types: `(x :: Array Int)` or helper `ints :: Array Int -> Array Int; ints = identity`.

---
## 8. Monad transformers (`transformers`, `mtl`-style classes)

Packages: `transformers`, `identity`, `tuples`. Imports:
```purescript
import Control.Monad.State (State, StateT, get, put, gets, modify, modify_, evalState, execState, runState, evalStateT, execStateT, runStateT)
import Control.Monad.Reader (Reader, ReaderT, ask, asks, local, runReader, runReaderT)
import Control.Monad.Writer (Writer, WriterT, tell, runWriter, execWriter, runWriterT, execWriterT)
import Control.Monad.Except (ExceptT, runExceptT, throwError, catchError, except, withExceptT)
import Control.Monad.RWS (RWS, RWST, runRWS, RWSResult(..), evalRWS, execRWS)
import Control.Monad.Trans.Class (lift)
import Data.Identity (Identity)  -- unwrap via Data.Newtype (unwrap)
```
(Exact modules: `Control.Monad.State.Trans`, `.Class`, etc.; the umbrella `Control.Monad.State` re-exports both.)

| Monad | meaning | run |
|---|---|---|
| `State s a` | mutable state | `runState m s0 :: Tuple a s`; `evalState` (value), `execState` (final state) |
| `Reader r a` | read-only config | `runReader m r`; `ask`, `asks f`, `local f m` |
| `Writer w a` (w Monoid) | accumulate log | `runWriter m :: Tuple a w`; `execWriter` (log only); `tell w` |
| `ExceptT e m a` | pure errors | `runExceptT m :: m (Either e a)` |
| `RWS r w s a` | Reader+Writer+State | `runRWS m r s :: RWSResult s a w` (note order: state, result, writer) |

- `State s = StateT s Identity` etc. Each non-T monad is the transformer over `Identity`.
- Kind: `StateT :: Type -> (Type -> Type) -> Type -> Type` (state, base monad, result).
- Transformer base is `Effect`/`Aff` if real effects needed, else `Identity`: `type App = ReaderT Env (StateT S Effect)`.
- `lift :: m a -> t m a`; for Effect/Aff base use `liftEffect`/`liftAff` (MonadEffect/MonadAff) — works through any stack, no manual lifts.
- **Use the type classes, not `lift`**: `MonadState s m`, `MonadReader r m`, `MonadWriter w m`, `MonadError e m`, `MonadEffect m`, `MonadThrow`, `MonadAsk`. With a concrete stack containing the transformer, `get/put/tell/ask/throwError` work without lift. Write polymorphic code:
```purescript
tick :: forall m. MonadState Int m => m Unit
tick = modify_ (_ + 1)
```
- Stack ORDER matters semantically:
  - `ExceptT e (Writer w)`: log kept up to the error even on failure.
  - `WriterT w (ExceptT e m)`: on error the log is lost (result is just `Left`).
  - `StateT s (Either e)` vs `ExceptT e (State s)`: whether state rolls back on error. Run handlers in order outer→inner: `runExceptT $ runWriterT $ runStateT m s0` then `unwrap` for Identity.
- Parser stack example: `type Parser = StateT String (WriterT Log (ExceptT Errors Identity))`; run: `unwrap $ runExceptT $ runWriterT $ runStateT p s`.
- `ExceptT` vs `Effect` exceptions: ExceptT = pure data errors of any type e; Effect `throwException` = real JS `Error`s only.
- `ExceptT` constructors: `except :: Either e a -> ExceptT e m a`, `ExceptT (pure (Left e))`, `liftEither`.
- Newtype-derive a custom app monad:
```purescript
newtype App a = App (ReaderT Env (ExceptT Err Aff) a)
derive newtype instance Functor App
derive newtype instance Apply App
derive newtype instance Applicative App
derive newtype instance Bind App
derive newtype instance Monad App
derive newtype instance MonadEffect App
derive newtype instance MonadAff App
derive newtype instance MonadAsk Env App
derive newtype instance MonadThrow Err App
derive newtype instance MonadError Err App
```
- `Data.Newtype (class Newtype, unwrap, wrap, over, under)`; `derive instance Newtype Foo _`.
- State in records w/ newtype game state: pattern-match `GameState s <- get`; update `put $ GameState s { field = new }`; nested update `s { addr { city = x } }` (record update syntax uses `=`).
- `traverse_`/`for_` inside State/Writer is the idiomatic loop (`traverse_ (\n -> modify (_ + n)) xs`).
- Writer monoids: `Array String`, `List String`, `Additive Int` (`Data.Monoid.Additive`), `Disj Boolean`, `Conj`, `First`, `Last`. `tell [msg]` for arrays.
- `Maybe` as Reader+Maybe: `ReaderT r Maybe`; `MaybeT` in `Control.Monad.Maybe.Trans`.
- Performance: deep monadic loops in transformers need `MonadRec` (`tailRecM`, `Control.Monad.Rec.Class`, `Step(Loop, Done)`) to avoid stack overflow; `forever`, `whileM`.

### Alternative / MonadPlus / parsing
```purescript
class Functor f <= Alt f where alt :: f a -> f a -> f a     -- <|>
class Alt f <= Plus f where empty :: f a
class (Applicative f, Plus f) <= Alternative f
guard :: Alternative m => Boolean -> m Unit
many, some :: Alternative f => Lazy (f (Array a)) => f a -> f (Array a)   -- Data.Array / Data.List
```
- `Control.Alt ((<|>))`, `Control.Plus (empty)`, `Control.Alternative (guard)`.
- `ExceptT e` is Alternative iff `Monoid e` (errors concatenated); that's why `Array String` errors.
- `a <|> b` backtracks; `many` can loop forever if parser may succeed without consuming input.
- For real parsing, use `parsing` package (`Text.Parsing.Parser` / `Parsing`, `StringParser`) rather than hand-rolled stacks.

---
## 9. CLI (optparse) — applicative style
```purescript
import Options.Applicative as OP
env = gameEnv <$> OP.strOption (OP.long "player" <> OP.short 'p' <> OP.metavar "NAME" <> OP.help "...")
              <*> OP.switch (OP.long "debug" <> OP.short 'd')
main = OP.customExecParser (OP.prefs OP.showHelpOnEmpty) (OP.info (env <**> OP.helper) (OP.fullDesc <> OP.progDesc "..."))
         >>= runGame
```
Adding an option = add `<*>` arg. Mods are Monoids (`<>` or `fold [...]`). `spago run -a "-p Phil"` to pass args.
Node readline: `Node.ReadLine (createConsoleInterface, noCompletion, setPrompt, prompt, setLineHandler)`.

---
## 10. Browser/UI (react-basic-hooks) quick facts
```purescript
import React.Basic.Hooks as R
import React.Basic.Hooks (Component, component, useState, (/\), JSX)
import React.Basic.DOM as D
import React.Basic.DOM.Events (targetValue, preventDefault, capture_)
import React.Basic.Events (handler, handler_)
mkApp :: Component {}
mkApp = component "App" \props -> R.do          -- qualified do (R.do) for hooks
  name /\ setName <- useState ""                -- setName :: (s -> s) -> Effect Unit
  pure $ D.input { value: name, onChange: handler targetValue (traverse_ \v -> setName \_ -> v) }
```
- `D.div { className: "x", children: [...] }`, `D.div_ [..]` (no attrs), `D.text "..."`.
- Qualified do needs the module to expose `bind`, `discard`, `pure` accordingly (`R.do`).
- Start: `window >>> document >>> getElementById "container" (toNonElementParentNode doc)`; handle Maybe; `D.render (element app {}) container` (Nothing case: `throw`).
- Build: `spago build` then bundler (parcel/esbuild): `spago bundle-app`/`bundle` (`spago bundle --outfile` in newer spago).
- Other UI libs: Halogen (type-safe, components with `H.mkComponent`), thermite, deku.
- Effect-lifted record update: `setPerson _ { firstName = s }`; nested `_ { homeAddress { street = s } }`.

---
## 11. Canvas (`canvas`, `refs`)
```purescript
import Graphics.Canvas (getCanvasElementById, getContext2D, setFillStyle, fillPath, rect, arc, moveTo, lineTo, closePath, strokePath, withContext, translate, rotate, scale)
main = do
  mcanvas <- getCanvasElementById "canvas"
  case mcanvas of
    Nothing -> throw "no canvas"
    Just canvas -> do
      ctx <- getContext2D canvas
      setFillStyle ctx "#00F"
      fillPath ctx $ rect ctx { x: 250.0, y: 250.0, width: 100.0, height: 100.0 }
```
- `unsafePartial do Just c <- ...` is a shortcut (partial pattern) — avoid in production.
- fillPath/strokePath take ctx + an Effect building the path (`moveTo`, `lineTo`, `closePath`, `arc`, `rect`).
- `arc` record: `{ x, y, radius, start, end, useCounterClockwise }` (newer versions require all fields); `Math.tau` / `Data.Number (pi)`.
- Transform actions post-multiply → effects apply in reverse order of calls. `withContext ctx action` = save/restore.
- Row polymorphism: `translate :: forall r. Number -> Number -> { x :: Number, y :: Number | r } -> {...| r}`; record update `shape { x = shape.x + dx }`.
- Interpretation pattern: generic over monad: `lsystem :: forall a m s. Monad m => Array a -> (a -> Array a) -> (s -> a -> m s) -> Int -> s -> m s` using `foldM` + `concatMap`. Separate data from interpretation.
- Global click-state via `Ref`: `Ref.new 0`, `Ref.modify`.
- `drawing` package: scene as data then render.

---
## 12. Testing — QuickCheck & test layout
- spago: tests live in `test/Main.purs` (module `Test.Main`, `main :: Effect Unit`), run `spago test`. Add `quickcheck` (and `spec`, `spec-discovery`, `spec-quickcheck` for specs) to `test` deps.
- Properties are functions to `Boolean`/`Result`; args are generated by `Arbitrary`:
```purescript
import Test.QuickCheck (quickCheck, (<?>), (===), quickCheck', quickCheckPure, Result)
main = do
  quickCheck \xs ys -> eq (merge (sort xs) (sort ys)) (sort (xs <> ys))
  quickCheck \(xs :: Array Int) -> reverse (reverse xs) === xs      -- === gives diff message
  quickCheck' 1000 \n -> n + 0 == (n :: Int)                         -- n iterations
```
- `quickCheck` default 100 tests; failing test raises exception (nonzero exit) and prints seed.
- Error message: `cond <?> "msg"`; `a === b` auto-explains mismatch (needs `Eq` + `Show`); `a /== b`; `<?>` precedence: wrap with `let`/parens.
- Ambiguous types → "No type class instance Arbitrary t0": fix with annotation `(xs :: Array Int)` (ScopedTypeVariables-style pattern annotations work in lambda binders) or identity helper `ints :: Array Int -> Array Int; ints = identity`.
- Custom Arbitrary via Gen (Monad/Applicative):
```purescript
import Test.QuickCheck.Arbitrary (class Arbitrary, class Coarbitrary, arbitrary, coarbitrary)
import Test.QuickCheck.Gen (Gen, elements, oneOf, arrayOf, chooseInt, frequency, suchThat, vectorOf, listOf)
newtype Sorted a = Sorted (Array a)
instance (Arbitrary a, Ord a) => Arbitrary (Sorted a) where arbitrary = map (Sorted <<< sort) arbitrary
instance Arbitrary Color where arbitrary = elements (NEA.cons' Red [Green, Blue])   -- elements takes NonEmpty
```
- `oneOf :: NonEmpty Array (Gen a) -> Gen a`; `elements :: NonEmpty Array a -> Gen a` (newer versions use `Data.NonEmpty ((:|))`: `elements (x :| [y,z])`).
- Use newtypes to constrain generators (Sorted, Byte, Lowercase string) instead of filtering with `suchThat`/`==>`-style discard; that communicates intent and keeps test efficient.
- Generated functions: `Arbitrary (a -> b)` needs `Coarbitrary a`; write `coarbitrary Leaf = id; coarbitrary (Branch l a r) = coarbitrary l <<< coarbitrary a <<< coarbitrary r`.
- Pure runner: `quickCheckPure (mkSeed 12345) 10 prop :: List Result` (`Test.QuickCheck.LCG (mkSeed)`); `Success` constructor; useful for REPL/pure random data (`randomSample`, `sample`, `evalGen`).
- Test laws: `Test.QuickCheck.Laws.Data.*` (`checkEq`, `checkOrd`, `checkMonoid`, `checkFunctor` ...) in `quickcheck-laws`.
- Good property forms: round-trip (`decode (encode x) == Right x`), idempotence, oracle (compare vs. simple implementation), invariants (sortedness), algebraic laws (associativity).
- Unit/spec tests: `purescript-spec` — `describe`/`it`, `shouldEqual` (`Test.Spec.Assertions`), `runSpec [consoleReporter] spec` inside `launchAff_`.

---
## 13. DSL techniques
1. **Smart constructors**: hide data constructors in export list, export only validated builders.
   Export list forms: `module M (Type, Type(..), fn, class C, (:=)) where` — `Type` (abstract) vs `Type(..)` (with constructors). Operators exported in parens `(:=)`; `infix 4 attribute as :=`.
2. **Newtype keys** for names: `newtype AttributeKey a = AttributeKey String` with constructor hidden.
3. **Phantom types**: type parameter unused on RHS, constrains usage:
```purescript
newtype AttributeKey a = AttributeKey String
width :: AttributeKey Int
attribute :: forall a. IsValue a => AttributeKey a -> a -> Attribute
```
   Type-level booleans: `data True; data False` (empty data decls, no constructors).
4. **Free monad** (`free`): turn a Functor of instructions into a Monad; interpret separately.
```purescript
import Control.Monad.Free (Free, liftF, runFreeM, foldFree)
data CmdF a = Say String a | Ask (String -> a)
derive instance Functor CmdF
type Cmd = Free CmdF
say :: String -> Cmd Unit
say s = liftF (Say s unit)
ask' :: Cmd String
ask' = liftF (Ask identity)       -- continuation field `(X -> a)`: functor maps by composition
-- interpret into any MonadRec m:
run :: forall m. MonadRec m => ... ; runFreeM step prog   where step :: CmdF (Cmd a) -> m (Cmd a)
-- or natural transformation: foldFree (nat :: CmdF ~> m)
```
   - Each constructor's last field is "rest of the computation" (`a`), or `(Result -> a)` to return a value.
   - Hide the `Free` alias behind a `newtype` to avoid leaking (`derive newtype instance Monad Content`).
   - Interpretation monad can be a stack, e.g. `WriterT String (State Int)` for output + fresh-name counter.
   - `runFree` for pure step fn, `runFreeM` for monadic interpretation (needs `MonadRec`), `foldFree` with natural transformation `~>` (`Data.NaturalTransformation`).
5. Row polymorphism + records for options/props.
6. Applicative DSLs (optparse, validation, ado) — independent pieces composed with `<*>`.

---
## 14. Pitfalls / gotchas checklist
- `ado` ≠ `do`: no dependence between bindings; final line is `in expr`.
- `V` has no Monad instance; don't `do`-bind it, use `ado`/`<$>/<*>`/`traverse`.
- `traverse`/`for` in `Aff` is sequential; use `parTraverse` for concurrency.
- Aff doesn't execute unless `launchAff_`'d; REPL too.
- FFI Effect: forgetting `() =>` thunk; Promise created outside thunk; returning `null`/`undefined` where PS type disallows it; mismatch Int vs Number (JS can't tell, PS `Int` must be integer).
- FFI with ES modules (0.15): `export const`, not `exports.`; JS file must sit next to `.purs`; spago watch needs rebuild when `.js` changes.
- Don't hand-construct ADTs in JS; pass `Just`/`Nothing` (rank-2 typed) or use `Nullable`/`Json`.
- `STRef.modify f ref`: function first. `Ref.modify` similarly returns the new value; use `modify_` when ignoring.
- `ST.run` needs rank-N: write `run do ...` inline or `forall r. ST r a` helper; don't store refs outside.
- Transformer stacks: the order of `runXT` calls is inside-out reverse of the type nesting; effect interplay (state/log rollback) depends on order.
- Prefer polymorphic constraints (`MonadState`, `MonadError`…) or `derive newtype` app monad over manual `lift`.
- `many`/`some` need `Lazy` instance and can diverge with non-consuming parsers.
- Orphan instances forbidden → wrap in newtype.
- QuickCheck: ambiguous type vars need annotation; sorted/valid-input preconditions → custom newtype Arbitrary.
- `Data.Array.head`, `Data.Array.index (!!)`, `fromJust`: prefer Maybe handling; `unsafePartial` only for known-safe spots (examples/tests).
- Record field names that are reserved words (`type`, `class`, `data`) must be quoted: `{ "type": x }`, `r."type"`; use `_class` etc. for helper names.
- Show instances for records print `{ a: 1 }`; `genericShow` yields `(Branch Leaf 8 Leaf)`.
- Foreign JS `Fn`/`EffectFn` only inline when fully applied; partial application still works but slower.
- argonaut decode failure is a value (`Left`); always handle — never `unsafePartial fromRight`.
- React/hooks UI: keep state updates as functions `setX \s -> s {...}`; store derived validation in render (pure).
- Use `Effect.Class (liftEffect)` and `Effect.Class.Console (log)` in Aff/transformer code; `Effect.Console.log` is only for plain `Effect`.
