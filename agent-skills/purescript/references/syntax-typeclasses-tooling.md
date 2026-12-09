# PureScript Reference for AI Agents (distilled from Jordan Martinez's PureScript Reference)
Items tagged [modern] are from current ecosystem knowledge (the source dumps cover legacy spago/purs 0.15.x).

## 1. FP philosophy (what shapes code you write)
- Compose small pure functions and small types. Pure = total, deterministic, no hidden effects/state/exceptions. `main :: Effect Unit` is the impure edge.
- Data is immutable + persistent (structural sharing). "Mutation" = build a new value.
- PureScript is STRICT (Haskell is lazy). Laziness = thunk `Unit -> a`, force with `t unit`. Ported Haskell libs may perform differently.
- Loops = recursion with accumulator (self tail calls are optimized to loops). For non-trivial recursion use `Control.Monad.Rec.Class` (`tailRec`, `tailRecM`, `Loop`/`Done`) to stay stack-safe; deep `bind` chains in `Effect`/`Aff` are fine, in `State`/`Maybe` use MonadRec.
- Short-circuit = return early via Maybe/Either monads (`do` stops at first Nothing/Left).
- Equational reasoning: replace LHS with RHS; refactor via laws, e.g. `map f (map g x) == map (f <<< g) x`; fuse traversals.
- ADTs: product = AND (`Tuple a b`, record), sum = OR (`Either a b`, `data` with `|`), exponent = function. `These a b = This a | That b | Both a b`.
- Core boxes: `Maybe` (replaces null; ~ `Either Unit a`), `Either` (error w/ info), `Tuple`, `List`, tree. `Void` = no values (`absurd :: Void -> a`); `Unit` = one value (`unit`), used for "side-effect/no info" and thunks.
- Records = open/closed nested tuples; `Variant` (purescript-variant) = open/closed nested Either. Prefer Record over Tuple, Variant over nested Either for perf/readability.
- For any new type ask: how to Produce / Transform / Consume it.
- Type classes encode math concepts; compiler can't check laws -> test with `purescript-quickcheck-laws`. Say "type X has an instance", not "X is a Monad".
- Dual = flip arrows (Monad <-> Comonad, Functor <-> Contravariant by arg direction).
- Constraints desugar to dictionary arguments at runtime. Avoid `Default`-style classes; use `Monoid`/`mempty`. Lawless classes exist for compiler magic (`Partial`, `Coercible`, `Warn`, `Fail`, `Prim.Symbol.*`).
- Array is the default sequence (JS-backed); `List` is for recursion-friendly code.
- Granular type classes (Apply vs Applicative, Bind vs Monad) are intentional: each constrains what a function can do (principle of least power).

## 2. Build tools
### Roles
- `purs` compiler (formerly `psc`): `.purs` -> `output/` (ES modules since 0.15.0; `purs bundle` removed -> use esbuild/webpack/parcel).
- `spago`: package manager + build tool (wraps purs). Legacy: Haskell spago <=0.21 with `spago.dhall`+`packages.dhall`. Current: PureScript spago (0.93+, npm `spago`) with `spago.yaml`. [modern]
- Bower/Pulp: deprecated; Bower registry closed. Don't use.
- `purs-tidy` formatter (Nate Faubion; alt: purty). `psa` pretty/filterable warnings (promote to errors in CI). `purs-backend-es` optimizing backend (CoreFn -> optimized ES; production only; inlining, DCE).
- npm provides: `purescript`, `spago`, `esbuild`, `purs-tidy`, `purs-backend-es`, `purescript-psa`; also npm deps for FFI libs (spago does NOT install JS deps).

### Package sets vs registry
- Package set = immutable, verified snapshot (name -> repo, tag, deps) that all compile together with a given purs version. Deps listed by name only, no versions.
- Registry (purescript/registry) = versioned packages with ranges (solver mode). Spago supports both; package set is the default workflow.
- Override/add: git/local packages via `extraPackages`.

### spago.yaml [modern]
```yaml
package:
  name: my-app
  dependencies: [prelude, effect, console, arrays, maybe]
  test:
    main: Test.Main
    dependencies: [spec, spec-node]
workspace:
  packageSet:
    registry: 65.0.0        # package set version
  extraPackages:
    my-lib: { git: "https://github.com/x/y.git", ref: "v1.0.0" }
```
- Version solver alternative: `workspace: { packageSet: ... }` omitted + `dependencies: [{ prelude: ">=6.0.0 <7.0.0" }]`.
- Mono-repo: workspace root + multiple `spago.yaml` packages (`-p pkg`).
- Add `run`/`bundle` config: `package.bundle: { module: Main, outfile: index.js, platform: node|browser, type: app|module, minify: true }`.

### Commands [modern]
```
spago init                # new project (spago.yaml, src/Main.purs, test/Test/Main.purs)
spago install <pkg>       # add dep to spago.yaml
spago build [--watch]     # compile; watch re-builds on change
spago run [-m Main] -- args
spago test                # runs package.test.main
spago bundle --bundle-type app --platform browser|node --outfile index.js   # uses esbuild
spago repl                # REPL
spago docs --open         # local HTML docs
spago ls packages|deps    # list
spago upgrade             # bump package set
spago uninstall <pkg>
```
- Legacy equivalents: `spago install`, `spago build --watch`, `spago bundle-app`, `spago test`, `spago repl`, `spago docs`, `spago upgrade-set`.
- Typical layout: `src/` (Main.purs, modules mirror path), `test/Test/Main.purs`, `output/` (generated, gitignore), `.spago/`, `spago.yaml`, `package.json`.
- Run compiled output: `node -e "import('./output/Main/index.js').then(m=>m.main())"` or `spago run`.

### Formatting & warnings
```
purs-tidy format-in-place "src/**/*.purs" "test/**/*.purs"
purs-tidy check "src/**/*.purs"       # CI
```
- `.purs-tidy.json`/flags: `--indent 2`, `--ribbon`, `--unicode never|always|source`, `--operators`. Imports are sorted by `purs-tidy` (`--import-sort`)-style tooling.
- Compiler warnings to heed: unused import/variable, shadowed names, missing type sig (top-level sigs required for good practice), overlapping/orphan.
- Strict builds in CI: `spago build --strict` / `psa` with `--strict`.

### Tests
- Libraries: `purescript-spec` (+`spec-node`/`spec-discovery`), `purescript-quickcheck`, `quickcheck-laws` (laws for Functor/Monad/etc.), `assert`.
```purescript
module Test.Main where
import Prelude
import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner (runSpec)
main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  describe "math" do
    it "adds" do (1 + 1) `shouldEqual` 2
```

### Docs / discovery
- Pursuit (pursuit.purescript.org): search by name or type signature. Remove version from a package URL to get latest. Starsuit = Pursuit limited to the package set. GitHub code search for real usage. `spago docs --open` for local docs.
- Doc comments: `-- |` (markdown) above module header/decls/constructors/class members.

### REPL (`spago repl`)
- `:t expr` type, `:k Type` kind, `:b` browse module, `:paste` (end with Ctrl+D), `:reload`, `:clear`, `:show import`, `:q`.
- `import Prelude` first (operators need it). No `do`/layout across lines unless `:paste`. `Effect` values re-run on each evaluation. `.purs-repl` file (imports only) auto-loads.

## 3. Syntax cheatsheet
### Lexical
```purescript
-- line comment        {- block {- nests -} -}
-- | doc comment
1_000_000  0xFF  1.5  (-1)       -- negative literals need parens in args
'c'  "str"  "a \
  \b"  """raw "quotes" ok"""
[1, 2, 3]  true  false           -- true/false are literals, not constructors
```
- `Int` is 32-bit; `Number` is JS Double (`1.0` not `1` for Number). `Char` is one UTF-16 unit.
- Unicode alternatives: `→ ← ⇒ ⇐ ∷ ∀`.
- Layout (indentation) sensitive after `where`, `let`, `do`, `of`; continuation lines must be indented MORE than the binding/statement start.

### Modules
```purescript
module Data.Thing (Thing(..), Abstract, class C, method, (<+>), type (~>), module Re) where
import Prelude
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Foo as Foo                          -- qualified: Foo.bar
import Data.Bar hiding (internal)
import Data.Baz (class Baz, (<+>), type (~>))   -- class/operator/type-op imports
import Data.Re (a) as Re                         -- re-export idiom with `module Re` in exports
```
- File `src/Data/Thing.purs`. Export `T(..)` all constructors, `T` abstract (smart constructors only), `module Self` exports whole module. Imports must come first. Warnings for unused/duplicate imports.
- `import Prelude` is NOT implicit; add it everywhere.

### Functions & currying
```purescript
add3 :: Int -> Int -> Int -> Int      -- = Int -> (Int -> (Int -> Int))
add3 a b c = a + b + c
inc = add3 1 0                         -- partial application
f = \x y -> x + y                      -- lambda
show' = show                           -- eta-reduced (eta-expand if constraint solving errors)
g = (_ + 1)  h = (1 - _)  k = _.field  -- sections / accessors
```
- Composition `f <<< g` (f after g), `f >>> g` (g after f); `$` = apply (infixr 0), `#` = flipped apply (infixl 1).
- `forall` is mandatory and explicit: `id :: forall a. a -> a`. Rank-N ok: `(forall c. c -> String) -> Int`.
- Typed holes: `?name` shows expected type + candidates. Wildcard type `_` is inferred; `x :: _ = expr` allowed.

### data / newtype / type
```purescript
data Color = Red | Green | Blue                    -- ordering of constructors drives derived Ord
data Tree a = Leaf | Node (Tree a) a (Tree a)
newtype Age = Age Int                              -- exactly one constructor, one field, zero runtime cost
newtype Wrap = Wrap { v :: Either Int Wrap }       -- recursion in records needs data/newtype
type Name = String                                 -- alias (expanded; cannot be recursive, no instances on it)
type Pair a = { l :: a, r :: a }
type C = forall b. b -> String                     -- differs from  type C b = b -> String
```
- Newtypes let you give a type a different instance (e.g. `Additive`, `Multiplicative`, `First`, `Last`, `Conj`, `Disj`, `Endo`, `Dual`).
- `Data.Newtype`: `unwrap`, `wrap`, `over`, `under`, `un`, `alaF` (need `derive instance Newtype Age _`).

### Pattern matching
```purescript
f :: Maybe Int -> String
f (Just 0) = "zero"
f (Just n) | n > 0, even n = "pos-even"     -- comma = AND in guards
           | Just m <- g n = show m          -- pattern guard
           | otherwise = "other"
f Nothing = "none"
h [a, _, c] = a + c                          -- array pattern
k all@(Tuple x _) = ...                      -- as-pattern
case a, b of                                 -- multiple scrutinees
  Just x, Just y -> x + y
  _, _ -> 0
r { name, age } = name                       -- record pattern
cond = if x then 1 else if y then 2 else 3  -- if is an expression, else mandatory
fn = case _ of Red -> 1; _ -> 2              -- `case _ of` makes a lambda
```
- Exhaustiveness is checked; non-exhaustive needs `Partial =>` (`unsafePartial` to discharge). Catch-all `_`.
- No `elif`; no pattern match on `Number`/`String` ranges.

### let / where
```purescript
f x = y * 2
  where
  y = x + 1                 -- bindings are mutually recursive; `where` = sugar for let
g = let a = 1
        b = a + 1 in a + b
do'
  let z = 5                 -- no `in` inside do
  pure z
```
- Let/where bindings are NOT generalized: an unannotated local polymorphic function used at two types fails. Add a type signature (`go :: forall a. a -> a`).
- Local sigs can use outer scoped vars only with `forall` scoping (type vars in outer `forall` ARE scoped; otherwise they're fresh).

### Records & rows
```purescript
type P = { name :: String, age :: Int }     -- sugar for Record (name :: String, age :: Int)
p = { name: "A", age: 3 }                   -- construct with `:`
name = p.name   nested = p.a.b              -- access
p2 = p { age = 4 }                          -- update with `=`
p3 = p { a { b = 1 } }                      -- nested update
mk = { name: _, age: _ }                    -- construction section
upd = _ { age = _ }                         -- update section
pun = { name, age }                         -- field puns (needs vars in scope)
q = { "my key": 1 }   v = q."my key"        -- quoted labels
open :: forall r. { name :: String | r } -> String   -- row polymorphism (open)
empty :: {}   rowOnly :: Record ()          -- `()` empty row
```
- Closed record types reject extra fields; open (`| r`) accept them. Rows are kinded: `Row Type`, can be `Row Symbol` etc. `Record :: Row Type -> Type`.
- Row constraints (Prim.Row): `Cons label a tail row`, `Lacks label row`, `Nub`, `Union a b c` (e.g. `Union r1 r2 r3`).
- Record helper libs: `Record` (`Record.insert/delete/merge/union`), `Heterogeneous`, `purescript-record-extra`, `Variant` (open sums).

### Operators
```purescript
infixl 6 add as +        infixr 5 append as <>        -- precedence 0..9
infixr 4 type NaturalTransformation as ~>             -- type operator
infixr 6 Cons as :                                    -- constructor alias
a `max` b                                             -- backticks
a `foldl f` xs                                        -- extended infix: partial application in backticks
(+) 1 2    (_ + 1)   (<>)                             -- operator as function
```
- Operator aliases cannot be only `\`, `@`, `.`. Operator must alias a named function/constructor (no lambdas).
- Common: `<$>` map (infixl 4), `<*>` apply, `>>=` bind (infixl 1), `=<<`, `>=>`, `<=<`, `<>` (infixr 5), `<#>`, `$>`, `<$`, `*>`, `<*`, `<|>` (infixl 3), `==`, `/=`, `&&`, `||`, `<<<`, `>>>`, `$` (infixr 0), `#` (infixl 1), `:` (cons, infixr 6), `..` (range, `Data.Array`/`Data.Enum`? use `Data.Array.range`/`(..)` from Data.Array), `<@>`, `>$<`, `~>`, `/\` (Tuple, `Data.Tuple.Nested`), `\/` (Either).

### Type classes
```purescript
class Show a where show :: a -> String
class (Eq a) <= Ord a where compare :: a -> a -> Ordering     -- superclass on LEFT of <=
class (A a, B a) <= AB a                                     -- combine; no `where` ok
instance Show Color where                                    -- instances are unnamed (>=0.14.2)
  show Red = "R"
  show _ = "?"
instance Show a => Show (Tree a) where ...                   -- instance context
class Default a where def :: a                               -- value in class
foo :: forall a. Show a => Eq a => a -> String               -- chained constraints
```
- Constraints desugar to dictionary args; superclass instance must exist for each instance.
- Instance heads can't use type aliases (use the real type); `instance Foo (Array a)`, not alias.
- Orphan instances are forbidden (instance must live in module of class or of type). Workaround: newtype.
- Instances are global: no scoping, no overlapping unless instance chains.
- Minimal defs: define only the methods the class needs; others default (e.g. `Eq` with `eq` only).
- Kind sigs: `class Functor :: (Type -> Type) -> Constraint`.
- Multi-param + fundeps:
```purescript
class Convert a b | a -> b where convert :: a -> b
class Add :: Int -> Int -> Int -> Constraint
class Add x y z | x y -> z, y z -> x, x z -> y
```
  Fundeps let the compiler infer the right-side type; without them multi-param usage gives ambiguity errors.
- Instance chains (`else`), tried in order, NO backtracking: once an instance HEAD matches, the context isn't re-tried against later instances.
```purescript
instance IsStr String where isStr _ = true
else instance IsStr a where isStr _ = false
```
- Type equality doesn't propagate through fundeps in some solver cases (workaround: `unsafeCoerce` inside a wrapper).
- `Partial`: `class Partial`; `unsafePartial :: (Partial => a) -> a`; also used by `fromJust`.

### deriving
```purescript
derive instance Eq Color
derive instance Ord Color
derive instance Eq a => Eq (Tree a)
derive instance Functor Tree            -- Functor/Foldable/Traversable derivable
derive newtype instance Eq Age          -- reuse underlying instance (Semiring, Show too)
derive newtype instance Semiring Age
derive instance Newtype Age _
derive instance Generic Color _         -- Data.Generic.Rep (+ genericShow, genericEq from Data.Show.Generic)
```
- No `deriving` clause on data; always standalone `derive instance`. `Show` isn't derived by default; use `derive instance Generic` + `instance Show T where show = genericShow`.
- Generic rep = Sum / Product / Constructor / Argument / NoArguments (nested right-assoc lists, not trees).

### Coercible & roles
- `coerce :: Coercible a b => a -> b` (Safe.Coerce): zero-cost between newtype and underlying, also under `Array`, `Maybe` etc. when role allows.
- `type role Box representational` / `phantom` / `nominal`. Default for FFI types: nominal. `Map k v` has nominal key. Use `nominal` to forbid coercion.

### Kinds
```purescript
data Box :: Type -> Type
data Box a = Box a
type T :: Type -> Type
class C :: Type -> Constraint
data Proxy :: forall k. k -> Type              -- poly-kinded
data Free :: (Type -> Type) -> Type -> Type    -- HKT: f :: Type -> Type
foreign import data Foo :: Type                -- opaque FFI type
data Kind_                                     -- user-defined kind (empty data)
foreign import data V1 :: Kind_
```
- Kinds you meet: `Type`, `Type -> Type`, `Constraint`, `Symbol`, `Int`, `Boolean`, `Ordering`, `Row k`, `RowList k`.
- HKT variable convention: `f`, `g`, `h`, `m`, `t`. `forall f a. f a -> f a`.

### Visible type application (VTA) (>= 0.15.10-ish; full 0.15.13+)
```purescript
id' :: forall @a. a -> a           -- `@` opts the var into VTA
id' x = x
r = id' @Int 1
f :: forall @a @b. a -> b -> String
f @Int @_ 3 "x"                    -- `@_` skips; HKT args need parens: @(Array String)
class Named a where name :: String
nameInt = name @Int                -- class var absent from method type is allowed
```
- Type args are applied before value args, in `forall` order. Derived/class-method functions: re-declare with `forall @` if needed.
- Prefer VTA over `Proxy` for reflecting types (e.g. `reflectSymbol (Proxy @"abc")` or `reflectType @1`).

### FFI (JavaScript)
```purescript
-- Foo.purs
foreign import add :: Int -> Int -> Int                      -- curried type
foreign import addUncurried :: Fn2 Int Int Int               -- Data.Function.Uncurried
foreign import log' :: String -> Effect Unit                 -- Effect = thunk
foreign import data Handle :: Type
```
```js
// Foo.js (same dir/basename, ES module)
export const add = a => b => a + b;
export const addUncurried = (a, b) => a + b;     // used with runFn2 / mkFn2
export const log_ = s => () => { console.log(s); };   // Effect returns function of no args
```
- Curried by default. `Fn2..Fn10`, `mkFn2`, `runFn2`; `EffectFn2`, `mkEffectFn2`, `runEffectFn2` (Effect.Uncurried) avoid currying overhead.
- Convention: export raw FFI as non-exported `foo_` or `foreign import _foo` and wrap in a typed PureScript function. Keep FFI thin; avoid exposing nulls (use `toMaybe`/`Nullable`).
- To avoid recompiling dependents, keep FFI-containing module's API minimal / re-export.
- Never return JS `undefined`/`null` as types w/o `Nullable`/`Maybe` wrapper. `Unit` returns: return `undefined` (not checked).

### Prelude syntax
```purescript
-- do (monad)
prog = do
  x <- action1
  let y = x + 1          -- no `in`
  _ <- action2           -- discard non-unit result explicitly (else Discard error)
  void action3           -- same idea
  pure (x + y)           -- last stmt must be an expression
-- ado (applicative; no dependency between statements; `in` required)
v = ado
  a <- fa
  b <- fb
  in a + b
```
- `do` desugars to `bind`/`>>=`: `do {x <- m; f x}` == `m >>= \x -> f x`. Statement without `<-` desugars to `discard m \_ -> ...` (`Discard` only has instance for `Unit` result -> use `void`/`_ <-`).
- `ado` = `map`/`apply`; use when statements are independent (e.g. parallel `Aff`, validation `V`).
- `when`/`unless cond action`; `for_ xs f`/`traverse_ f xs` for effects in loops; `foreachM`.
- Natural transformation: `type f ~> g = forall a. f a -> g a`.
- Typed `if`/`case` inside do must have all branches same monad type.

### Rebindable / qualified do
- Rebindable: any `bind`, `discard`, `map`, `apply`, `pure` in scope is used by `do`/`ado`. Shadow locally:
```purescript
f = let bind = myBind; discard = myBind in do ...     -- don't call the shadowed `bind` within itself (infinite loop)
```
- Qualified do (0.12.2+): `import Ix as I` then `I.do` / `I.ado` uses `I.bind`, `I.discard`, `I.pure`, `I.map`, `I.apply`. Use for indexed monads (`IxMonad`), see `purescript-qualified-do`, `purescript-indexed-monad`.
```purescript
import Control.Monad.Indexed.Qualified as Ix
prog = Ix.do
  x <- ixAction1
  ixAction2 x
```

### Type-level programming
- Compile-time "programs" run by the instance solver. Relations (not functions): `class Add a b c | a b -> c`.
- Pattern matching = instances; catch-all = `else instance`. Recursion = context calling same class. Unification: concrete types unify, variables bind once, infinite types fail.
- `Proxy :: forall k. k -> Type` (Type.Proxy) carries type-level values: `Proxy :: Proxy "abc"`, `Proxy :: Proxy 42`, `Proxy @(Array Int)`.
- Symbol (type-level string): `IsSymbol s` + `reflectSymbol :: Proxy s -> String` (Data.Symbol); Prim.Symbol: `Append l r o`, `Cons h t s`, `Compare`. Type-level Int: `Proxy 1234`, `Proxy (-1)`, `Reflectable`/`reflectType`/`reifyType` (Data.Reflectable); Prim.Int: `Add`, `Mul`, `ToString`, `Compare`. `Prim.Ordering`, `Prim.Boolean` exist.
- Rows: `Prim.Row.Cons/Lacks/Nub/Union`; `Prim.RowList.RowList` (`Cons sym ty tail | Nil`), `RowToList :: Row k -> RowList k`. Iterate rows with a class over RowList:
```purescript
class Keys (rl :: RowList Type) where keys :: Proxy rl -> List String
instance Keys Nil where keys _ = Nil
instance (IsSymbol s, Keys t) => Keys (Cons s a t) where
  keys _ = reflectSymbol (Proxy :: _ s) : keys (Proxy :: _ t)
```
  (needs ScopedTypeVariables-like: the `s`,`t` are scoped from the instance head.)
- Reflection (type -> value): `class IsK a where reflectK :: Proxy a -> V`. Reification (value -> type): `reifyK :: forall r. V -> (forall a. IsK a => Proxy a -> r) -> r`. Naming convention `IsKind`, `reflectKind`, `reifyKind`.
- Libraries: `purescript-typelevel-prelude`, `variant`, `record`, `heterogeneous`, `row-extra`, `typelevel-eval`, `routing`/`trout`-style routing.
- Kind table: Ordering -> `Prim.Ordering (LT, EQ, GT)`; String -> `Symbol`; Record -> `Row Type`; Boolean -> `Prim.Boolean (True, False)`; List of labels -> `RowList`.

## 4. Type class hierarchy & laws
Hierarchy (superclass <- subclass). Granular, so you rarely need big constraints.
```
Eq <- Ord <- (Bounded also requires Ord) ; Enum <- BoundedEnum
Semigroup <- Monoid
Semigroupoid <- Category
Functor <- Apply <- Applicative ; Apply <- Bind ; (Applicative+Bind) <- Monad
Functor <- Alt <- Plus <- Alternative(Applicative+Plus) ; Monad+Alternative <- MonadPlus
Functor <- Extend <- Comonad
Foldable ; Functor+Foldable <- Traversable ; Bifunctor ; Profunctor ; Contravariant ; Invariant
Semiring <- Ring <- CommutativeRing <- EuclideanRing <- Field ; Ring <- DivisionRing <- Field
HeytingAlgebra <- BooleanAlgebra ; Lattice stuff in lattice pkg
```
Dual relationships: Monad (bind) <-> Comonad (extend); Functor <-> Contravariant; Applicative <-> Distributive.

### Eq / Ord / Show / Bounded / Enum
- `Eq`: `eq`/`==`, `notEq`/`/=`. Laws: reflexive, symmetric, transitive. Instance by only `eq`.
- `Ord`: `compare :: a -> a -> Ordering` (`LT|EQ|GT`), also `<`, `<=`, `>`, `>=`, `min`, `max`, `clamp lo hi x`, `between lo hi x`, `comparing f`, `Down` newtype. Laws: reflexive, antisymmetric, transitive, total. Must agree with Eq.
- `Show`: for debugging; `show`. Not Read. Strings show with quotes. See Generic for deriving.
- `Bounded`: `top`, `bottom`. `Enum`: `succ`, `pred`; `BoundedEnum`: `toEnum`, `fromEnum`, `cardinality` (Data.Enum).
- Law vocabulary: reflexive `x f x`, irreflexive, symmetric, antisymmetric, asymmetric (= antisym + irreflexive), transitive. Preorder = refl+trans; partial = +antisym; total = +total.

### Semigroup / Monoid
```purescript
class Semigroup a where append :: a -> a -> a      -- <> (infixr 5)
class Semigroup a <= Monoid a where mempty :: a
```
- Laws: associativity `(a<>b)<>c == a<>(b<>c)`; identity `mempty<>a == a == a<>mempty`.
- Instances: String, Array, List, Ordering, Maybe (Semigroup a => Monoid), Unit, functions `(a -> b)` if `Semigroup b`, Record of Semigroups, Tuple, Map (left-biased union).
- Newtype wrappers pick the operation: `Additive`/`Multiplicative` (Semiring + / *), `Conj`/`Disj` (&&, ||), `First`/`Last` (Maybe wrappers in Data.Maybe.First/Last; Semigroup.First/Last for non-Maybe), `Endo` (compose), `Dual` (flip), `Min`/`Max`. `foldMap Additive xs`.
- `mempty` (not `empty`; `empty` belongs to Plus).

### Semigroupoid / Category
```purescript
class Semigroupoid a where compose :: a b c -> a a' b -> a a' c    -- <<<  ; >>> is composeFlipped
class Semigroupoid a <= Category a where identity :: a t t
```
- Laws: compose associative; `identity <<< f == f == f <<< identity`. `Function` is the main instance; also `Kleisli`, `Star`.

### Functor / Apply / Applicative / Bind / Monad
```purescript
class Functor f where map :: (a -> b) -> f a -> f b                  -- <$>
class Functor f <= Apply f where apply :: f (a -> b) -> f a -> f b   -- <*>
class Apply f <= Applicative f where pure :: a -> f a
class Apply m <= Bind m where bind :: m a -> (a -> m b) -> m b       -- >>=
class (Applicative m, Bind m) <= Monad m                             -- no methods
```
- Functor laws: `map identity == identity`; `map (f <<< g) == map f <<< map g`.
- Apply law: associative composition `(<<<) <$> f <*> g <*> h == f <*> (g <*> h)`.
- Applicative laws: identity `pure identity <*> v == v`; composition; homomorphism `pure f <*> pure x == pure (f x)`; interchange `u <*> pure y == pure (_ $ y) <*> u`.
- Bind law: associativity `(x >>= f) >>= g == x >>= (\a -> f a >>= g)`.
- Monad laws: left identity `pure x >>= f == f x`; right identity `m >>= pure == m`; superclass coherence `apply == ap`, `map == liftM1`.
- Derived: `<$` (voidRight), `$>` (voidLeft), `void`, `<#>` (mapFlipped), `flap`/`<@>`; `*>` (applySecond), `<*` (applyFirst), `lift2..lift5`; `join`, `=<<`, `>=>`/`<=<` (Kleisli), `ifM`, `when`/`unless`, `whenM`/`unlessM`, `liftA1`, `liftM1`, `ap`.
- Choosing: same-type combine -> Semigroup/Monoid; independent effects/different types -> Apply/Applicative; dependent on previous result -> Bind/Monad. "Monad = monoid in the category of endofunctors."
- Different monads = different control flow: `Maybe` (stop at Nothing), `Either e` (stop at Left, keeps error), `Array/List` (nondeterminism / cartesian product), `Effect` (IO), `Aff` (async), `State`, `Reader`, `Writer`, `ExceptT`, `Identity`/Box (trivial).
- `Validation`/`V e` (purescript-validation) is Applicative but NOT Monad: accumulates errors with `ado`/`traverse` (Semigroup e).
- `Effect` code in loops: `for_ [1,2,3] \i -> log (show i)`; `forever`, `foreachE`, `Effect.Ref` for mutation, `ST` for local mutation.

### Alt / Plus / Alternative
```purescript
class Functor f <= Alt f where alt :: f a -> f a -> f a     -- <|> (infixl 3)
class Alt f <= Plus f where empty :: f a
class (Applicative f, Plus f) <= Alternative f
```
- Alt: associative `(a <|> b) <|> c == a <|> (b <|> c)`; distributivity `f <$> (a <|> b) == (f <$> a) <|> (f <$> b)`.
- Plus: `empty <|> a == a == a <|> empty`; `f <$> empty == empty`.
- Alternative: `(f <|> g) <*> x == (f <*> x) <|> (g <*> x)`; `empty <*> x == empty`. `Maybe`: first Just wins. Use for parsers (`many`, `some` from Data.Array/Control.Alternative; `guard :: Boolean -> f Unit`).
- `MonadPlus` (Monad + Alternative) laws: `empty >>= f == empty`.

### Foldable / Traversable
```purescript
class Foldable f where foldr, foldl, foldMap   -- define foldr OR foldMap (minimal)
class (Functor t, Foldable t) <= Traversable t where traverse, sequence
```
- Foldable: `foldl`, `foldr`, `foldMap`, derived `for_`/`traverse_`/`sequence_`, `sum`, `product`, `length`, `null`, `elem`, `any`, `all`, `find`, `minimum`, `maximum`, `fold`, `intercalate`, `oneOf`, `foldM`, `surround`. Folds on Array are strict & stack-safe-ish for foldl.
- Traversable: `traverse f xs :: m (t b)`, `sequence :: t (m a) -> m (t a)`, `for = flip traverse`. Laws: naturality, identity (`traverse Identity == Identity`), composition. Use with any Applicative (`Maybe`, `Either`, `V`, `Effect`, `Aff`, `Parallel`).
- `traverse` over `Maybe`/`Either` short-circuits; over `V` accumulates.
- `Foldable1`/`Traversable1` for non-empty containers (NonEmptyArray/NonEmptyList); `FoldableWithIndex`/`FunctorWithIndex`/`TraversableWithIndex`: `forWithIndex`, `mapWithIndex`, `foldlWithIndex`.
- Fusion tip: `foldl` once instead of multiple `map/filter` chains over big arrays (strict evaluation = intermediate arrays).

### Bifunctor / Profunctor / Contravariant / Invariant
| class | method | maps |
|---|---|---|
| Functor | `map` | output (covariant) |
| Contravariant | `cmap`/`>$<` | input (contra) |
| Bifunctor | `bimap`, `lmap`, `rmap` | both type args, covariant |
| Profunctor | `dimap` (`lcmap`, `rmap`) | input contra, output co |
| Invariant | `imap` | either/both |
- Positions: result = positive (+), argument = negative (-). Sign multiplication decides: `(-)(-)=+`, `(-)(+)=-`. `a -> b` with var in arg position -> Contravariant, result position -> Functor. `type Flipped out in = in -> out` can't be a Functor (needs Contravariant).
- Laws: Functor-like (identity, composition) per arg; Profunctor: `dimap identity identity == identity`, `dimap (f1 >>> f2) (g1 <<< g2) == dimap f2 g1 <<< dimap f1 g2`.
- `Function` is Profunctor, Category, Functor (on output); `Either`/`Tuple` are Bifunctors; `Op`/`Predicate`/`Comparison`/`Equivalence` are Contravariant.

### Extend / Comonad
```purescript
class Functor w <= Extend w where extend :: (w a -> b) -> w a -> w b   -- <<=
class Extend w <= Comonad w where extract :: w a -> a
```
- Dual of Monad (`extract` ~ `pure` reversed; `extend` ~ `bind` reversed). Laws: `extend extract == identity`; `extract <<< extend f == f`; `extend f <<< extend g == extend (f <<< extend g)`.
- Instances: `NonEmptyArray`, `Identity`, `Tuple e`, `Cofree`, `Store`, `Env`, `Traced`. Useful for context-sensitive computations (grids, zippers, cellular automata).

### MonadRec / MonadEffect / MonadAff / transformers (common practical bits)
- `MonadRec m`: `tailRecM :: (a -> m (Step a b)) -> a -> m b`; use for loops in monads. `Loop`/`Done` constructors (`Control.Monad.Rec.Class`).
- `MonadEffect m` (`liftEffect`), `MonadAff m` (`liftAff`), `MonadState s m` (`get/put/modify_/gets`), `MonadReader r m` (`ask/asks/local`), `MonadThrow e m` (`throwError`), `MonadError e m` (`catchError`, `try`), `MonadTell/Writer`.
- Transformer stack: `ReaderT Env (ExceptT Err Aff)`; `runExceptT`, `runReaderT`, `evalStateT`. `Run` (extensible effects), `Free`, `Cofree`, `Fiber`/`Aff` (`launchAff_`, `forkAff`, `parallel`, `sequential`, `delay (Milliseconds 100.0)`).
- `Parallel` class: `parallel`/`sequential`; `parTraverse`, `parSequence` for concurrent Aff.

### Numeric hierarchy
- `Semiring` (`add +`, `zero`, `mul *`, `one`) -> `Ring` (`sub -`, negate) -> `CommutativeRing` -> `EuclideanRing` (`div /`, `mod`, `degree`, `gcd`, `lcm`) -> `Field`. `DivisionRing` (`recip`). `Int` is EuclideanRing: `/` is INTEGER division (`div`); `Number` is a Field.
- `HeytingAlgebra` (`conj &&`, `disj ||`, `not`, `tt`, `ff`, `implies`) -> `BooleanAlgebra`; Boolean has an instance.
- Conversions: `Data.Int` (`toNumber`, `floor`, `round`, `ceil`, `fromString`, `fromStringAs`, `pow`), `Data.Number` (`fromString`, `sqrt`, `isNaN`), `Data.Number.Format`. `show 1.0 == "1.0"`.

### Useful base types / functions (Data.*)
- `Data.Function`: `const`, `flip`, `apply`/`$`, `applyFlipped`/`#`, `applyN`, `on` (`compare `on` _.age`), `identity`, `(<<<)`, `(>>>)`.
- `Data.Maybe`: `fromMaybe`, `maybe`, `fromJust` (Partial), `isJust`, `isNothing`, `Maybe` is Monad/Alternative/Foldable/Traversable.
- `Data.Either`: `either`, `note`, `hush`, `lefts`, `rights`, `partitionEithers`? (use `partitionMap`), `fromLeft/fromRight` (Partial).
- `Data.Tuple`: `Tuple`, `fst`, `snd`, `swap`, `/\` infix (Data.Tuple.Nested) for `a /\ b /\ c`.
- `Data.Array`: `head`, `tail`, `index`/`!!` (Maybe), `cons`/`:`, `snoc`, `filter`, `mapMaybe`, `catMaybes`, `sort`, `sortBy`, `sortWith`, `nub`, `zip`, `zipWith`, `foldl`, `range`/`..`, `length`, `slice`, `take`/`drop`, `updateAt`, `modifyAt`, `insertAt`, `deleteAt`, `groupBy`, `NonEmptyArray`. `Array.uncons`, `Array.foldr` as Foldable.
- `Data.List` (lazy/strict): `List`, `:`, `Nil`, `Cons`; `Data.List.Lazy` for laziness.
- `Data.Map`, `Data.Set`, `Data.HashMap` (unordered-containers), `Data.String` (`take`, `split`, `trim`, `toLower`, `Pattern`), `Data.String.CodeUnits` (`toCharArray`, `fromCharArray`, `length`), `Data.Foldable`, `Data.Traversable`, `Data.Lens` (profunctor-lens), `Data.Argonaut`/`yoga-json` (JSON), `Data.Identity`, `Data.Const`, `Data.Functor.Compose/Product/Coproduct`, `Data.Lazy`.
- Strings are JS strings (UTF-16); NOT lists of Char.

## 5. Gotchas & differences from Haskell
- Syntax: `forall` mandatory; `::` for types; no `deriving` clause (`derive instance ...`); `class A <= B` reversed superclass arrow (`class (Eq a) <= Ord a`); `instance` doesn't need names (since 0.14.2); no `where` for `case` guards without layout; `data` has no strictness annotations; no `Text`/`Integer` (use `String`, `Int`, `BigInt`).
- Records use `:` to construct and `=` to update; fields via `r.x`; no field accessor functions (use `_.x`).
- `Boolean` literals `true`/`false`; `if` requires else; `Number` is Double; `Int` is 32-bit (overflow wraps); `/` on Int is integer divide (`div` semantic Euclidean, `mod` non-negative).
- `String` is not `[Char]`; use Data.String.CodeUnits/CodePoints. `Char` literal is a single UTF-16 unit.
- No `Read`; use `Int.fromString`, `Number.fromString`. `show` isn't for display of user-facing text.
- No `>>`; use `*>`; no `return`; use `pure`. `mapM`/`forM`/`sequence` -> `traverse`/`for`/`sequence`; `mapM_` -> `traverse_`/`for_`. `fmap` -> `map`; `<>` is the only append (`++` doesn't exist). `mconcat` -> `fold`. `concatMap` -> `foldMap`/`bind`. `maybe`/`either` exist. `fromIntegral` -> `Int.toNumber`. `show` for Number prints `1.0`.
- `foldl/foldr` are Foldable methods. `length`/`sum` etc. require Foldable import (`Data.Foldable`); `Array.length` also exists. Many list ops live in `Data.Array`/`Data.List` modules (import qualified: `import Data.Array as Array`).
- `Effect` replaces `IO` (`main :: Effect Unit`); `Aff` is async/exceptions-aware; `liftEffect`/`liftAff` bridge. `Effect` is NOT lazy-thunk-stack-safe for deep recursion: use `tailRecM`.
- STRICT evaluation: `where`/`let` bindings are evaluated eagerly (when reached); infinite lists need `Data.List.Lazy`; `&&`/`||` short-circuit but your own functions don't. `if` branches evaluated lazily only for the chosen branch.
- Let/where aren't generalized (see section 3). Top-level definitions need explicit `forall`; local ones should have signatures when polymorphic.
- `do`-block statement returning non-Unit must be bound (`_ <- x`) or `void`ed (Discard error: "No type class instance was found for Discard"). Last statement must be an expression, not a bind.
- `where` after `case ... of` guard lines attaches to the whole function equation; indentation of `where` block entries must be > the function name column (convention: 2 spaces under function, `where` on own line).
- Negative literal arguments need parentheses: `f (-1)`; `x - 1` fine, `x -1` is parsed `x - 1`? (use spaces).
- Operator sections require `_`: `(_ + 1)`, `(1 - _)`, never `(+ 1)`. `(- 1)` is not a section.
- Orphan instances forbidden; instances are global; type aliases cannot head instances; use `newtype`.
- Instance chains don't backtrack on the context; fundeps only improve types, don't guarantee equality propagation everywhere.
- Type alias for a row/record must be saturated if it has params; partially applied aliases error (unless kind-sig'd as HKT via data/newtype). `type` synonyms can't be recursive (use newtype/data).
- `class` method with type var not in signature is OK only with VTA support (0.15.13+); otherwise ambiguity error -> use `Proxy`.
- Eta-reduction can trip constraint solving on some classes (issue #950): eta-expand.
- Rank-N and `forall` in newtype fields are supported; ImpredicativeTypes aren't (can't instantiate `Array (forall a. a)`).
- Module names = directory path. A `.purs` module can't have a name different from its path used by spago/compiler. Cyclic module imports are errors.
- Tuples: no built-in `(a, b)` syntax; use `Tuple a b` or `a /\ b`. No built-in n-tuples/unit syntax `()` (use `unit`).
- Arrays literals `[a, b]` homogeneous; pattern `[a, b]` fixed length only; no `x:xs` on Array patterns (use `Array.uncons`/`NonEmptyArray`; `x : xs` pattern works for `List`).
- Case on `String`/`Number`/`Int`/`Char` literals allowed; Number patterns allowed but beware equality.
- `unsafePartial`, `unsafeCoerce`, `unsafePerformEffect` are escape hatches: avoid except in FFI wrappers.
- `Show` for records prints `{ a: 1, b: "x" }`; `Show (Array a)` prints `[1,2]`; `Maybe` prints `(Just 1)`.
- `Pursuit` docs show type sig of every function: search by type (`a -> Maybe a`) to find helpers.
- Lawless-class compiler magic: `Coercible`, `Partial`, `Warn`, `Fail`, `IsSymbol`, `Reflectable`, `RowToList`, `Union`, `Nub`, `Cons`, `Lacks`, `Add`, `Mul`, `Compare`, `Append`, `Prim.TypeError.Fail`/`Text`/`Beside`/`Above` for custom type errors:
```purescript
instance Fail (Text "Cannot show functions") => Show (a -> b) where show _ = "fn"
```
- Compile errors worth recognizing: "Could not match type X with Y" (shape mismatch), "No type class instance was found for C T" (missing instance/orphan), "Unknown value/type" (missing import), "The type variable a is ambiguous" (add annotation/VTA/fundep), "Type variable not in scope" (missing forall), "Cannot unify" in rows (extra/missing field), "Declaration X has no type signature" (warning; add one), "Overlapping names in let" (rename).
