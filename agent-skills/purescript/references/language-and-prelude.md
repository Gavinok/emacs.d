# PureScript reference for coding agents (distilled from "PureScript by Example", ch. 1-6; v0.15.x)

Scope: tooling, syntax, functions/records, pattern matching, ADTs/newtypes, recursion/folds, type classes.
Items marked (+) are standard-ecosystem facts added beyond the book text.

## 1. Tooling & project facts
- Compiler `purs` 0.15.x; build tool `spago`. Commands: `spago build`, `spago test` (runs `test/Main.purs`), `spago repl` (PSCi), `spago install <pkg>`, `spago run` (+).
- Packages come from the package set (registry); a missing module import => add package to the spago config (`spago.dhall` in older projects, `spago.yaml` in new ones (+)). Package name != module name: e.g. `arrays` -> `Data.Array`, `foldable-traversable` -> `Data.Foldable`/`Data.Traversable`, `lists` -> `Data.List`, `maybe`, `either`, `tuples`, `strings` (`Data.String`, `Data.String.CodeUnits`), `console` (`Effect.Console`), `effect`, `control` (`Control.Alternative`, `Control.Plus`), `partial` (`Partial.Unsafe`), `prelude`, `functions` (`Data.Function`), `newtype-generics`/`newtype` (`Data.Newtype`), `numbers` (`Data.Number`: `sqrt`, `pi`, `max`, `infinity`), `integers` (`Data.Int`), `tailrec`, `free`.
- PSCi: `:type expr`, `:kind T`, `:paste` (multi-line; end with Ctrl-D), `import Mod`, bindings like `x = 1` allowed. PSCi does NOT show compiler warnings (redundant cases etc.). Ambiguous types in PSCi need annotation: `show (Left 10 :: Either Int String)`. Infix operator definitions cannot be made in the REPL; put them in a file.
- Pursuit (pursuit.purescript.org) = Hoogle-like search by name or type; use it to find functions/modules.
- Compiler warns when a top-level declaration lacks a type signature -> always write top-level signatures.
- Types are erased at runtime; compiled output is JS (a `while` loop for tail-recursive functions).
- Block comments `{- ... -}` (nestable), line comments `-- ...`.
- Typical module header:
```purescript
module Data.AddressBook where

import Prelude                      -- open import of the standard prelude

import Data.List (List(..), filter, head)   -- explicit import list is good practice
import Data.Maybe (Maybe(..), fromMaybe)    -- (..) imports all constructors
import Data.Number as Number                -- qualified; use Number.max
```
- Importing a type class: `import Data.Monoid (class Monoid, mempty)` (use the `class` keyword in import lists).
- Importing a type only vs constructors: `Maybe` = type only; `Maybe(..)` = type + all constructors; `Maybe(Just)` = specific.
- `Prelude` is NOT implicit (only `Prim` is: `Number`, `String`, `Boolean`, `Int`, `Char`, `Array`, `Record`, `->`, `Type`, `Row`, `Partial`, ...). Always `import Prelude` (gives `show`, `map`, `<>`, `+`, `==`, `$`, `<<<`, `pure`, `bind`, `Unit`, `unit`, `otherwise`, `mod`, `div`, `Ordering`, ...). It does NOT export `Maybe`, `Either`, `Tuple`, `List`, `foldl`, `Effect.Console.log`.

## 2. Primitive types & literals
- `Int` (1), `Number` (1.0; a decimal point makes it Number, no implicit conversion), `String` ("x"; double quotes only), `Char` ('a'; single quotes), `Boolean` (`true`/`false`), `Array a` (`[1, 2, 3]`, homogeneous), records `{ a :: Int, b :: String }`, functions `a -> b`, `Unit` (`unit`).
- Mixed array `[1, false]` => "Could not match type Int with type Boolean".
- `Int` ops: `div`, `mod`, `/` is NOT defined for Int (Int is not a Field; `/` is for Number). `mod`/`div` come from Prelude; `rem` is in `Data.Int` (search Pursuit).
- String concat: `<>` (not `+`). Array concat also `<>`.
- `show` for String adds quotes: `show "hi" == "\"hi\""`. `show` output is meant to be valid source: `show (Just "x") == "(Just \"x\")"`.
- Negative literals as arguments need parentheses: `f (-1)`.
- `Number` vs `Int` mixing is a type error; convert with `Data.Int.toNumber`, `Data.Int.floor`/`round`/`ceil` (+).

## 3. Syntax: functions, application, operators
- All functions are curried, one argument. `a -> b -> c` == `a -> (b -> c)`; application is left-assoc: `f x y == (f x) y`.
```purescript
add :: Int -> Int -> Int
add x y = x + y

addFive :: Int -> Int
addFive = add 5            -- partial application
```
- Lambdas: `\x y -> x + y` (backslash, no parens).
- Quantification: `forall a b. a -> b -> a` (explicit `forall` is required for polymorphic signatures; NOT used in `data`/`type`/`newtype` declarations — type params are listed after the name).
- Eta-reduce / point-free: `insertEntry = Cons`. Composition `<<<` (right-to-left, `f <<< g = \x -> f (g x)`), `>>>` (left-to-right).
- `$` is plain function `apply` with `infixr 0`: `f $ g $ h x`. Backtick infix: ``8 `mod` 3``, ``john `insertEntry` book``.
- Operator in prefix form: `(+) 8 3`. Operator sections use `_`: `(3 + _)`, `(_ - 1)`; record accessor section: `_.address.city`, `_.name`.
- Defining operators = aliases of named functions (declare the function first):
```purescript
infixr 5 insertEntry as ++      -- infixl / infixr / infix <prec> fn as op
infix 8 range as ..             -- `infix` = no associativity: must parenthesize chains
```
- Higher precedence number binds tighter. `<$>` (map), `<*>`, `>>=`, `<>` are library operators; `..` (range) has precedence 8, so `show <$> 1 .. 5` needs no parens.
- Cons for lists: `x : xs` (also for Array `:` exists in Data.Array but O(n); prefer `List` for cons/uncons patterns).
- if/else: `if c then a else b` (else mandatory; it's an expression).
- `where` for local helpers (can use function args), `let ... in` for local bindings:
```purescript
findEntry :: String -> String -> AddressBook -> Maybe Entry
findEntry fn ln = head <<< filter match
  where
  match :: Entry -> Boolean
  match e = e.firstName == fn && e.lastName == ln
```
- Local definitions in `where`/`let` of polymorphic functions: a helper's signature cannot re-use outer type var names without `ScopedTypeVariables` semantics (explicit `forall a.` in the outer signature scopes `a` into where-blocks (+)).

## 4. Indentation / layout (common failure source)
- Layout-sensitive like Haskell. Continuation lines of a declaration must be indented MORE than the start of the declaration; same column = new declaration.
```purescript
add x y z = x +
  y + z        -- OK
add x y z = x +
y + z          -- parsed as two declarations: error
```
- Declarations within one block (`let`, `where`, `do`, `case`, `class`/`instance` body) must align at the same column.
- `let`/`where`/`do`/`of` open blocks; their contents must be indented further than the enclosing construct.
- `where` can be at the same indentation as the function name's column+2 or `where` followed by newline-indented binds both OK; keep consistent.
- In a `do` block `let` bindings need no `in`.

## 5. Records & row polymorphism
- Record literal `{ name: "Phil", age: 3 }` (colon in values, `::` in types). Access: `r.field`, `r.a.b`. Accessor section: `_.field`.
- Type synonym for record: `type Entry = { firstName :: String, lastName :: String, address :: Address }`.
- Update syntax: `r { age = 4 }`, nested `r { a { b = 1 } }` (+); update does not mutate (copy).
- Record pattern: `f { first: x, last: y } = ...`; puns: `f { first, last } = ...`, construct `{ first, last }`.
- Row polymorphism: a function with a record pattern accepts any record with at least those fields:
```purescript
showPerson :: forall r. { first :: String, last :: String | r } -> String
showPerson { first, last } = last <> ", " <> first
-- showPerson { first: "a", last: "b", extra: 1 }  works; missing field => "lacks required label"
```
- With a closed signature `{ first :: String, last :: String } -> ...` extra fields are rejected.
- `Row Type` is the kind of `r`. Type `{ a :: Int | r }` = `Record (a :: Int | r)`.
- Nested patterns work: `livesInLA { address: { city: "Los Angeles" } } = true`.
- Records are JS objects; no structural subtyping beyond rows. Field names with spaces/caps need quotes: `{ "my field": 1 }`.

## 6. Pattern matching
- Function clauses are tried top-to-bottom, first match wins:
```purescript
gcd :: Int -> Int -> Int
gcd n 0 = n
gcd 0 m = m
gcd n m | n > m     = gcd (n - m) m
        | otherwise = gcd n (m - n)     -- `otherwise` is just `true`
```
- Pattern kinds: variable, wildcard `_`, literals (Int, Number, String, Char, Boolean), constructor `(Just x)`, array literal `[]`, `[x]`, `[a, b, _]` (FIXED length only — no head:tail on arrays; use `Data.List` or `Data.Array.uncons`/`head`/`tail`), record `{ f: p }`, nested, named `arr@[x, y]`.
- Constructor patterns with args must be parenthesized: `f (Circle c r) = ...`.
- Guards: `| cond = expr` (after patterns, before `=`). Pattern guards: `| Just x <- lookup k m = ...` (+).
- `case x of` expression; multiple scrutinees `case a, b of Just x, Just y -> ...` (+); guards inside case: `Just n | n > 0 -> ...`.
```purescript
lzs xs = case sum xs of
  0 -> xs
  _ -> lzs (fromMaybe [] $ tail xs)
```
- Incomplete matches: compile error "A case expression could not be determined to cover all inputs" with the missing cases listed. Redundant clauses: warning "unreachable cases". Inferred type of an incomplete function includes `Partial =>`.
- Silence with `unsafePartial` (from `Partial.Unsafe`) only when you're sure:
```purescript
f :: Boolean -> Boolean
f = unsafePartial \true -> true
```
- Prefer total functions returning `Maybe`/`Either` over partial ones.
- Only way to consume an ADT = pattern match on its constructors (or use fold/eliminator functions like `maybe`, `either`).

## 7. ADTs, type synonyms, newtypes
```purescript
data Shape
  = Circle Point Number
  | Rectangle Point Number Number
  | Line Point Point
  | Text Point String

data Maybe a = Nothing | Just a          -- type params after name; no forall
data List a = Nil | Cons a (List a)      -- recursive
type Point = { x :: Number, y :: Number } -- synonym: no new type, no instances of its own
newtype Volt = Volt Number               -- exactly 1 constructor with exactly 1 field; zero runtime cost
newtype CouldError err a = CouldError (Either err a)   -- may have many type params
```
- Type constructor and data constructor live in different namespaces; same name is idiomatic (`newtype Amp = Amp Number`).
- Constructors are curried functions: `Cons 1 Nil`, `map Just [1,2]`.
- `newtype` gives type safety (`Volt` vs `Ohm`) and lets you attach distinct instances (since you can't define a custom `Show` on a record synonym — wrap in a newtype).
- `data` with one constructor/field is NOT a newtype (adds runtime box); use `newtype` for wrappers.
- Recursive ADT (e.g. `Clipped Point Number Number Picture` where `type Picture = Array Shape`): synonyms cannot be directly recursive; recursion must go through a `data`/`newtype`.
- Unwrap newtype by pattern: `calc (Volt v) (Ohm r) = Amp (v / r)`; generic `unwrap`/`wrap` from `Data.Newtype` (needs `derive instance Newtype Volt _`).
- Optional values: `Maybe`; failure with info: `Either e a`; pairs: `Tuple a b` (`Data.Tuple`, `fst`/`snd`).

## 8. Recursion, maps, folds, arrays
- Plain recursion is fine on small input but not stack-safe: non-tail recursion over ~10^4-10^5 deep => `RangeError: Maximum call stack size exceeded`.
- Compiler optimizes SELF tail recursion (all recursive calls in tail position, function calls itself directly) into a `while` loop. Use an accumulator:
```purescript
factorialTailRec :: Int -> Int -> Int
factorialTailRec 0 acc = acc
factorialTailRec n acc = factorialTailRec (n - 1) (acc * n)
```
- Mutual tail recursion / monadic loops are NOT optimized; use `Control.Monad.Rec.Class` (`tailRec`, `tailRecM`, `Step(Loop, Done)`) from `tailrec` (trampolining), or folds.
- Prefer folds / map / filter over hand-written recursion. `foldl` is left fold, `foldr` right fold:
```purescript
foldl (\acc n -> acc <> show n) "" [1,2,3]   -- "123"
foldr (\n acc -> acc <> show n) "" [1,2,3]   -- "321"
-- foldl :: (b -> a -> b) -> b -> f a -> b     foldr :: (a -> b -> b) -> b -> f a -> b
reverse = foldr (\x xs -> xs <> [x]) []     -- O(n^2) with arrays; shows foldr usage
```
- `foldl` accumulator function takes (acc, elem); `foldr`'s takes (elem, acc) — easy to swap by mistake.
- `Data.Foldable` exports `foldl`/`foldr`/`foldMap`/`fold`/`sum`/`product`/`maximum`/`minimum`/`for_`/`traverse_`/`any`/`all`/`elem`/`find`; for `length` use `Data.Array.length` / `Data.List.length` (verify on Pursuit).
- `map`/`<$>` (Functor), `filter` (`Data.Array`, `Data.List`; also `Data.Filterable` for generic), `concat`, `concatMap`, `range`/`..` (`1 .. 5` inclusive, `Data.Array`), `head`/`tail`/`last`/`init` return `Maybe`, `null`, `length`, `reverse`, `sort`, `sortBy`, `nub`/`nubEq`/`nubBy`/`nubByEq`, `zip`, `zipWith`, `take`, `drop`, `index`/`!!`, `snoc`, `cons`/`:`, `uncons :: Array a -> Maybe { head :: a, tail :: Array a }`, `findIndex`, `find`, `foldM` (Data.Foldable).
- `Data.Array.NonEmpty`, `Data.List.NonEmpty` for guaranteed non-empty; `Data.Foldable.maximum` returns `Maybe`.
- Safe unwrap: `fromMaybe default m`, `maybe default f m`, `either f g e`. `Data.Maybe.fromJust` is Partial (`unsafePartial`).
- `:` on immutable arrays is O(n) -> poor for loops; use `List` or accumulate then reverse.
- Array comprehensions = do notation in the Array monad:
```purescript
factors :: Int -> Array (Array Int)
factors n = do
  i <- 1 .. n
  j <- i .. n
  guard $ i * j == n        -- Control.Alternative (guard)
  pure [ i, j ]
```
  `<-` = "choose an element" (bind = concatMap); `pure x` = singleton array; `guard false` yields empty => prunes branch. Last statement of `do` must be an expression, not a bind.
- `do` blocks: `x <- m` bind; `let y = f x` (no `in`); bare `m` statement discards result (must be `m Unit` for non-Unit warning-free? Non-Unit discarded result is a type error unless `void`/`_ <- m` for Effect: use `void m` or `_ <- m` (+)).
- A `do` as the last argument of a function needs no `$`: `filter p do ...` (BlockArguments-style is supported in `purs` >=0.15 for `do`/lambda/`case`? `do` blocks and lambdas can be trailing args: `foo \x -> ...`, `for_ xs \x -> do ...`) (+).
- `unit :: Unit`; `Unit` as return for effect-only computations. `main :: Effect Unit`.
- Virtual-file system pattern: `allFiles file = file : concatMap allFiles (ls file)` (tree recursion with concatMap).

## 9. Type classes (core)
- Declaration / instance / constraint:
```purescript
class Show a where
  show :: a -> String

instance Show Boolean where
  show true  = "true"
  show false = "false"

instance myShow :: Show Foo where ...      -- optional instance name (old syntax); modern: unnamed OK
threeAreEqual :: forall a. Eq a => a -> a -> a -> Boolean
threeAreEqual a b c = a == b && b == c
showCompare :: forall a. Ord a => Show a => a -> a -> String   -- or (Ord a, Show a) => ...
```
- `=>` is a constraint arrow; `->` function arrow: do not confuse.
- Instances with dependencies: `instance Show a => Show (Array a)`; multiple: `instance (Show a, Show b) => Show (Either a b)` (parenthesize + commas).
- Superclass uses `<=`: `class Eq a <= Ord a where compare :: a -> a -> Ordering`; `class Semigroup m <= Monoid m where mempty :: m`.
- Orphan instances are forbidden: an instance must live in the module defining the class OR the module defining the type. To give a custom instance for a foreign/record type, wrap it in a `newtype`.
- Instances can't be overlapping/duplicated: one instance per type (e.g., only one `Monoid Int` — that's why `Additive`/`Multiplicative`/`Conj`/`Disj`/`First`/`Last` newtypes exist in `Data.Monoid.*`).
- Instance resolution is by type; if the type is ambiguous the compiler errors ("has type variables which are not mentioned in the body of the type" / "no type class instance found") -> annotate with `::`.
- No `Show` instance for functions. Type synonyms of records (`type Point = {..}`) use the record's `Show`; for custom output use `newtype Point = Point {..}` + custom instance.
- Class method signatures are per-class; type-class method order/laws:
  - `Eq`: `eq`, `==`, `/=`. `Ord`: `compare`, `<`,`<=`,`>`,`>=`, `min`, `max`; `Ordering = LT | EQ | GT`. `a == b` iff `compare a b == EQ`.
  - Numeric: `Semiring` (`+`, `*`, `zero`, `one`), `Ring` (`-`, `negate`), `CommutativeRing`, `EuclideanRing` (`div`, `mod`, `/` for Int uses `div`), `Field` (`/` for Number). `Int` is a EuclideanRing (use `div`/`mod`); `Number` is a Field (`/`).
  - `Semigroup` (`append`, `<>`), `Monoid` (`mempty`) — laws: associativity; `mempty <> x = x = x <> mempty`.
  - `Functor` (`map`, `<$>`): laws `map identity = identity`; `map (g <<< f) = map g <<< map f`.
  - `Foldable` (`foldr`, `foldl`, `foldMap`).
- Deriving (no boilerplate):
```purescript
derive instance Eq Complex
derive instance Ord Complex
derive newtype instance Ring Complex      -- reuse underlying type's instance through newtype
derive instance Newtype Complex _
derive instance Generic Shape _           -- Data.Generic.Rep; then:
instance Show Shape where show = genericShow   -- Data.Show.Generic
derive instance Functor Tree
```
  `derive instance Eq T` works for `Eq`, `Ord`, `Functor`, `Newtype`, `Generic`; `Show` is NOT derivable directly (use Generic + `genericShow`, or write by hand). `derive newtype instance` works for newtypes for any class.
- Pitfall: deriving `Eq`/`Ord` for recursive/higher-kinded types may need explicit instance dependency, e.g. `instance Eq a => Eq (NonEmpty a)`.
- `Data.Newtype`: `wrap`, `unwrap`, `over`, `over2` (e.g. `over2 Complex (+)`), require `Newtype` instance.
- Common instance idioms:
```purescript
data NonEmpty a = NonEmpty a (Array a)
derive instance Eq a => Eq (NonEmpty a)
instance Semigroup (NonEmpty a) where
  append (NonEmpty x xs) (NonEmpty y ys) = NonEmpty x (xs <> [y] <> ys)
instance Functor NonEmpty where
  map f (NonEmpty x xs) = NonEmpty (f x) (map f xs)
instance Foldable NonEmpty where
  foldr f z (NonEmpty x xs) = f x (foldr f z xs)
  foldl f z (NonEmpty x xs) = foldl f (f z x) xs
  foldMap f (NonEmpty x xs) = f x <> foldMap f xs     -- minimal: foldr + foldl + foldMap (or just one with defaults)
```
- Higher-kinded instance dependency: `instance Foldable f => Foldable (OneMore f) where ...` (`data OneMore f a = OneMore a (f a)`).
- Class with superclass and law-based design: `class Eq a <= Hashable a where hash :: a -> HashCode`; law `a == b => hash a == hash b`.
```purescript
hashEqual :: forall a. Hashable a => a -> a -> Boolean
hashEqual = eq `on` hash                  -- Data.Function (on)
instance Hashable a => Hashable (Array a) where
  hash = foldl combineHashes (hashCode 0) <<< map hash
```
- `foldMap show [1,2,3] == "123"` (Monoid String); `foldl append mempty ["a","b"] == "ab"`; `fold` (Data.Foldable) = `foldMap identity`.

## 10. Multi-param classes, fundeps, nullary classes
```purescript
class Stream stream element | stream -> element where       -- fundep: stream determines element
  uncons :: stream -> Maybe { head :: element, tail :: stream }
instance Stream (Array a) a where uncons = Array.uncons
instance Stream String Char where uncons = String.uncons   -- Data.String.CodeUnits
```
- Without the fundep, helper functions that don't mention `element` fail with "type variables not mentioned in the body of the type" — add `| stream -> element`.
- Multi-param class constraint in signatures: `foldStream :: forall l e m. Stream l e => Monoid m => (e -> m) -> l -> m`.
- Class with superclass over multiple params: `class Monoid m <= Action m a where act :: m -> a -> a` (laws: `act mempty a = a`; `act (m1 <> m2) a = act m1 (act m2 a)`).
- Nullary class `Partial`: no instances exist; functions in `Data.Array.Partial` (`head`, `tail`) carry `Partial =>`. Propagate the constraint in your own signatures (`secondElement :: forall a. Partial => Array a -> a`) and discharge once with `unsafePartial :: (Partial => a) -> a` at the call site.
- `Data.Array.head` (safe, Maybe) vs `Data.Array.Partial.head` (unsafe) — import the right one.

## 11. Functor / Applicative / Monad / Effect quick facts (+; book covers later)
- `Functor`: `map`/`<$>`; `Apply`: `<*>`; `Applicative`: `pure`; `Bind`: `>>=`; `Monad` = Applicative + Bind. `do` desugars to `bind`/`>>=`; `ado` for applicative do (+).
- Lift n-ary function over effects/validation: `Person <$> v1 <*> v2 <*> v3` (all errors collected with `V (Semigroup e)`/`Validation`, `Data.Validation.Semiring`, unlike `Either` which short-circuits at first Left).
- `traverse :: (a -> m b) -> t a -> m (t b)` and `sequence` in `Data.Traversable`; `traverse_`/`for_` (discard result) in `Data.Foldable`; `for`/`traverse` over Array with `Maybe`: all-or-nothing.
- `Effect` (`Effect`, `Effect.Console (log, logShow)`, `Effect.Ref`, `Effect.Class (liftEffect)`); `main :: Effect Unit`; `log :: String -> Effect Unit`. Run with `spago run`.
- `guard :: Alternative m => Boolean -> m Unit` (Control.Alternative); in Array: `guard true == [unit]`, `guard false == []`; in `Maybe`: `Just unit`/`Nothing`.
- `empty` from `Control.Plus` (Plus/Alternative): `Nil`/`[]`/`Nothing`.
- `Data.Map` (`Map k v`): `Map.empty`, `Map.insert`, `Map.lookup :: k -> Map k v -> Maybe v`, `Map.fromFoldable`, `Map.toUnfoldable`; keys need `Ord`. Import qualified: `import Data.Map as Map` (clashes with Prelude names like `filter`, `lookup`).
- Transformers/mtl: `Control.Monad.State` (`State`, `get`, `put`, `modify`, `evalState`, `runState`), `Reader`, `Writer`, `ExceptT` — from `transformers`/`mtl` packages.
- `Data.Either`: `Left e | Right a`; convention: `Left` = error. `Data.Maybe`: `Just/Nothing`, `isJust`, `isNothing`, `fromMaybe`, `maybe`, `fromJust` (partial).
- `Data.Function`: `on`, `flip`, `const`, `apply`, `applyFlipped` (`#`: `x # f # g` pipeline).
- `void :: f a -> f Unit`; `when`/`unless :: Boolean -> m Unit -> m Unit` (Control.Monad).

## 12. Gotchas checklist
1. Forgot `import Prelude` => operators/`map`/`show` unknown. Import constructors explicitly: `Maybe(..)`.
2. `Int` vs `Number`: `1` is Int, `1.0` Number; `/` only on Number/Field; use `div`/`mod` for Int; `Data.Int.toNumber`.
3. String concat is `<>`; no `++` (unless you define it) and no string interpolation.
4. Arrays: no cons-pattern; `head`/`tail`/`last`/`index` return `Maybe`; `Data.Array` functions often clash with `Data.List`/Prelude names -> qualify (`import Data.Array as Array`).
5. `where` bindings are scoped to one function clause set; indentation of the `where` body must exceed the declaration column.
6. `if` requires `else`; `case` branches must align.
7. Top-level polymorphic signatures need `forall`. `type`/`data` don't.
8. Orphan instances forbidden -> newtype wrap.
9. Records: use `:` in values/patterns, `::` in types, `=` in update (`r { x = 1 }`) — mixing these is a common parse error.
10. `show (Left 10)` ambiguous in PSCi/compiler -> annotate.
11. Non-tail recursion overflows the JS stack; convert to accumulator/tail form, folds, or `tailRecM`.
12. `foldr`/`foldl` argument order differs (see §8).
13. Partial functions: `Partial =>` propagates; `unsafePartial` only at the boundary; prefer `Maybe`.
14. Redundant/missing cases: missing => error (not warning); redundant => warning only in `spago build`, never shown in PSCi.
15. `newtype` requires exactly one constructor with exactly one field; otherwise use `data`.
16. Class instance heads for type constructors: `instance Functor Tree` (no param), not `Functor (Tree a)`; class on `Array a` needs parens: `instance Show a => Show (Array a)`.
17. A multi-param class without fundeps leaves ambiguous types; add `| a -> b` when one determines the other.
18. Naming: types/constructors/classes/modules start uppercase; values/functions/fields lowercase; primes allowed (`length'`); `_` alone is wildcard/section hole; `_foo` ok for unused.
19. Cannot partially define a type synonym recursively (`type T = Array T` rejected); introduce a `data`/`newtype`.
20. `<$>` on a `Tuple`/`Either` maps only the last type parameter (`Right`, second of Tuple).

## 13. Worked mini-examples
```purescript
-- Safe lookup in Array of records
findByName :: String -> Array { name :: String, age :: Int } -> Maybe { name :: String, age :: Int }
findByName n = Array.find (_.name >>> eq n)

-- Newtype with units + Show
newtype Point = Point { x :: Number, y :: Number }
instance Show Point where
  show (Point { x, y }) = "(" <> show x <> ", " <> show y <> ")"

-- Monoid via foldMap
import Data.Monoid.Additive (Additive(..))
total = unwrap (foldMap Additive [1, 2, 3])        -- 6 ; simpler: sum [1,2,3]

-- Row-polymorphic helper
fullName :: forall r. { first :: String, last :: String | r } -> String
fullName p = p.first <> " " <> p.last

-- Maybe chaining with do
both :: Maybe Int -> Maybe Int -> Maybe Int
both ma mb = do
  a <- ma
  b <- mb
  pure (a + b)
```
