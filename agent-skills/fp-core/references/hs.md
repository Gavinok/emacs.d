# Haskell / PureScript

Already idiomatic, so only the traps.

- Types: model state as a sum type, never `Bool` plus `Maybe` pairs. One constructor per state, payload on the constructor. Prefer `newtype` ids and `Text` over `String` for domain values. Turn on `-Wincomplete-patterns` (and treat it as an error); avoid wildcard `_` on closed types so new constructors break the build.
- Smart constructors: do not export the data constructor; export a function returning `Maybe`/`Either`.
- Partial functions: no `head`, `fromJust`, `!!`, `read`, `error` in logic. Use pattern matching, `uncons`, `readMaybe`, `Either`.
- Errors: `Either e a`; combine with `traverse`/`for`; use `Validation` or an applicative that collects errors where several can fail.
- Loops: `map`, `filter`, `foldl'`, `mapMaybe`, `traverse`, `zipWith`. No hand-rolled recursion where a combinator exists. Explicit recursion only with a clear structural base case.
- Effects: `IO` / `Effect` / `Aff` only in `main`, handlers and the update's returned effects. The core is pure functions. A record of functions is a fine dependency interface.
- State: `update :: Model -> Msg -> (Model, [Effect])` (Elm architecture; Flame in PureScript). Keep `Model` and `Msg` sum types and records, no `IORef`/`Ref` shared state in logic.
- Performance: strict fields (`!`) and `foldl'` for big state, `Data.Map` over assoc lists.
- Style: pipelines with `.`, `<$>`, `>>=`, `&`; do not nest `do` blocks where a `traverse` reads clearer.
