# TypeScript / JavaScript

- Bindings: `const` only. `let` needs a reason. Use `readonly` fields, `ReadonlyArray<T>`, `Readonly<T>`, `as const`. Update with spread: `{ ...s, x }`, `[...xs, y]`.
- Sum types: discriminated union, `type S = { kind: "idle" } | { kind: "loading"; id: Id } | { kind: "done"; data: D }`. Exhaustive switch ending in `default: { const _: never = s; return _; }`. Use string-literal unions instead of `enum`.
- Brands: `type UserId = string & { readonly __brand: "UserId" }`, created only by a parse function.
- Errors: `type Result<T, E> = { ok: true; value: T } | { ok: false; error: E }`. Reuse a Result type or library if the codebase has one. `T | undefined` is fine for a plain Option. `throw` only at the edge.
- Parsing: validate unknown input once at the edge into the precise type (use zod or similar if already a dependency). Never `any`; use `unknown` and narrow.
- Loops: `map`, `filter`, `reduce`, `flatMap`, `Object.fromEntries`, `Map`/`Set` built from iterables. No `forEach` or `for` that pushes into an outer array in logic. `for...of` at the edge is fine.
- Effects: `fetch`, `Date.now()`, `Math.random()`, `console` and DOM stay at the edge; pass them in as parameters. `async` functions only at the edge.
- Avoid: classes with mutable fields, `this`, `null` plus `undefined` mixes, mutating `.sort()` / `.reverse()` / `.splice()` on shared arrays (use `toSorted`, `toReversed`, `toSpliced`).
