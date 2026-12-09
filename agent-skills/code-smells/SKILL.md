---
name: code-smells
description: Catalogue of code smells and the transformation that fixes each, collected from real reviews. Manual use when reviewing or refactoring, or to study.
disable-model-invocation: true
---

# code-smells

Smell → transformation. One line of why. Add new entries at the bottom of a section.

## Types

**Magic rank** `rank(state) >= 4` → named predicate `hasIssuedCredential(state)`.
Why: the number encodes a meaning nobody can read.

**Same set defined twice** `ISSUED_STATES`, `ISSUANCE_COMPLETE` → one predicate in the shared lib.
Why: two copies drift.

**Set widened to accept input** `Set<string | undefined>` → predicate taking the raw type.
Why: widening the set erases the enum.

**Field implied by the tag** `{ state: 'verified', verified: true }` → `{ state: 'verified' }`.
Why: two sources of truth can disagree.

**Bag of optionals** `{ state; error?; proof? }` → discriminated union, `error` only on `abandoned`.
Why: makes illegal combinations unrepresentable.

**Duplicate returns for narrowing** — leave them. TS needs them to narrow. Not a smell.

## Boundaries

**`unknown` in the core** `verified: unknown` → `parseAgentVerified(raw): boolean` at the edge.
Why: parse, don't validate.

**Unchecked date** `new Date(input)` → parse and reject `Invalid Date` at the edge.

**Clock in logic** `Date.now()` / `new Date()` inside a decision → pass `now` in.
Why: pure, testable, one timestamp per transaction.

**Fallback reads the clock** `catch → return Date.now()` → return a neutral value (`0`).

## Data

**Mutating builder** `const o = {...}; delete o.type; for … o[k] = …` →
`Object.fromEntries(entries.map(([k, { type: _t, ...rest }]) => [k, rest]))`.

**Lookup inside a loop** `xs.map((x, i) => xs.findIndex(…) < i)` → precompute a `Map` once.
Why: O(n²) → O(n).

```ts
const firstIndex = new Map(xs.map(({ name }, i) => [name, i] as const).reverse());
```

## Effects

**Unbounded `Promise.all` against a shared server** → sequential, or bounded concurrency.
Why: bursts can overload the upstream; check whether parallel even helps first.

**Unguarded state write** `updateState(id, s)` → remove it; only the guarded `advance` path writes.

**Mutable registry with a `reset()` test seam** → build the list once (a provider token), override it in tests.
Low priority if registration happens once at startup.

## Database

**Constraint added to a live table** `ADD CONSTRAINT … CHECK` →
backfill bad rows first, then add the constraint.
Why: old rows fail the migration.
`NOT VALID` + `VALIDATE` only avoids the lock if they commit separately; inside one migration
transaction it buys nothing.

**Editing a shipped migration** → new migration. Unshipped (only on your branch) is fine to edit.
