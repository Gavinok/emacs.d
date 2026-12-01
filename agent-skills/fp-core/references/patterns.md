# Patterns

Pseudocode, language neutral.

**Parse, do not validate.** `parseEmail(raw) -> Result<Email, Err>`. Everything past the edge takes `Email`, never `string`.

**State machine as a sum type.**
```
State = Lobby | Swiping(deck, liked) | Matched(place)
step(State, Event) -> (State, [Effect])
```
Impossible combinations (`Matched` with no place) cannot be built. One total `step`, one case per state and event.

**Effects as data.** The core returns `[Fetch(url), Save(x)]`; a small interpreter at the edge runs them. The core tests need no mocks.

**Replace a flag parameter** `f(x, isAdmin)` with a sum type `Role = Admin | Member`, or two functions.

**Option and Result chaining.** `parse(a) >>= validate >>= save` stops at the first failure. To collect all failures, validate fields independently and combine (applicative / `traverse`), not short-circuit.

**Fold with identity.** If results combine with an associative operation and an identity (sum, merge maps, concat, min), write `fold(combine, identity, items)`. It replaces a loop with an accumulator, and it parallelizes.

**Dependencies as a record of functions.** `{ now, fetch, save }` passed to the shell code; the core never sees it.

**Refactoring a loop with mutation.**
1. List what leaves the function (the outputs) and what it reads (the inputs).
2. Move IO and clock reads out to the caller and pass the values in.
3. Turn each accumulator into a fold or map/filter; a loop with two accumulators becomes one fold over a small record, or two passes.
4. Return a new value; the caller does the writing.

**Property tests.** Round trip: `decode(encode(x)) == x`. Idempotence: `f(f(x)) == f(x)`. Order independence for folds. Invariants of `step`: no reachable illegal state.
