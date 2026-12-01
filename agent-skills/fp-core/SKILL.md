---
name: fp-core
description: Functional programming rules for new code in any language: sum types, immutability, pure core with IO at the edge, no loops in logic. Manual use when writing, refactoring or reviewing code.
disable-model-invocation: true
---

# fp-core

Scope: new and changed code only. Leave existing code alone unless told to refactor it. Match the codebase's idiom and libraries; add no FP dependency.

Language notes: `references/{ts,py,hs,el}.md`. Read only the one in use. Read `references/patterns.md` only for non-trivial design or a refactor.

## Rules

1. **Model with types.** State is a sum type (tagged union, sealed type, enum with payload). No boolean flags or nullable field combinations. Illegal states unrepresentable. Match exhaustively, no catch-all on a closed set.
2. **Parse at the edge.** Turn raw input into precise types once (smart constructor, newtype or branded id, unit types). Inside, trust the types; do not re-validate.
3. **Immutable by default.** Bindings are const/final/val. Never reassign or mutate arguments. Update by copy. Mutate only locally, and never let it escape.
4. **Pure core, effectful shell.** IO, clock, randomness, logging, env and network happen only at the outer edge. Core functions take values and return values, or a description of effects for the shell to run. Pass dependencies as arguments.
5. **No loops in logic.** Use map, filter, fold, flatMap, zip, groupBy, traverse. Loops and index math only at the edge or in a measured hot path.
6. **Errors are values.** Option/Result for expected failure. Exceptions only at the edge or for bugs. Combine many Results with traverse; collect validation errors instead of stopping at the first.
7. **State is transitions.** `update(state, event) -> (state, effects)`. No globals, singletons or shared mutable state.
8. **Small composable functions.** One job, honest signature (no hidden effects, same input gives same output), named for what it returns. Compose with pipelines and higher-order functions; prefer a record of functions to inheritance.
9. **Test the core without mocks.** Plain inputs and outputs. Property tests for round-trips and idempotence.

## Breaking a rule

Allowed for a measured hot path, a language gap, or when the codebase's idiom is clearer. Say why in one line.

## Writing

Types first, then the pure function, then wire the edge.

## Reviewing

Flag each, with location and fix in one line:
- reassigned binding or mutated argument
- loop in logic
- boolean flag plus nullable fields
- throw for an expected failure
- IO or clock inside a calculation
- catch-all branch on a closed set
- primitive standing in for a domain concept
- global or shared mutable state
