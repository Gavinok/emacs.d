# cl-types

A gradual type checker for Common Lisp that any implementation can use,
packaged as a SLY contrib. It is modeled on the SBCL-only checker in
`lisp/cl` of Gavin's emacs.d (slynk-types, slynk-flymake, sly-flymake,
sly-flymake-hints), with the type logic moved into plain ANSI CL and
everything an implementation knows behind a client protocol.

Status: a scaffold. It checks calls against known signatures, with `let`,
`if`, `the`, narrowing and inferred `defun` results; remembers signatures
across buffers and re-checks callers when one changes; checks structs,
classes, methods and conditions; and works out which conditions a function
can signal. It runs on SBCL 2.6.11, CCL 1.13, ECL 21.2.1 and Miser (built
from source, Dec 30).

There is one Emacs front end: `sly-flymake`, one directory up. On SBCL it
keeps using slynk-flymake; on any other Lisp, or when slynk-flymake fails,
it asks cl-types instead (`slynk/slynk-cl-types.lisp` answers in
slynk-flymake's shape).

The names (`cl-types`, `slynk-cl-types`) are placeholders.

## Layout

| Layer | Files | Knows about |
|---|---|---|
| Core | `cl-types.asd`, `src/` | Portable CL on alexandria, Eclector and ctype. Takes text or forms, returns diagnostics and hints. Runs in CI. |
| Clients | `src/clients/{sbcl,ccl,ecl,miser}.lisp` | What one implementation knows, through its supported interfaces. |
| Slynk module | `slynk/slynk-cl-types.lisp` | `check-buffer` and `scan-system`, answering in slynk-flymake's shape: `(:diagnostics … :hints … :signals … :stale …)`. No SLY packages used. |
| Tests | `test/` | Regression tests, the SBCL comparison, an end-to-end test through your sly-flymake. |

## Try it

In Emacs, nothing to set: `sly-flymake-portable-directory` defaults to this
directory. Set it to nil to check SBCL only.

On a connection that isn't SBCL, the first check loads `load.lisp` and the
Slynk module, which load the system with Quicklisp when the image has it
(fetching the libraries), and with ASDF otherwise. When the answer lists
other buffers as stale (their callers' signatures changed), sly-flymake
re-checks them.

## Dependencies

| Library | Replaces | Notes |
|---|---|---|
| [Eclector](https://github.com/s-expressionists/Eclector) | the hand-made position-recording readtable, `#.`/`#+` handling, scratch packages, finding atoms by spelling | Gives every form's range, atoms included. Symbols the image doesn't have are read as uninterned symbols, so nothing is interned. Its RECOVER restart carries on after a read error. |
| [ctype](https://github.com/s-expressionists/ctype) | relying on each Lisp's `subtypep` | Same answers on every Lisp. The host's `subtypep` is still asked too, and a relation either one proves counts. |
| [alexandria](https://gitlab.common-lisp.net/alexandria/alexandria) | hand-written lambda-list parsing | `parse-ordinary-lambda-list`, `make-keyword`. |

All three are on Quicklisp. Two problems with ctype as of December 2026:

- **It doesn't load on CCL 1.13**: it calls `standard-char-p` on `(code-char i)`
  for every code, and CCL returns NIL for surrogates.
  `patches/ctype-ccl-code-char.patch` is the one-line fix, which could go upstream.
- **On SBCL 2.6.11 it says SIMPLE-STRING isn't a subtype of STRING** (its
  STRING leaves out `(array nil (*))`). The host's `subtypep` covers this,
  which is one reason both are asked.

Eclector and ctype load on Miser with Miser's own ASDF and its closer-mop
port (`tests/bench/deps/` in Miser's tree). trivial-arguments and
trivial-package-local-nicknames were tried as well and don't support Miser,
so arity still comes from each client's few lines.

From a REPL or in CI:

```lisp
(load "/path/to/cl-types/load.lisp")   ; or (ql:quickload "cl-types")
(let ((text (cl-types:read-file-text "foo.lisp")))
  (cl-types:print-diagnostics (cl-types:check-string text) text))
```

Tests:

```sh
# ASDF has to find alexandria, eclector and ctype, e.g. through CL_SOURCE_REGISTRY
sbcl --non-interactive --load test/run-tests.lisp
ccl --batch --load test/run-tests.lisp --eval '(quit)'
# through sly-flymake (SLY_FLYMAKE_DIR is lisp/cl, one directory up)
SLY_DIR=/path/to/sly SLY_FLYMAKE_DIR=/path/to/emacs.d/lisp/cl LISP=ccl \
  emacs -Q --batch -l test/sly-flymake-test.el    # also LISP=ecl, sbcl
SLY_DIR=/path/to/sly SLY_FLYMAKE_DIR=… SLY_MISER_DIR=/path/to/sly-miser \
  LISP=miser LISP_ARGS="-l setup.lisp -i" emacs -Q --batch -l test/sly-flymake-test.el
ccl --batch --load test/compare.lisp --eval '(quit)'   # then:
sbcl --non-interactive --load test/compare.lisp        # writes test/COMPARISON.md
```

## What it does

Taken from the emacs.d checker:

- **DYNAMIC.** An unknown value is `(:dyn . t)`, not `t`, so untyped code is
  quiet. After `(stringp x)` an untyped `x` is `(:dyn . string)`, "unknown
  but at least a string". Each DYNAMIC carries a reason, such as "argument x
  has no declared type".
- **Severities.** `:type-error` when the types can never overlap, so the
  call fails every time it runs. `:type-warning` when a known type may not
  fit, for example `(or string null)` passed to `char`. `:type-note` for
  `(reveal-type form)`. `*strictness*` `:certain` turns warnings off.
- **Inferred results across functions.** Every `defun`'s result is known to
  the others, whatever their order, settled by repeating the pass.
- **Narrowing** on predicates, `typep`, `null`, `not`, `and`, `or`, `when`,
  `unless`, `cond` and `typecase`.
- **Buffer first.** The buffer's own `declaim`s and `defmacro`s win over the
  image, so an edited lambda list or macro is checked as written.
- **No side effects.** Read with Eclector: nothing is interned in your
  packages, `#.` is read but never run, `#+`/`#-` are evaluated against
  `*features*`.
- **Hints.** The same hint plists slynk-flymake sends (`:return`, `:bind`,
  `:signature`, `:signals`), so sly-flymake-hints draws `→` and `∈` as it
  does for SBCL.

Added since the first scaffold:

- **Across buffers.** Every checked buffer's signatures go into one store in
  the image, keyed by package and name. A call in another buffer is checked
  against them, and when a buffer's signatures change, the answer lists the
  buffers that call them (`:stale`) so they can be checked again.
  `scan-system` fills the store from a whole ASDF system.
- **Undefined functions.** A call to a function nothing defines is a
  warning, as SBCL's style warning is (`*report-undefined*`).
- **Structs and classes.** `defstruct` accessors, constructors, predicates
  and slot types; `defclass` and `define-condition` initargs and slot
  types, checked in `make-instance`, `make-condition`, `error`, `signal`,
  `warn` and `cerror`; accessors on the wrong type. Classes in the image are
  read through closer-mop. A user class is never a built-in type, so an
  accessor on a number is an error.
- **Generic functions.** A generic function's signature is the union of its
  methods' specializers, from the buffer and the image, so a call no method
  can take is an error.
- **Conditions.** Each function's signature says which conditions it can
  signal: from `error`/`signal`/`warn` calls, known CL functions
  (`*known-signals*`, such as `parse-integer` and `open`) and the functions
  it calls, less what `handler-case` and `ignore-errors` catch. Sly-flymake
  shows them as signal sites, and marks an error that can escape a function
  named in `*boundaries*`.

What's checked: argument counts, keyword names, odd keyword lists, argument
and keyword types, `the`, `setq` and `let` against declarations, `defvar`
against a `declaim type`, a `defun`'s result against its `declaim ftype`,
local function arity in `flet`/`labels`, and code inside user macros (the
error points at the macro call). Standard macros handled directly: `when`,
`unless`, `cond`, `and`, `or`, `case`, `typecase`, `dolist`, `dotimes`,
`push`, `incf`, `decf`, `setf` of a variable, `multiple-value-bind`,
`destructuring-bind`, `handler-case`, `handler-bind`, `ignore-errors`,
`with-output-to-string`, `with-open-file`.

## The client protocol

Every question the checker asks goes through a generic function that
dispatches on a client, as Eclector does (`src/protocol.lisp`):

| Generic function | Returns |
|---|---|
| `(function-signature client name env)` | a `signature` or NIL |
| `(variable-type client name env)` | a declared type or NIL |
| `(infer-form client operator form env)` | the form's type, or NIL to decline |
| `(narrow client predicate)` | what `(predicate x)` proves about `x` |
| `(expand-p client operator)` | whether a macro call may be expanded |
| `(type-relation client a b)` | `:subtype`, `:disjoint`, `:overlap` or `:unknown` |
| `(type-meet/type-join/type-minus client a b)` | a type |
| `(literal-type client object)` | the type of a constant |

The clients that ship:

- `portable-client`: the bundled signature table (`src/signatures.lisp`,
  written as `(function args result)` like a `declaim ftype`), and
  `cl:subtypep` for the type algebra.
- `sbcl-client`: adds `sb-introspect:function-type` for every function in the
  image, and `sb-cltl2` for declaimed ftypes and variable types. No
  `sb-kernel` or `sb-int`, so an SBCL release can't break it.
- `ccl-client`: adds the arity of every function in the image from
  `ccl:arglist`, and declared variable types from `ccl:variable-information`.
- `ecl-client`: adds arity from `ext:function-lambda-list`.
- `miser-client`: adds arity from `miser-ext:function-lambda-list`.

`make-default-client` picks the one for the running implementation.

A library types its own macro without it being expanded:

```lisp
(defmethod cl-types:infer-form ((c cl-types:client) (op (eql 'with-db)) form env)
  (cl-types:infer-body (cddr form) env))
```

A whole client of your own, for example with ctype's `subtypep` in place of
the host's:

```lisp
(defclass my-client (cl-types:sbcl-client) ())
(defmethod cl-types:type-relation ((c my-client) a b) ...)
(setf slynk-cl-types:*client* (make-instance 'my-client))
```

## Compared with SBCL at safety 3

`test/compare.lisp` runs `test/cases.lisp` (50 top-level cases) through
SBCL 2.6.11's `compile-file` with `(optimize (safety 3))` and through
cl-types with each client, and writes `test/COMPARISON.md`.

- cl-types flags all 31 cases that SBCL gives a full WARNING for, and 42
  of the 50 in all, with the same answer from the SBCL, portable, CCL, ECL
  and Miser clients.
- It is finer than SBCL: SBCL points at the whole call, cl-types at the
  argument that's wrong (`"abc"` in `(car "abc")`, `:foo` in
  `(parse-integer "12" :foo 1)`).
- It also flags ones SBCL doesn't: a `defvar` whose value conflicts with
  its `declaim type`, `dolist` over a string, `(or string null)` passed to
  `char` (a warning, as in your relaxed mode), a struct slot given the wrong
  type, a wrong or unknown initarg in `make-instance` or a condition, a class
  accessor on a number, and a call no method can take.
- Undefined functions are now flagged as SBCL does. Neither catches a type
  error inside `loop`.

## What isn't portable, or isn't here yet

From the emacs.d checker, what can't be done the same way portably:

- **SBCL's own compile pass.** slynk-flymake compiles each form with SBCL to
  get the compiler's warnings, then runs slynk-types on top. A portable
  checker can't count on any compiler's warnings, so the walker does that
  work itself. A client could add its compiler's warnings later.
- **SBCL's type algebra.** slynk-types uses SBCL's internal type objects for
  union, intersection and negation. Here it goes through `cl:subtypep`,
  whose answers differ between implementations (CCL says "don't know" more
  often), behind `type-relation` so a portable library such as ctype can
  replace it.
- **Declaimed ftypes in the image on CCL.** CCL's `function-information`
  doesn't return them, so on CCL only the buffer's `declaim`s count.
- **Your readtable.** Eclector reads with its own readtable, so reader macros
  your image added to the host readtable (named-readtables included) aren't
  used, where the emacs.d checker read with the readtable in effect.
- **Miser's proclaimed function types** are only in an internal package
  (`miser-internal/compiler/convert`), so the Miser client doesn't use them.
- **Miser under SLY** needs the Slynk port in your emacs.d (`sly-miser.el`,
  from the sly-miser branch), since SLY has no Miser backend.
- **Timeouts.** There's no portable way to interrupt a check in the Lisp.
  sly-flymake gives up after its own timeout; SLY runs the check on a
  worker thread where the Lisp has threads.
- **Buffer macros' `&environment`** is always NIL, since ANSI has no way to
  make one.
- **Miser under SLY** has to load ASDF and the libraries before Slynk starts
  (`-l setup.lisp -i`), since a source build of Miser doesn't ship ASDF.

- **Typed holes, REPL input checking and sync marks** stay SBCL-only:
  sly-flymake asks slynk-flymake for them, and cl-types has no answer yet.

Not in this scaffold yet: `handler-bind` and restarts in the conditions
analysis (only `handler-case` and `ignore-errors` catch), method
combinations beyond the primary methods, `loop`, multiple values beyond the
first, and `setf` of places other than variables and struct or class
accessors.
