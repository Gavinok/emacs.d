# Test results, 2026-12-30

Libraries: Eclector 1088a79, ctype fc4f0ae with patches/ctype-ccl-code-char.patch, alexandria and closer-mop from Ubuntu 24.04 (cl-alexandria 20211025, cl-closer-mop 20220227), acclimation 9339b92. Miser eee26d5 built from source, with ASDF 3.3.7 and closer-mop patched by Miser's ports.

```
$ sbcl run-tests
cl-types tests on SBCL 2.6.11, client SBCL-CLIENT
0 failures
```
```
$ ccl run-tests
cl-types tests on Clozure Common Lisp Version 1.13 (v1.13) LinuxX8664, client CCL-CLIENT
0 failures
```
```
$ ecl run-tests
cl-types tests on ECL 21.2.1, client ECL-CLIENT
0 failures
```
```
$ miser run-tests
cl-types tests on Miser dev, client MISER-CLIENT
0 failures
```
```
$ LISP=ccl emacs --batch -l test/sly-flymake-test.el  (your sly-flymake on cl-types-fallback, SLY 7035062, Emacs 29.3)
PASS SLY connects
implementation: Clozure Common Lisp, checked by cl-types
PASS one type error: ("sly-flymake-type-error \"name\" name is a string, but the second argument of + must be a number")
PASS at NAME in (+ 1 name): "sly-flymake-type-error \"name\" name is a string, but the second argument of + must be a number"
PASS → hint for LABEL's result
PASS ∈ hint for NAME
PASS an error that gets out of MAIN is reported: ("sly-flymake-signal-warning \"(parse-port s)\" main doesn't handle parse-error")
PASS a result from another buffer is checked: ("sly-flymake-type-error \"(helper-of-lib)\" (helper-of-lib) is a simple-string, but the first argument of char-code must be a character")
PASS changing it checks the caller's buffer again
0 failure(s)
```
```
$ LISP=ecl emacs --batch -l test/sly-flymake-test.el  (your sly-flymake on cl-types-fallback, SLY 7035062, Emacs 29.3)
PASS SLY connects
implementation: ECL, checked by cl-types
PASS one type error: ("sly-flymake-type-error \"name\" name is a string, but the second argument of + must be a number")
PASS at NAME in (+ 1 name): "sly-flymake-type-error \"name\" name is a string, but the second argument of + must be a number"
PASS → hint for LABEL's result
PASS ∈ hint for NAME
PASS an error that gets out of MAIN is reported: ("sly-flymake-signal-warning \"(parse-port s)\" main doesn't handle parse-error")
PASS a result from another buffer is checked: ("sly-flymake-type-error \"(helper-of-lib)\" (helper-of-lib) is a simple-string, but the first argument of char-code must be a character")
PASS changing it checks the caller's buffer again
0 failure(s)
```
```
$ LISP=sbcl emacs --batch -l test/sly-flymake-test.el  (your sly-flymake on cl-types-fallback, SLY 7035062, Emacs 29.3)
PASS SLY connects
implementation: SBCL, checked by slynk-flymake
PASS one type error: ("sly-flymake-type-error \"name\" argument 2 of + is simple-string, which can never be number")
PASS at NAME in (+ 1 name): "sly-flymake-type-error \"name\" argument 2 of + is simple-string, which can never be number"
PASS → hint for LABEL's result
PASS ∈ hint for NAME
PASS an error that gets out of MAIN is reported: ("sly-flymake-signal-warning \"(parse-port s)\" main doesn't handle parse-error (from parse-integer)")
0 failure(s)
```
```
$ LISP=miser emacs --batch -l test/sly-flymake-test.el  (your sly-flymake on cl-types-fallback, SLY 7035062, Emacs 29.3)
PASS SLY connects
implementation: Miser, checked by cl-types
PASS one type error: ("sly-flymake-type-error \"name\" name is a string, but the second argument of + must be a number")
PASS at NAME in (+ 1 name): "sly-flymake-type-error \"name\" name is a string, but the second argument of + must be a number"
PASS → hint for LABEL's result
PASS ∈ hint for NAME
PASS an error that gets out of MAIN is reported: ("sly-flymake-signal-warning \"(parse-port s)\" main doesn't handle parse-error")
PASS a result from another buffer is checked: ("sly-flymake-type-error \"(helper-of-lib)\" (helper-of-lib) is a simple-string, but the first argument of char-code must be a character")
PASS changing it checks the caller's buffer again
0 failure(s)
```
```
$ (in emacs.d/lisp/cl) emacs --batch -l sly-flymake-test.el -f ert-run-tests-batch   (your own suite, on cl-types-fallback)
Ran 100 tests, 99 results as expected, 0 unexpected, 1 skipped (2026-12-30 13:24:40+0000, 41.127728 sec)
```
