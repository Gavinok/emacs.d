# Emacs Lisp

- Files start with `lexical-binding: t`. Bind with `let` / `let*`. No `setq` on globals or `defvar` mutation in logic; `defvar` / `defcustom` are for configuration only.
- Records: `cl-defstruct` for data; update by building a new one (or `copy-<name>` and `setf` the copy inside one helper), never `setf` a struct you were passed. Sum types: a tagged list `(kind . payload)` or a struct with a `kind` slot, dispatched with `pcase` (use `pcase-exhaustive` on closed sets).
- Errors: return `(ok . value)` / `(err . reason)` or `nil` for "no result" when `nil` is not a valid value. `user-error` and `signal` only in interactive commands, the boundary.
- Loops: `seq-map`, `seq-filter`, `seq-reduce`, `mapcar`, `seq-group-by`, `seq-uniq`, `thread-first` / `thread-last`. `cl-loop` is fine for a pure collect or reduce. No `dolist` that `push`es into an outer variable in logic.
- Destructive functions: `sort`, `nreverse`, `nconc`, `delete`, `setcar`, `setf` on arguments mutate shared structure. Copy first (`(sort (copy-sequence xs) pred)`) or use the non-destructive form (`reverse`, `append`, `remove`, `seq-remove`).
- Effects: buffers, point, windows, `message`, files, processes and `current-time` belong in the interactive command. Helpers take strings and lists and return values. For text work, wrap `with-temp-buffer` in one small function that takes and returns a string.
- Dependencies: pass functions or options as arguments instead of reading dynamic variables from inside helpers.
