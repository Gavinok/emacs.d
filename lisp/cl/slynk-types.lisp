;;;; slynk-types.lisp: a gradual type checker for Common Lisp, for Flymake.
;;;;
;;;; Prototype, SBCL only (uses sb-kernel's type algebra and info database).
;;;;
;;;; Two ways in:
;;;;   (slynk-types:check-toplevels ITEMS ...)  used by slynk-flymake: checks a
;;;;       buffer's forms without running them and returns diagnostics and inlay
;;;;       hints with 0-based character offsets.
;;;;   (slynk-types:check-form FORM)            one form at the REPL, with the
;;;;       daemon-style re-check of callers when a definition changes.
;;;;
;;;; What it adds to SBCL's own compile-time checks:
;;;;   * a DYNAMIC type ("unknown", like mypy's Any) distinct from T, so
;;;;     untyped code is quiet and typed code gets "may fail" warnings
;;;;   * inferred result types trusted across functions (SBCL ignores them
;;;;     outside the file), with every caller re-checked when one changes
;;;;   * occurrence typing on TYPEP, predicates, AND, OR, NOT
;;;;   * CLOS: generic function arguments against method specializers,
;;;;     MAKE-INSTANCE initargs against slot :TYPE, readers' slot types
;;;;   * REVEAL-TYPE, as in mypy
;;;;
;;;; Severities: :TYPE-ERROR (the types can never overlap, so the call fails
;;;; every time it runs), :TYPE-WARNING (it may fail), :TYPE-NOTE.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-cltl2)
  (require :sb-introspect))

(defpackage #:slynk-types
  (:use #:cl)
  (:export #:check-toplevels #:check-form #:check-defun #:reveal-type
           #:*strict* #:*loaded-date* #:print-diagnostics #:reset #:signature-of
           #:install #:uninstall))

(in-package #:slynk-types)

(defvar *loaded-date* (get-universal-time))

;;; ------------------------------------------------------------------
;;; Types: a SBCL ctype, or (:DYN . ctype) for a gradual type. (:DYN . T) is
;;; plain DYNAMIC. (:DYN . STRING) is "unknown, but at least a string", which
;;; is what an untyped value becomes after a STRINGP test (Elixir's
;;; dynamic(string())).

(defun ct (spec) (sb-kernel:specifier-type spec))
(defun safe-ct (spec)
  "SPEC as a ctype, or NIL when it is not a known type (an undefined
DEFTYPE, a class the image doesn't have yet)."
  (let ((ty (ignore-errors (ct spec))))
    (and ty (not (sb-kernel:contains-unknown-type-p ty)) ty)))
(defparameter +t+ sb-kernel:*universal-type*)
(defparameter +nil+ sb-kernel:*empty-type*)
(defparameter +null+ (ct 'null))
(defparameter +not-null+ (ct '(not null)))

(defvar *dyn-reasons* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "(:DYN . TYPE) -> why the checker knows no more than TYPE: a sentence that
says what to declare, for the type at point when it says 'type unknown'.")

(defun dyn (&optional (ty +t+) reason)
  "An unknown value known to be of type TY. REASON says why it isn't known."
  (let ((d (cons :dyn ty)))
    (when reason (setf (gethash d *dyn-reasons*) reason))
    d))
(defun dyn-p (ty) (consp ty))
(defun base (ty) (if (dyn-p ty) (cdr ty) ty))
(defun dyn-reason (ty) (and (dyn-p ty) (values (gethash ty *dyn-reasons*))))
(defun unknown-p (ty) (and (dyn-p ty) (eq (base ty) +t+)))

(defun because (fmt &rest args)
  "A reason for DYN, names in lower case."
  (let ((*print-case* :downcase)) (apply #'format nil fmt args)))

(defun join (a b)
  (cond ((null a) b) ((null b) a)
        ((or (dyn-p a) (dyn-p b))
         (dyn (sb-kernel:type-union (base a) (base b)) (or (dyn-reason a) (dyn-reason b))))
        (t (sb-kernel:type-union a b))))

(defun meet (a b)
  (let ((m (sb-kernel:type-intersection (base a) (base b))))
    (if (or (dyn-p a) (dyn-p b)) (dyn m (or (dyn-reason a) (dyn-reason b))) m)))

(defun minus (a b)
  (let ((m (sb-kernel:type-intersection (base a) (sb-kernel:type-negation (base b)))))
    (if (dyn-p a) (dyn m (dyn-reason a)) m)))

(defun same-type-p (a b)
  (and (eq (dyn-p a) (dyn-p b)) (sb-kernel:type= (base a) (base b))))

(defun show (ty)
  "TY as a type specifier. (:DYN . X) shows as X: for a person, \"an
unknown value known to be a string\" is a string."
  (cond ((and (dyn-p ty) (eq (base ty) +t+)) 'dynamic)
        (t (sb-kernel:type-specifier (base ty)))))

(defun from-values (vt)
  "Single value of a values type. A T result from a stub becomes DYNAMIC:
the stdlib says T when it means 'depends', as GETHASH and AREF do."
  (let ((ty (sb-kernel:single-value-type vt)))
    (if (eq ty +t+) (dyn) ty)))

(defvar *spelling* :message
  ":MESSAGE spells an array index (AND FIXNUM UNSIGNED-BYTE), close and
standard; :HINT spells it FIXNUM, the type you'd declare for one.")

(defun simplify-spec (spec)
  "Spell the types SBCL derives in standard CL, the way a person would
write them, without SBCL's internal names."
  (cond ((or (equal spec `(mod ,array-dimension-limit))
             (equal spec `(integer 0 (,array-dimension-limit)))
             ;; How newer SBCLs print it, the limit being a power of two there.
             (and (= (logcount array-dimension-limit) 1)
                  (equal spec `(unsigned-byte ,(1- (integer-length array-dimension-limit))))))
         (if (eq *spelling* :hint) 'fixnum '(and fixnum unsigned-byte)))
        ((and (consp spec) (eq (car spec) 'simple-array)
              (member (second spec) '(character base-char))
              (consp (third spec)) (null (cdr (third spec))))
         'simple-string)
        ;; (or list (simple-array * (*)) sb-kernel:extended-sequence) and
        ;; the like: SBCL's spelling of SEQUENCE
        ((and (consp spec) (eq (car spec) 'or)
              (member 'sb-kernel:extended-sequence spec))
         (let ((rest (remove 'sb-kernel:extended-sequence (cdr spec))))
           (if (and (member 'list rest)
                    (some (lambda (x) (or (member x '(vector simple-vector))
                                          (and (consp x) (member (car x) '(simple-array array vector)))))
                          rest))
               'sequence
               (simplify-spec (if (cdr rest) (cons 'or rest) (car rest))))))
        ((consp spec) (mapcar #'simplify-spec spec))
        (t spec)))

(defun replace-word (s old new)
  (loop for p = (search old s) while p
        do (setf s (concatenate 'string (subseq s 0 p) new (subseq s (+ p (length old))))))
  s)

(defun type-string (ty &optional (spelling :message))
  "A short, readable spelling of TY for messages, or with SPELLING :HINT
for inlay hints."
  (let ((*print-case* :downcase) (*print-pretty* nil) (*print-length* 6) (*print-level* 4)
        (*spelling* spelling))
    (replace-word (prin1-to-string (subst :%dynamic 'dynamic (simplify-spec (show ty))))
                  ":%dynamic" "dynamic")))

(defun hint-type (ty) (type-string ty :hint))

;;; ------------------------------------------------------------------
;;; Settings and state

(defvar *strict* :relaxed
  "NIL: TYPE-ERRORs only (Dialyzer-like: only code that can never work).
:RELAXED (default): also TYPE-WARNINGs, but not for the two mismatches
ordinary CL code is full of: a number passed where a narrower number is
wanted (an INTEGER where an array index is), and an array passed where a
narrower array or sequence is wanted. A declared T counts as DYNAMIC.
:PEDANTIC: every TYPE-WARNING.")

(defvar *report-undefined* t
  "Warn about calls to unknown functions. Off under Flymake, which gets
SBCL's own (better) undefined-function warnings.")

(defvar *opaque-macros* '() "Macros never expanded; a call to one is DYNAMIC.")
(defvar *macro-env* nil "A lexical environment holding the buffer's own macros.")

(defstruct diag severity where message form context)
(defvar *diags* '())
(defvar *where* nil "Name of the definition being checked.")
(defvar *context* nil "The innermost form the user wrote, around the current one.")

(defvar *collect* nil "Collect inlay hints and types as well as diagnostics.")
(defvar *hints* '() "List of (kind form . data), newest first.")

(defun short (form)
  (let ((*print-length* 4) (*print-level* 3) (*print-case* :downcase)
        (*print-pretty* t) (*print-right-margin* most-positive-fixnum))
    (prin1-to-string form)))

(defun report (severity form fmt &rest args)
  "FORM is what to point at: the argument, the binding, the call."
  (when (or (member severity '(:type-error :type-note)) *strict*)
    (push (make-diag :severity severity :where *where* :form form :context *context*
                     :message (let ((*print-case* :downcase) (*print-pretty* nil))
                                (apply #'format nil fmt args)))
          *diags*)))

(defun hint (kind form &rest data)
  (when *collect* (push (list* kind form data) *hints*)))

(defun print-diagnostics (diags &optional (stream *standard-output*))
  (dolist (d diags)
    (format stream "~&~(~a~): ~(~a~): ~a~%"
            (or (diag-where d) "toplevel")
            (case (diag-severity d) (:type-error "error") (:type-warning "warning") (t "note"))
            (diag-message d))))

;;; ------------------------------------------------------------------
;;; Signatures

(defstruct sig
  (required '()) (optional '()) (rest nil) (keys '()) (keyp nil)
  (allow-other-keys nil) (returns (dyn)) (source :unknown) (lambda-list :unknown))

(defvar *sigs* (make-hash-table :test 'equal)
  "Signatures the checker inferred for user functions.")
(defvar *forms* (make-hash-table :test 'equal) "Last DEFUN form per name.")
(defvar *deps* (make-hash-table :test 'equal) "callee -> list of callers")
(defvar *callees* nil "Callees seen while checking the current definition.")
(defvar *local-ftypes* (make-hash-table :test 'equal)
  "FTYPE declaims from the buffer, which the image hasn't seen.")
(defvar *local-vartypes* (make-hash-table :test 'eq)
  "TYPE declaims for special variables from the buffer.")

(defun reset ()
  (clrhash *sigs*) (clrhash *forms*) (clrhash *deps*)
  (clrhash *local-ftypes*) (clrhash *local-vartypes*) (setf *diags* '()))

(defun sig-from-fun-type (ft source)
  (if (sb-kernel:fun-type-wild-args ft)
      (make-sig :rest +t+ :returns (from-values (sb-kernel:fun-type-returns ft))
                :source source)
      (make-sig :required (sb-kernel:fun-type-required ft)
                :optional (sb-kernel:fun-type-optional ft)
                :rest (sb-kernel:fun-type-rest ft)
                :keyp (sb-kernel:fun-type-keyp ft)
                :keys (mapcar (lambda (k) (cons (sb-kernel:key-info-name k)
                                                (sb-kernel:key-info-type k)))
                              (sb-kernel:fun-type-keywords ft))
                :allow-other-keys (sb-kernel:fun-type-allowp ft)
                :returns (from-values (sb-kernel:fun-type-returns ft))
                :source source)))

(defun valid-fun-name-p (name)
  (or (symbolp name) (and (consp name) (eq (car name) 'setf) (symbolp (second name)))))

(defun declared-ftype (name)
  (or (gethash name *local-ftypes*)
      (and (valid-fun-name-p name)
           (eq (sb-int:info :function :where-from name) :declared)
           (let ((ft (sb-int:info :function :type name)))
             (and (sb-kernel:fun-type-p ft)
                  (not (sb-kernel:contains-unknown-type-p ft))
                  ft)))))

(defun struct-accessor-sig (name)
  "SBCL's derived type for a DEFSTRUCT reader says its argument is T (the
check happens inside), so read the structure description instead."
  (let ((st (and (symbolp name) (sb-int:info :function :source-transform name))))
    (when (and (consp st) (typep (car st) 'sb-kernel:defstruct-description)
               (typep (cdr st) 'sb-kernel:defstruct-slot-description))
      (make-sig :required (list (ct (sb-kernel:dd-name (car st))))
                :returns (let ((ty (safe-ct (sb-kernel:dsd-type (cdr st)))))
                           (if (or (null ty) (eq ty +t+)) (dyn) ty))
                :source :defstruct))))

(defun fboundp* (name) (and (valid-fun-name-p name) (ignore-errors (fboundp name))))

(defun signature-of (name)
  "Where a callee's type comes from, best source first."
  (or (let ((ft (declared-ftype name)))
        (when ft
          (let ((s (sig-from-fun-type ft :declared))
                (mine (gethash name *sigs*)))
            ;; a declaim with no result type still keeps our inferred one
            (when (and mine (dyn-p (sig-returns s)))
              (setf (sig-returns s) (sig-returns mine)))
            (when mine (setf (sig-lambda-list s) (sig-lambda-list mine)))
            s)))
      (gethash name *sigs*)
      (struct-accessor-sig name)
      ;; Anything else compiled into the image: the standard library from
      ;; SBCL's fndb and the derived types of every loaded library function.
      ;; These are the free "stubs".
      (and (fboundp* name)
           (not (and (symbolp name) (or (macro-function name) (special-operator-p name))))
           (not (typep (fdefinition name) 'generic-function))
           (let ((ft (sb-int:info :function :type name)))
             (and (sb-kernel:fun-type-p ft)
                  (not (sb-kernel:contains-unknown-type-p ft))
                  (sig-from-fun-type ft (if (and (symbolp name)
                                                 (eq (symbol-package name) (find-package :cl)))
                                            :stdlib :image)))))))

;;; ------------------------------------------------------------------
;;; The walker. ENV is an alist of (var . (type . declared-type)).

(defun lookup (var env) (cdr (assoc var env)))

(defun untyped (var)
  "The type of parameter VAR with no declaration."
  (dyn +t+ (because "~a has no declared type: add (declare (type … ~a))" var var)))

(defun assigned (var)
  "The type of a variable that the body assigns, with no declaration."
  (dyn +t+ (because "~a is assigned with SETQ, so its type isn't followed: add (declare (type … ~a))"
                    var var)))

(defun var-type (var env)
  (let ((b (lookup var env)))
    (cond (b (car b))
          ((eq var t) (ct '(eql t)))
          ((null var) +null+)
          ((keywordp var) (ct `(eql ,var)))
          ((and (constantp var) (boundp var)) (sb-kernel:ctype-of (symbol-value var)))
          ((gethash var *local-vartypes*))
          ;; special variable: its global declaim, read from the image
          ((eq (sb-int:info :variable :where-from var) :declared)
           (let ((ty (sb-int:info :variable :type var)))
             (if (sb-kernel:contains-unknown-type-p ty)
                 (dyn +t+ (because "the type declared for ~a isn't defined yet" var))
                 ty)))
          ((eq (sb-int:info :variable :kind var) :special)
           (dyn +t+ (because "~a has no declared type: add (declaim (type … ~a))" var var)))
          (t (dyn +t+ (because "~a isn't a variable the checker knows" var))))))

(defun declared-var-type (var env)
  "The type a variable is declared to hold, for checking assignments."
  (or (cdr (lookup var env))
      (and (not (lookup var env))
           (or (gethash var *local-vartypes*)
               (and (eq (sb-int:info :variable :where-from var) :declared)
                    (let ((ty (sb-int:info :variable :type var)))
                      (and (not (sb-kernel:contains-unknown-type-p ty)) ty)))))))

(defun bind (env var type &optional declared)
  "A static T (from (DECLARE (TYPE T X)), a T specializer, an FTYPE of T)
usually means 'not checked' in CL, so outside :PEDANTIC it is DYNAMIC."
  (when (and (eq type +t+) (not (eq *strict* :pedantic)))
    (setf type (dyn +t+ (because "~a has type T, which means not checked: declare a narrower type, or use pedantic strictness" var))))
  (acons var (cons type declared) env))

(defvar *user-conses* (make-hash-table :test 'eq)
  "Every cons the user wrote. A cons not in here was made by a macro.")
(defvar *user-call* t "Is the form being checked written by the user?")

(defun user-form-p (form) (and (consp form) (gethash form *user-conses*) t))

(defun note-user-conses (form)
  (clrhash *user-conses*)
  (labels ((walk (f) (when (and (consp f) (not (gethash f *user-conses*)))
                       (setf (gethash f *user-conses*) t)
                       (walk (car f)) (walk (cdr f)))))
    (walk form)))

(defun relaxed-ok-p (a e)
  "In :RELAXED mode, the mismatches not worth a warning. Kept: a value that
may be NIL where NIL won't do (mypy's Optional check), and a union with a
member that can never fit, like (or string fixnum) passed to +. Dropped:
number and array ranges (an INTEGER where an index is wanted), and plain
narrowing to a subtype, like a STREAM passed where a FILE-STREAM is wanted."
  (and (eq *strict* :relaxed)
       (or (and (sb-kernel:csubtypep a (ct 'number))
                (sb-kernel:types-equal-or-intersect e (ct 'number)))
           (and (sb-kernel:csubtypep a (ct 'array))
                (sb-kernel:types-equal-or-intersect e (ct 'array)))
           (let ((leftover (sb-kernel:type-intersection a (sb-kernel:type-negation e))))
             (and (not (sb-kernel:types-equal-or-intersect leftover +null+))
                  (not (and (typep a 'sb-kernel:union-type)
                            (some (lambda (m) (not (sb-kernel:types-equal-or-intersect m e)))
                                  (sb-kernel:union-type-types a)))))))))

(defun check-arg (actual expected what &optional form)
  "The heart of it: compare a value's type with the type wanted there.
TYPE-ERROR: they can't overlap, so this fails every time it runs.
TYPE-WARNING: it may fail. Gradual (DYN) types and code a macro wrote get
only the TYPE-ERROR test, so untyped code and expansions stay quiet."
  (let ((a (base actual)) (e (base expected)))
    (cond ((eq e +t+) t)
          ((not (sb-kernel:types-equal-or-intersect a e))
           (report :type-error form "~a is ~a, which can never be ~a" what
                   (type-string actual) (type-string expected)))
          ((or (dyn-p actual) (dyn-p expected) (not *user-call*)) t)
          ((relaxed-ok-p a e) t)
          ((not (sb-kernel:csubtypep a e))
           (report :type-warning form "~a is ~a, which may not be ~a" what
                   (type-string actual) (type-string expected))))))

(defun expand-1 (form)
  (let ((*macroexpand-hook* #'funcall)) (macroexpand-1 form *macro-env*)))

(defun expand-all (form)
  (let ((*macroexpand-hook* #'funcall)) (sb-cltl2:macroexpand-all form *macro-env*)))

(defvar *mutated-cache* nil "BODY -> its assigned variables, for one check.")

(defvar *toplevel-mutated* :unknown
  "Variables assigned anywhere in the toplevel form being checked, found
with one full macroexpansion of the form. Coarser than per body, and much
faster: expanding every body again was most of the checker's time.")

(defun without-opaque-calls (form)
  "FORM with each call to an opaque macro replaced, so expanding it all
never runs one of them."
  (if (or (null *opaque-macros*) (atom form))
      form
      (let ((seen (make-hash-table :test 'eq)))
        (labels ((copy (f)
                   (cond ((atom f) f)
                         ((gethash f seen) f)
                         ((member (car f) *opaque-macros*) '(progn))
                         (t (setf (gethash f seen) t)
                            (cons (copy (car f)) (copy (cdr f)))))))
          (copy form)))))

(defun toplevel-mutated (form)
  (let ((expanded (handler-case (expand-all (without-opaque-calls form)) (error () form))))
    (union (mutated-vars-1 form) (mutated-vars-1 expanded))))

(defun mutated-vars (body)
  (unless (eq *toplevel-mutated* :unknown)
    (return-from mutated-vars *toplevel-mutated*))
  (let ((hit (and *mutated-cache* (gethash body *mutated-cache* :none))))
    (if (and hit (not (eq hit :none)))
        hit
        (let* ((expanded (handler-case (expand-all `(progn ,@body)) (error () body)))
               (vars (union (mutated-vars-1 body) (mutated-vars-1 expanded))))
          (when *mutated-cache* (setf (gethash body *mutated-cache*) vars))
          vars))))

(defun mutated-vars-1 (form)
  "Variables assigned anywhere in FORM. Assigned, undeclared locals become
DYNAMIC; a real checker would do flow-sensitive typing instead."
  (let ((out '()) (seen (make-hash-table :test 'eq)))
    (labels ((walk (f)
               (when (and (consp f) (not (gethash f seen)))
                 (setf (gethash f seen) t)
                 (when (and (member (car f) '(setq setf incf decf push pop psetq psetf))
                            (consp (cdr f)))
                   (loop for (place) on (cdr f) by (if (member (car f) '(setq setf psetq psetf)) #'cddr #'cdr)
                         when (symbolp place) do (push place out)
                         do (when (member (car f) '(incf decf push pop)) (return))))
                 (loop for x on f while (consp x) do (walk (car x))))))
      (walk form))
    out))

(defun parse-declares (body)
  "Returns (values type-alist rest-of-body)."
  (let ((types '()))
    (loop while (or (and (consp body) (consp (car body)) (eq (caar body) 'declare))
                    (and (stringp (car body)) (cdr body)))
          do (when (stringp (car body)) (pop body))
          while (and (consp body) (consp (car body)) (eq (caar body) 'declare))
          do (dolist (d (cdar body))
               (when (consp d)
                 (case (car d)
                   ((type) (let ((ty (safe-ct (cadr d))))
                             (when ty (dolist (v (cddr d)) (push (cons v ty) types)))))
                   ((ignore ignorable special optimize dynamic-extent inline notinline ftype))
                   (t (let ((ty (and (symbolp (car d)) (symbol-package (car d))
                                     (not (eql 0 (search "SB-" (package-name (symbol-package (car d))))))
                                     (safe-ct (car d)))))
                        (when ty (dolist (v (cdr d)) (push (cons v ty) types))))))))
             (pop body))
    (when (and (stringp (car body)) (cdr body)) (pop body))
    (values types body)))

(defparameter *predicates*
  '((stringp . string) (integerp . integer) (numberp . number) (consp . cons)
    (listp . list) (symbolp . symbol) (null . null) (characterp . character)
    (vectorp . vector) (functionp . function) (keywordp . keyword)
    (floatp . float) (realp . real) (hash-table-p . hash-table)
    (arrayp . array) (simple-string-p . simple-string) (atom . atom)
    (endp . null) (zerop . (eql 0)) (plusp . (real (0))) (minusp . (real * (0)))))

(defun predicate-type (op)
  "The type a one-argument predicate tests for: the standard ones, and the
predicate of every DEFSTRUCT in the image."
  (when (symbolp op)
    (or (let ((e (assoc op *predicates*))) (and e (ct (cdr e))))
        (let* ((name (symbol-name op))
               (n (length name))
               (struct (and (> n 2) (string= "-P" name :start2 (- n 2))
                            (find-symbol (subseq name 0 (- n 2)) (symbol-package op))))
               (dd (and struct (ignore-errors (sb-kernel:find-defstruct-description struct nil)))))
          (and dd (eq (sb-kernel:dd-predicate-name dd) op) (safe-ct struct))))))

(defvar *aliases* '()
  "(temp . var) for macro temporaries bound to a variable, as TYPECASE,
ECASE and friends make: a test of the temporary is a test of the variable.")

(defun narrow (test env)
  "Occurrence typing: returns (values env-if-true env-if-false)."
  (flet ((on-var (var ty)
           (let ((te env) (fe env))
             (dolist (v (cons var (let ((orig (cdr (assoc var *aliases*))))
                                    (and orig (lookup orig env) (list orig)))))
               (let ((old (var-type v env)))
                 (setf te (bind te v (meet old ty) (cdr (lookup v env)))
                       fe (bind fe v (minus old ty) (cdr (lookup v env))))))
             (values te fe))))
    (cond ((and (symbolp test) (lookup test env))
           (on-var test +not-null+))
          ((atom test) (values env env))
          ((and (eq (car test) 'not) (consp (cdr test)) (null (cddr test)))
           (multiple-value-bind (a b) (narrow (second test) env) (values b a)))
          ((eq (car test) 'and)
           (if (null (cdr test)) (values env env)
               (let ((a (narrow (second test) env)))
                 (values (narrow `(and ,@(cddr test)) a) env))))
          ((eq (car test) 'or)
           (if (null (cdr test)) (values env env)
               (multiple-value-bind (a b) (narrow (second test) env)
                 (declare (ignore a))
                 (values env (nth-value 1 (narrow `(or ,@(cddr test)) b))))))
          ((and (eq (car test) 'typep) (symbolp (second test))
                (lookup (second test) env)
                (consp (third test)) (eq (car (third test)) 'quote)
                (safe-ct (second (third test))))
           (on-var (second test) (ct (second (third test)))))
          ((and (symbolp (car test)) (consp (cdr test)) (null (cddr test))
                (symbolp (second test)) (lookup (second test) env)
                (predicate-type (car test)))
           (on-var (second test) (predicate-type (car test))))
          ;; (eql x :a), (eq x 'foo): what CASE and ECASE expand to
          ((and (member (car test) '(eq eql equal)) (consp (cdr test)) (consp (cddr test))
                (symbolp (second test)) (lookup (second test) env)
                (constantp (third test)) (not (consp (third test)))
                (or (keywordp (third test)) (numberp (third test)) (characterp (third test))))
           (on-var (second test) (ct `(eql ,(third test)))))
          ((and (member (car test) '(eq eql equal)) (consp (cdr test)) (consp (cddr test))
                (symbolp (second test)) (lookup (second test) env)
                (consp (third test)) (eq (car (third test)) 'quote) (atom (second (third test))))
           (on-var (second test) (ct `(eql ,(second (third test))))))
          (t (values env env)))))

(defun narrow-hints (test env te)
  "Hint what a user-written test proves about the variables it tests."
  (when (and *collect* (user-form-p test))
    (let ((seen '()))
      (labels ((vars (f) (cond ((and (symbolp f) (lookup f env)) (pushnew f seen))
                               ((and (consp f) (symbolp (car f))
                                     (member (car f) '(and or not)))
                                (mapc #'vars (cdr f)))
                               ((and (consp f) (consp (cdr f)) (symbolp (second f))
                                     (lookup (second f) env))
                                (pushnew (second f) seen)))))
        (vars test))
      (dolist (v (reverse seen))
        (let ((before (var-type v env)) (after (var-type v te)))
          (unless (or (same-type-p before after)
                      (and (dyn-p after) (eq (base after) +t+)))
            (hint :narrow test v (hint-type after))))))))

(defvar *local-fns* '() "Names bound by FLET and LABELS around this form.")
(defvar *blocks* '() "alist block-name -> list of result types")

(defvar *exit-env* nil
  "Set by an IF with a branch that never returns, like (unless x (error ...)):
the environment that holds after it, for the rest of the body.")

(defun never-returns-p (ty) (and (not (dyn-p ty)) (eq ty +nil+)))

(defun walk-body (forms env)
  "Walk FORMS in order. After a guard clause, the forms that follow know
what it proved: after (unless x (return)), X is not NIL."
  (let ((ty +null+))
    (dolist (f forms ty)
      (let ((*exit-env* nil))
        (setf ty (walk f env))
        (when *exit-env* (setf env *exit-env*))))))

(defun walk (form env)
  (cond
    ((symbolp form) (var-type form env))
    ((atom form) (sb-kernel:ctype-of form))
    ((not (symbolp (car form)))         ; ((lambda ...) ...)
     (mapc (lambda (a) (walk a env)) (cdr form))
     (dyn +t+ "a call of a LAMBDA form isn't followed yet"))
    (t (let* ((user (user-form-p form))
              (*user-call* user)
              (*context* (if user form *context*))
              (ty (walk-compound (car form) form env)))
         (when (and user *collect*) (hint :type form ty))
         ty))))

(defun walk-let (form env sequential)
  (destructuring-bind (bindings &rest body) (cdr form)
    (multiple-value-bind (decls body) (parse-declares body)
      (let ((mutated (mutated-vars body)) (new env) (*aliases* *aliases*))
        (dolist (b bindings)
          (let* ((var (if (consp b) (car b) b))
                 (init (if (consp b) (second b) nil))
                 (ity (walk init (if sequential new env)))
                 (decl (cdr (assoc var decls))))
            (when decl
              (check-arg ity decl (format nil "the initial value of ~(~a~)" var)
                         (if (consp b) (or (and (consp init) init) b) b)))
            (when (and (consp b) (user-form-p b) (not decl))
              (hint :bind b var (hint-type (if (member var mutated) (assigned var) ity))))
            (setf new (bind new var
                            (cond (decl decl)
                                  ((member var mutated) (assigned var))
                                  (t ity))
                            decl))
            (when (and (symbolp var) (null (symbol-package var))
                       (symbolp init) init (lookup init env) (not (member var mutated)))
              (push (cons var init) *aliases*))))
        (let ((*aliases* *aliases*)) (walk-body body new))))))

(defun walk-compound (op form env)
  (case op
    ((quote) (sb-kernel:ctype-of (second form)))
    ((function)
     (let ((f (second form)))
       (when (and (consp f) (eq (car f) 'lambda)) (walk-lambda f env))
       (ct 'function)))
    ((if)
     (destructuring-bind (test then &optional else) (cdr form)
       (walk test env)
       (multiple-value-bind (te fe) (narrow test env)
         (narrow-hints test env te)
         (let ((then-ty (let ((*exit-env* nil)) (walk then te)))
               (else-ty (let ((*exit-env* nil)) (walk else fe))))
           (setf *exit-env* (cond ((never-returns-p then-ty) fe)
                                  ((never-returns-p else-ty) te)))
           (join then-ty else-ty)))))
    ((progn locally) (multiple-value-bind (d body) (parse-declares (cdr form))
                       (declare (ignore d)) (walk-body body env)))
    ((let) (walk-let form env nil))
    ((let*) (walk-let form env t))
    ((setq)
     (loop with ty = +null+
           for (var val) on (cdr form) by #'cddr
           do (setf ty (walk val env))
              (let ((decl (declared-var-type var env)))
                (when decl
                  (check-arg ty decl (format nil "the value assigned to ~(~a~)" var) val)))
           finally (return ty)))
    ((the)
     (let ((ty (walk (third form) env))
           (want (ignore-errors
                  (sb-kernel:single-value-type (sb-kernel:values-specifier-type (second form))))))
       (cond ((or (null want) (sb-kernel:contains-unknown-type-p want)) ty)
             (t (check-arg ty want (format nil "~a in THE" (short (third form))) (third form))
                (meet ty want)))))
    ((block)
     (let* ((*blocks* (acons (second form) (list '()) *blocks*))
            (ty (walk-body (cddr form) env)))
       (reduce #'join (cdr (assoc (second form) *blocks*)) :initial-value ty)))
    ((return-from)
     (let ((ty (walk (third form) env))
           (cell (assoc (second form) *blocks*)))
       (when cell (push ty (cdr cell)))
       +nil+))
    ((tagbody) (let ((*exit-env* nil))
                 (dolist (f (cdr form)) (when (consp f) (walk f env))))
     +null+)
    ((go) +nil+)
    ((flet labels)
     ;; local functions: walked for errors, called as DYNAMIC
     (let ((*local-fns* (append (mapcar #'car (second form)) *local-fns*)))
       (dolist (def (second form)) (walk-lambda `(lambda ,@(cdr def)) env))
       (multiple-value-bind (d body) (parse-declares (cddr form))
         (declare (ignore d)) (walk-body body env))))
    ((macrolet symbol-macrolet)
     ;; would need these in *MACRO-ENV*; checked as unknown for now
     (dyn +t+ (because "~a isn't followed yet" op)))
    ((unwind-protect multiple-value-prog1)
     (prog1 (walk (second form) env) (walk-body (cddr form) env)))
    ((catch throw multiple-value-call eval-when load-time-value progv)
     (mapc (lambda (a) (walk a env)) (cddr form))
     (dyn +t+ (because "the checker doesn't follow the value of ~a" op)))
    (t
     (cond ((reveal-type-p op)
            (let ((ty (walk (second form) env)))
              (report :type-note form "~a is ~a" (short (second form)) (type-string ty))
              ty))
           ((member op *opaque-macros*)
            (dyn +t+ (because "~a is an opaque macro, so it isn't expanded: wrap it in (the TYPE …)" op)))
           ((and (special-operator-p op) (string= (symbol-name op) "WITH-SOURCE-FORM"))
            ;; SBCL-only special form: its first argument is source, not code
            (walk-body (cddr form) env))
           ((and (special-operator-p op) (not (eq (symbol-package op) (find-package :cl))))
            ;; other implementation-only special forms (TRULY-THE, ...)
            (dyn +t+ (because "~a is an SBCL special form the checker doesn't know" op)))
           ((special-operator-p op)
            (mapc (lambda (a) (walk a env)) (cdr form))
            (dyn +t+ (because "the checker doesn't follow the value of ~a" op)))
           ((macro-function op *macro-env*)
            (let ((exp (handler-case (expand-1 form) (error () :failed))))
              (if (eq exp :failed)
                  (dyn +t+ (because "~a signalled an error when expanded" op))
                  (walk exp env))))
           (t (walk-call op form env))))))

(defun reveal-type-p (op)
  "REVEAL-TYPE in any package, so it works unqualified in a buffer too."
  (and (symbolp op) (string= (symbol-name op) "REVEAL-TYPE")
       (or (eq op 'reveal-type) (not (fboundp op)))))

(defun walk-lambda (lam env)
  (destructuring-bind (ll &rest body) (cdr lam)
    (multiple-value-bind (decls body) (parse-declares body)
      (let ((new env))
        (dolist (v (if (listp ll) ll '()))
          (let ((v (if (consp v) (if (consp (car v)) (cadar v) (car v)) v)))
            (unless (member v lambda-list-keywords)
              (setf new (bind new v (or (cdr (assoc v decls)) (untyped v))
                              (cdr (assoc v decls)))))))
        (walk-body body new)))))

;;; Calls ------------------------------------------------------------

(defun generic-sig (gf)
  "A signature for a generic function, read from its methods in the image:
each required argument must fit the union of the methods' specializers."
  (let* ((methods (sb-mop:generic-function-methods gf))
         (nreq (length (sb-mop:method-specializers (first methods))))
         (req (loop for i below nreq
                    collect (reduce #'join
                                    (mapcar (lambda (m)
                                              (let ((s (nth i (sb-mop:method-specializers m))))
                                                (if (typep s 'sb-mop:eql-specializer)
                                                    (ct `(eql ,(sb-mop:eql-specializer-object s)))
                                                    (or (safe-ct (class-name s)) +t+))))
                                            methods))))
         (returns (if (every (lambda (m) (typep m 'sb-mop:standard-reader-method)) methods)
                      (reduce #'join
                              (mapcar (lambda (m)
                                        (or (safe-ct (sb-mop:slot-definition-type
                                                      (sb-mop:accessor-method-slot-definition m)))
                                            +t+))
                                      methods))
                      (dyn))))
    (make-sig :required req :rest +t+ :returns (if (eq returns +t+) (dyn) returns)
              :source :clos
              :lambda-list (ignore-errors (sb-mop:generic-function-lambda-list gf)))))

(defun initialize-instance-keys (class)
  "Keyword names that INITIALIZE-INSTANCE methods for CLASS accept, and
whether any of them allows other keys."
  (let ((names '()) (aok nil))
    (dolist (m (ignore-errors
                (sb-mop:compute-applicable-methods-using-classes
                 #'initialize-instance (list class))))
      (let ((ll (sb-mop:method-lambda-list m)))
        (when (member '&allow-other-keys ll) (setf aok t))
        (dolist (p (cdr (member '&key ll)))
          (unless (member p lambda-list-keywords)
            (let ((v (if (consp p) (car p) p)))
              (push (if (consp v) (car v) (intern (symbol-name v) :keyword)) names))))))
    (values names aok)))

(defun check-make-instance (args types)
  "(make-instance 'class :initarg value ...): check initargs against slot types."
  (let* ((cform (first args))
         (class (and (consp cform) (eq (car cform) 'quote) (symbolp (second cform))
                     (find-class (second cform) nil))))
    (unless class
      (return-from check-make-instance (dyn (ct 'standard-object))))
    (ignore-errors (sb-mop:finalize-inheritance class))
    (when (sb-mop:class-finalized-p class)
      (multiple-value-bind (init-keys aok) (initialize-instance-keys class)
        (loop for (k v) on (cdr args) by #'cddr
              for (nil vt) on (cdr types) by #'cddr
              do (when (keywordp k)
                   (let ((slot (find-if (lambda (s) (member k (sb-mop:slot-definition-initargs s)))
                                        (sb-mop:class-slots class))))
                     (cond (slot
                            (let ((want (safe-ct (sb-mop:slot-definition-type slot))))
                              (when want
                                (check-arg vt want (format nil "initarg ~s of ~(~a~)" k (class-name class)) v))))
                           ((or aok (member k init-keys)))
                           (t (report :type-warning k "~(~a~) has no slot with initarg ~s"
                                      (class-name class) k))))))))
    (or (safe-ct (class-name class)) (dyn))))

(defun walk-call (name form env)
  (let* ((args (cdr form))
         (types (mapcar (lambda (a) (walk a env)) args)))
    (when *where* (pushnew name *callees* :test #'equal))
    (when (member name *local-fns* :test #'equal)
      (return-from walk-call
        (dyn +t+ (because "~a is a local function, whose result isn't followed yet: wrap the call in (the TYPE …)" name))))
    (when (eq name 'make-instance)
      (return-from walk-call (check-make-instance args types)))
    (let ((sig (or (signature-of name)
                   (and (fboundp* name) (typep (fdefinition name) 'generic-function)
                        (sb-mop:generic-function-methods (fdefinition name))
                        (generic-sig (fdefinition name))))))
      (cond
        ((null sig)
         (when (and *report-undefined* (not (fboundp* name)) (not (equal name *where*)))
           (report :type-warning form "undefined function ~a" name))
         (dyn +t+ (cond ((equal name *where*)
                         (because "~a calls itself, and its own result type isn't known yet: add (declaim (ftype (function (…) TYPE) ~a))" name name))
                        ((not (fboundp* name))
                         (because "~a isn't defined in the image yet: load it, or add (declaim (ftype (function (…) TYPE) ~a))" name name))
                        (t (because "SBCL has no type for ~a: add (declaim (ftype (function (…) TYPE) ~a))" name name)))))
        (t (check-call name sig args types form)
           (let ((result (refine-result name args types (sig-returns sig))))
             (if (unknown-p result)
                 (dyn +t+ (result-reason name sig))
                 result)))))))

(defun result-reason (name sig)
  "Why a call of NAME, with signature SIG, has an unknown result."
  (case (if (and (symbolp name) (eq (symbol-package name) (find-package :cl)))
            :stdlib
            (sig-source sig))
    (:inferred (because "~a's result type is unknown: add (declaim (ftype (function (…) TYPE) ~a)), or declare what its result comes from" name name))
    (:declared (because "the DECLAIM FTYPE for ~a gives its result as T" name))
    (:clos (because "~a is a generic function, so its result type isn't known: wrap the call in (the TYPE …)" name))
    (:defstruct (because "the slot that ~a reads has no :type" name))
    ((:stdlib :image) (because "~a's result type depends on its arguments: wrap the call in (the TYPE …)" name))
    (t (because "~a's result type is unknown" name))))

(defun quoted-type (form)
  (and (consp form) (eq (car form) 'quote) (safe-ct (second form))))

(defun refine-result (name args types result)
  "Results that depend on the arguments, which an FTYPE can't say. SBCL's
compiler has a type deriver for each of these; this is the short list a
checker needs so that everyday code reads right."
  (flet ((all (ty) (and types (every (lambda (a) (sb-kernel:csubtypep (base a) ty)) types)
                        (notany #'dyn-p types))))
    (or (case name
          ((+ - * 1+ 1- abs max min)
           (cond ((all (ct 'integer)) (ct 'integer))
                 ((all (ct 'rational)) (ct 'rational))
                 ((all (ct 'double-float)) (ct 'double-float))
                 ((all (ct 'single-float)) (ct 'single-float))
                 ((all (ct 'real)) (ct 'real))))
          ((format) (and args (null (first args)) (ct 'simple-string)))
          ((concatenate make-sequence coerce map)
           (let ((ty (quoted-type (if (eq name 'coerce) (second args) (first args)))))
             (and ty (meet result ty))))
          ((floor ceiling truncate round)
           (and (all (ct 'integer)) (ct 'integer)))
          ;; Sequence functions give back the kind of sequence they got.
          ((remove remove-if remove-if-not delete delete-if delete-if-not
            remove-duplicates delete-duplicates substitute substitute-if nsubstitute
            sort stable-sort reverse nreverse subseq copy-seq fill replace)
           (let ((seq (nth (if (member name '(remove-if remove-if-not delete-if delete-if-not
                                              substitute-if remove delete substitute nsubstitute))
                               (if (member name '(substitute substitute-if nsubstitute)) 2 1)
                               0)
                           types)))
             (when seq
               (cond ((dyn-p seq) (dyn (base result)))
                     ((sb-kernel:csubtypep seq (ct 'list)) (ct 'list))
                     ((sb-kernel:csubtypep seq (ct 'string)) (ct 'string))
                     ((sb-kernel:csubtypep seq (ct 'vector)) (ct 'vector))))))
          ;; FIND-CLASS signals unless ERRORP is NIL, so it returns a class.
          ((find-class) (and (or (null (cdr args)) (and (second args) (constantp (second args))))
                             (ct 'class)))
          ;; OPEN returns NIL only when told to.
          ((open) (and (not (some (lambda (x) (and (consp (cdr x)) (keywordp (car x))
                                                   (member (car x) '(:if-exists :if-does-not-exist))
                                                   (null (cadr x))))
                                  (loop for tail on (cdr args) collect tail)))
                       (ct 'stream)))
          ((compile) (and args (null (first args)) (ct 'function)))
          ;; One argument asks for the position; two set it and return a boolean.
          ((file-position) (and (= (length args) 1) (ct '(or unsigned-byte null)))))
        result)))

(defun check-call (name sig args types form)
  (let ((nreq (length (sig-required sig)))
        (nopt (length (sig-optional sig)))
        (n (length args))
        (fname (let ((*print-case* :downcase)) (prin1-to-string name))))
    (when (< n nreq)
      (report :type-error form "~a takes at least ~d argument~:p, got ~d" fname nreq n))
    (when (and (> n (+ nreq nopt)) (not (sig-rest sig)) (not (sig-keyp sig)))
      (report :type-error form "~a takes at most ~d argument~:p, got ~d" fname (+ nreq nopt) n))
    (loop for ty in types for a in args for i from 1
          for want in (append (sig-required sig) (sig-optional sig))
          do (check-arg ty want (format nil "argument ~d of ~a" i fname) a))
    (when (and (sig-rest sig) (not (sig-keyp sig)))
      (loop for ty in (nthcdr (+ nreq nopt) types) for a in (nthcdr (+ nreq nopt) args)
            for i from (+ nreq nopt 1)
            do (check-arg ty (sig-rest sig) (format nil "argument ~d of ~a" i fname) a)))
    (when (sig-keyp sig)
      (loop for (k v) on (nthcdr (+ nreq nopt) args) by #'cddr
            for (kt vt) on (nthcdr (+ nreq nopt) types) by #'cddr
            do (when (keywordp k)
                 (let ((entry (assoc k (sig-keys sig))))
                   (cond (entry (check-arg vt (cdr entry) (format nil "~s of ~a" k fname) v))
                         ((not (sig-allow-other-keys sig))
                          (report :type-error k "~a has no keyword argument ~s" fname k)))))))))

;;; ------------------------------------------------------------------
;;; Definitions and the dependency graph

(defun lambda-list-sig (ll decls returns)
  (let ((s (make-sig :returns returns :source :inferred :lambda-list ll)) (mode :req))
    (dolist (p (if (listp ll) ll '()))
      (case p
        (&optional (setf mode :opt)) ((&rest &body) (setf mode :rest))
        (&key (setf mode :key (sig-keyp s) t))
        (&allow-other-keys (setf (sig-allow-other-keys s) t))
        ((&aux &environment &whole) (setf mode :aux))
        (t (let* ((var (if (consp p) (if (consp (car p)) (cadar p) (car p)) p))
                  (ty (or (cdr (assoc var decls)) (untyped var))))
             (ecase mode
               (:req (push ty (sig-required s)))
               (:opt (push ty (sig-optional s)))
               (:rest (setf (sig-rest s) +t+))
               (:key (push (cons (if (and (consp p) (consp (car p)))
                                     (caar p)
                                     (intern (symbol-name var) :keyword))
                                 ty)
                           (sig-keys s)))
               (:aux))))))
    (setf (sig-required s) (nreverse (sig-required s))
          (sig-optional s) (nreverse (sig-optional s)))
    s))

(defun signature-string (name sig returns)
  "The DECLAIM FTYPE you would write for NAME, with T for an argument of
unknown type: (declaim (ftype (function (string &key (:start fixnum)) t) f))."
  (flet ((ty (x) (if (and (dyn-p x) (eq (base x) +t+)) "t" (hint-type x))))
    (format nil "(declaim (ftype (function (~{~a~^ ~}) ~a) ~a))"
            (append (mapcar #'ty (sig-required sig))
                    (and (sig-optional sig) (cons "&optional" (mapcar #'ty (sig-optional sig))))
                    (and (sig-rest sig) (not (sig-keyp sig)) (list "&rest" (ty (sig-rest sig))))
                    (and (sig-keyp sig)
                         (cons "&key" (mapcar (lambda (k) (format nil "(~(~s~) ~a)" (car k) (ty (cdr k))))
                                              (sig-keys sig)))))
            (ty returns)
            (let ((*print-case* :downcase)) (prin1-to-string name)))))

(defun sig-equal (a b)
  (and a b
       (= (length (sig-required a)) (length (sig-required b)))
       (every #'same-type-p (sig-required a) (sig-required b))
       (= (length (sig-optional a)) (length (sig-optional b)))
       (every #'same-type-p (sig-optional a) (sig-optional b))
       (equal (mapcar #'car (sig-keys a)) (mapcar #'car (sig-keys b)))
       (same-type-p (sig-returns a) (sig-returns b))))

(defun lambda-list-env (ll decls)
  (let ((e '()))
    (dolist (p (if (listp ll) ll '()) e)
      (let ((v (if (consp p) (if (consp (car p)) (cadar p) (car p)) p)))
        (when (and (symbolp v) (not (member v lambda-list-keywords)))
          (setf e (bind e v (or (cdr (assoc v decls)) (untyped v)) (cdr (assoc v decls)))))))))

(defun check-defun-1 (form)
  "Check one DEFUN form. Returns (values diagnostics signature-changed-p)."
  (destructuring-bind (name ll &rest body) (cdr form)
    (let* ((*where* name) (*callees* '()) (*diags* '())
           (old (gethash name *sigs*)))
      (multiple-value-bind (decls rest) (parse-declares body)
        (let* ((env (lambda-list-env ll decls))
               (ft (declared-ftype name))
               (env (if ft ; a declaim gives the parameter types too
                        (let ((e env) (reqs (sb-kernel:fun-type-required ft)))
                          (loop for p in ll for ty in reqs
                                until (member p lambda-list-keywords)
                                do (setf e (bind e p ty ty)))
                          e)
                        env))
               (*blocks* (acons (if (consp name) (second name) name) (list '()) '()))
               (body-ty (walk-body rest env))
               (ret (reduce #'join (cdr (first *blocks*)) :initial-value body-ty)))
          (when ft
            (check-arg ret (from-values (sb-kernel:fun-type-returns ft))
                       (format nil "the result of ~(~a~)" name)
                       (or (car (last rest)) form)))
          (hint :return form name
                (hint-type (if (and ft (not (dyn-p (from-values (sb-kernel:fun-type-returns ft)))))
                                 (from-values (sb-kernel:fun-type-returns ft))
                                 ret))
                ll (and ft t))
          (let ((new (lambda-list-sig ll decls ret)))
            ;; A DEFUN with its own DECLAIM FTYPE needs no lens line.
            (when (and *collect* (not ft))
              (hint :signature form (signature-string name new ret)))
            (setf (gethash name *sigs*) new
                  (gethash name *forms*) form)
            ;; record who calls whom, for re-checking later
            (dolist (c *callees*) (pushnew name (gethash c *deps*) :test #'equal))
            (values (reverse *diags*) (not (sig-equal old new)))))))))

(defun check-defun (form)
  "Check FORM, then re-check every definition that depends on it whose
callee signature changed, until nothing changes (mypy's trigger loop)."
  (note-user-conses form)
  (let ((all '()) (queue (list form)) (seen '()))
    (loop while queue
          do (let ((f (pop queue)))
               (unless (eq f form) (note-user-conses f))
               (multiple-value-bind (diags changed) (check-defun-1 f)
                 (setf all (append all diags))
                 (when changed
                   (dolist (dep (gethash (second f) *deps*))
                     (unless (or (member dep seen :test #'equal) (equal dep (second f)))
                       (push dep seen)
                       (let ((df (gethash dep *forms*)))
                         (when df (setf queue (append queue (list df)))))))))))
    all))

(defun check-defmethod (form)
  "Check a method body with each parameter typed by its specializer."
  (let* ((name (second form))
         (rest (cddr form))
         (quals (loop while (and rest (atom (car rest))) collect (pop rest)))
         (ll (pop rest))
         (*where* (list* 'method name quals)) (*diags* '())
         (env '()))
    (dolist (p (if (listp ll) ll '()))
      (when (member p '(&optional &rest &body &key &aux)) (return))
      (unless (member p lambda-list-keywords)
        (let ((var (if (consp p) (car p) p))
              (spec (if (consp p) (second p) t)))
          (setf env (bind env var
                          (cond ((and (consp spec) (eq (car spec) 'eql)
                                      (constantp (second spec)))
                                 (ct `(eql ,(eval (second spec)))))
                                ((and (symbolp spec) (find-class spec nil) (safe-ct spec)))
                                (t (dyn +t+ (because "~a's specializer ~a isn't a known class yet" var spec)))))))))
    (multiple-value-bind (decls body) (parse-declares rest)
      (let ((env (append (lambda-list-env (member-if (lambda (p) (member p '(&optional &rest &body &key)))
                                                     (if (listp ll) ll '()))
                                          decls)
                         env))
            (*local-fns* (list* 'call-next-method 'next-method-p *local-fns*)))
        (walk-body body env)))
    (reverse *diags*)))

(defun check-defvar (form)
  "DEFVAR/DEFPARAMETER: the initial value against the variable's type."
  (let ((*where* (second form)) (*diags* '()))
    (when (cddr form)
      (let ((ty (walk (third form) '()))
            (want (declared-var-type (second form) '())))
        (when want
          (check-arg ty want (format nil "the initial value of ~(~a~)" (second form)) (third form)))))
    (reverse *diags*)))

(defun note-declaim (form)
  "Remember a buffer's DECLAIM FTYPE and TYPE without proclaiming them."
  (dolist (spec (cdr form))
    (when (consp spec)
      (case (car spec)
        (ftype (let ((ft (ignore-errors (sb-kernel:specifier-type (second spec)))))
                 (when (and ft (sb-kernel:fun-type-p ft) (not (sb-kernel:contains-unknown-type-p ft)))
                   (dolist (n (cddr spec)) (setf (gethash n *local-ftypes*) ft)))))
        (type (let ((ty (safe-ct (second spec))))
                (when ty (dolist (n (cddr spec)) (setf (gethash n *local-vartypes*) ty)))))))))

(defparameter *definers-not-walked*
  '(defstruct defclass defgeneric defconstant deftype defmacro defpackage in-package
    define-condition defsetf define-compiler-macro define-symbol-macro define-setf-expander)
  "Toplevel forms whose expansion is the implementation's business. A real
checker gives each one a handler (DEFCLASS adds a class type, and so on).")

(defun check-form (form)
  "Check any toplevel form; for a DEFUN, re-check its callers too."
  (cond ((atom form) '())
        ((eq (car form) 'defun) (check-defun form))
        (t (note-user-conses form) (check-form-1 form))))

(defun check-form-1 (form)
  "Check one toplevel form whose conses are already noted, without the
re-check of callers."
  (cond ((atom form) '())
        ((eq (car form) 'defun) (check-defun-1 form))
        ((eq (car form) 'defmethod) (check-defmethod form))
        ((member (car form) '(defvar defparameter)) (check-defvar form))
        ((eq (car form) 'declaim) (note-declaim form) '())
        ((member (car form) *definers-not-walked*) '())
        ((member (car form) '(progn eval-when))
         (loop for f in (if (eq (car form) 'eval-when) (cddr form) (cdr form))
               append (check-form-1 f)))
        (t (let ((*where* nil) (*diags* '()))
             (walk form '())
             (reverse *diags*)))))

;;; ------------------------------------------------------------------
;;; Buffers: the entry point for slynk-flymake

(defun token-text (atom)
  (let ((*print-case* :downcase) (*print-pretty* nil))
    (cond ((symbolp atom) (symbol-name atom))
          ((and (characterp atom) (char-name atom)) (format nil "#\\~a" (char-name atom)))
          (t (prin1-to-string atom)))))

(defun token-boundary-p (text pos)
  (or (< pos 0) (>= pos (length text))
      (member (char text pos) '(#\Space #\Tab #\Newline #\Return #\( #\) #\' #\` #\, #\" #\; #\Page))))

(defun find-token (atom text start end)
  "Position of ATOM's spelling in TEXT between START and END, skipping the
operator of the form that starts at START."
  (let* ((s (token-text atom))
         (from (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                text :start (min (1+ start) end) :end end)
                   start)))
    (when (plusp (length s))
      (loop for pos = (search s text :start2 from :end2 end :test #'char-equal)
              then (search s text :start2 (1+ pos) :end2 end :test #'char-equal)
            while pos
            when (and (token-boundary-p text (1- pos))
                      (token-boundary-p text (+ pos (length s))))
              return (cons pos (+ pos (length s)))))))

(defun first-token-end (text start end)
  "Position after the first atom of the list at START in TEXT, or NIL.
Not a search for its name, which may come up again: (s (trim s))."
  (let ((pos (1+ start)))
    (loop
      (setf pos (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))
                                 text :start (min pos end) :end end))
      (cond ((null pos) (return nil))
            ((char= (char text pos) #\;)
             (setf pos (or (position #\Newline text :start pos :end end) end)))
            (t (return (loop for p from pos to end
                             when (or (= p end) (token-boundary-p text p))
                               return p)))))))

(defun form-range (form context range-fn text)
  "Where FORM is in TEXT: its own range if the reader recorded one, else
its spelling inside CONTEXT, else CONTEXT itself."
  (let ((own (and (consp form) (funcall range-fn form)))
        (outer (and (consp context) (funcall range-fn context))))
    (or own
        (and outer (not (consp form))
             (find-token form text (car outer) (cdr outer)))
        outer)))

(defun check-toplevels (items &key range-fn (text "") macro-env opaque-macros
                                   (strict *strict*) collect)
  "Check a buffer's toplevel forms without running them.
ITEMS: list of (FORM START END PACKAGE). RANGE-FN: cons -> (start . end) in
TEXT, or NIL. Every DEFUN is checked against the others, so the order of
definitions doesn't matter.
Returns (values diagnostics hints): diagnostics are (start end severity
message), hints are (position kind label) for inlay hints, with the
variable's name after the label for :NARROW, and
(start end :type label) for the type of each form."
  (let ((*sigs* (make-hash-table :test 'equal))
        (*forms* (make-hash-table :test 'equal))
        (*deps* (make-hash-table :test 'equal))
        (*local-ftypes* (make-hash-table :test 'equal))
        (*local-vartypes* (make-hash-table :test 'eq))
        (*user-conses* (make-hash-table :test 'eq))
        (*strict* strict) (*report-undefined* nil)
        (*macro-env* macro-env) (*opaque-macros* opaque-macros)
        (*mutated-cache* (make-hash-table :test 'eq))
        (out '()) (hints '()))
    ;; The reader's source map knows every cons the user wrote.
    (dolist (it items)
      (labels ((walk (f) (when (and (consp f) (not (gethash f *user-conses*)))
                           (setf (gethash f *user-conses*) t)
                           (walk (car f)) (walk (cdr f)))))
        (walk (first it))))
    (flet ((run (collect)
             (let ((diags '()) (*hints* '()) (*collect* collect))
               (dolist (it items)
                 (destructuring-bind (form start end package) it
                   (declare (ignore start end))
                   (let ((*package* package)
                         (*toplevel-mutated*
                           (or (gethash form *mutated-cache*)
                               (setf (gethash form *mutated-cache*)
                                     (or (ignore-errors (toplevel-mutated form)) '())))))
                     (handler-case (setf diags (append diags (check-form-1 form)))
                       (error () nil)))))
               (values diags *hints*))))
      ;; Declaims first, then settle the inferred signatures (a function's
      ;; result can depend on one defined further down), then the real pass.
      (dolist (it items)
        (when (and (consp (first it)) (eq (car (first it)) 'declaim))
          (let ((*package* (fourth it))) (note-declaim (first it)))))
      (loop repeat 3
            for before = (loop for k being the hash-keys of *sigs* using (hash-value v)
                               collect (cons k v))
            do (let ((*strict* nil)) (run nil))
            until (and before
                       (= (length before) (hash-table-count *sigs*))
                       (every (lambda (e) (sig-equal (cdr e) (gethash (car e) *sigs*))) before)))
      (multiple-value-bind (diags raw-hints) (run collect)
        (dolist (d diags)
          (let ((r (ignore-errors (form-range (diag-form d) (diag-context d) range-fn text))))
            (when r
              (push (list (car r) (cdr r) (diag-severity d) (diag-message d)) out))))
        (dolist (h raw-hints)
          (let ((e (ignore-errors (hint-entry h range-fn text))))
            (when e (push e hints))))))
    (values (nreverse out) hints)))

(defun hint-entry (h range-fn text)
  (destructuring-bind (kind form &rest data) h
    (let ((r (and (consp form) (funcall range-fn form)))
          (*print-case* :downcase))
      (ecase kind
        ;; (START END :type LABEL [REASON]): REASON says why a type is unknown
        (:type (when r (list* (car r) (cdr r) :type (hint-type (first data))
                              (let ((why (and (unknown-p (first data)) (dyn-reason (first data)))))
                                (and why (list why))))))
        ;; after the variable's name in (VAR INIT)
        (:bind (when r
                 (let ((pos (first-token-end text (car r) (cdr r))))
                   (when pos (list pos :bind (second data))))))
        ;; after the lambda list of a DEFUN
        (:return (when r
                   (destructuring-bind (name label ll declared) data
                     (declare (ignore name))
                     (let ((llr (and (consp ll) (funcall range-fn ll))))
                       (let ((pos (or (and llr (cdr llr))
                                      ;; () reads as NIL, which has no range: find it
                                      (let ((p (search "()" text :start2 (car r) :end2 (cdr r))))
                                        (and p (+ p 2))))))
                         ;; "declared": the DEFUN has a DECLAIM FTYPE saying it
                         (when pos (list* pos :return label (and declared (list "declared")))))))))
        ;; the whole signature, for a line above the DEFUN
        (:signature (when r (list (car r) :signature (first data))))
        ;; after a test: what it proves
        ;; after a test: (POS :narrow TYPE VAR)
        (:narrow (when r
                   (list (cdr r) :narrow (second data) (string-downcase (symbol-name (first data))))))))))

;;; ------------------------------------------------------------------
;;; REPL use: check every DEFUN as SBCL macroexpands it, whether it came
;;; from the REPL, C-c C-c, or LOAD. The code is not changed.

(defmacro reveal-type (form)
  "Evaluates FORM. The type checker reports FORM's type as a note."
  form)

(defvar *old-hook* nil)
(defvar *in-check* nil)

(defun type-check-hook (expander form env)
  (when (and (not *in-check*) (consp form) (eq (car form) 'defun))
    (let ((*in-check* t))
      (handler-case (print-diagnostics (check-defun form) *error-output*)
        (error (e) (format *error-output* "~&slynk-types: could not check ~a: ~a~%" (second form) e)))))
  (funcall (or *old-hook* #'funcall) expander form env))

(defun install ()
  "Check every DEFUN typed at the REPL or loaded from now on."
  (unless (eq *macroexpand-hook* 'type-check-hook)
    (setf *old-hook* *macroexpand-hook* *macroexpand-hook* 'type-check-hook))
  t)

(defun uninstall ()
  (when (eq *macroexpand-hook* 'type-check-hook)
    (setf *macroexpand-hook* (or *old-hook* 'funcall)))
  t)

;; Slynk module: `slynk-require' checks for this (see sly-cl-forms-require).
(provide :slynk-types)
