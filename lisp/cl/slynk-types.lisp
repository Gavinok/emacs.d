;;;; slynk-types.lisp: a gradual type checker for Common Lisp, for Flymake.
;;;;
;;;; Prototype, SBCL only: it uses SBCL's type algebra and info database, all of
;;;; it through slynk-internals.lisp.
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
;;;;   * the conditions a function can signal (see slynk-conditions.lisp)
;;;;
;;;; Severities: :TYPE-ERROR (the types can never overlap, so the call fails
;;;; every time it runs), :TYPE-WARNING (it may fail), :TYPE-NOTE.

;; Emacs sends or loads these two first.  By hand, LOAD finds them next to this file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SLYNK-INTERNALS")
    (load (merge-pathnames "slynk-internals.lisp" '#.(or *compile-file-truename* *load-truename* #p""))))
  (unless (find-package "SLYNK-CONDITIONS")
    (load (merge-pathnames "slynk-conditions.lisp" '#.(or *compile-file-truename* *load-truename* #p"")))))

(defpackage #:slynk-types
  (:use #:cl #:slynk-internals #:slynk-conditions)
  (:export #:check-toplevels #:check-form #:check-defun #:reveal-type
           #:*strict* #:*loaded-date* #:print-diagnostics #:reset #:signature-of
           #:install #:uninstall
           ;; from slynk-conditions
           #:*known-signals* #:*deferring-functions* #:forget-signals #:scan-toplevels #:signals-of #:condition-tree))

(in-package #:slynk-types)

(defvar *loaded-date* (get-universal-time))

;;; ------------------------------------------------------------------
;;; Types: a type object of SBCL's (see slynk-internals), or (:DYN . type) for
;;; a gradual type. (:DYN . T) is plain DYNAMIC. (:DYN . STRING) is "unknown,
;;; but at least a string", which is what an untyped value becomes after a
;;; STRINGP test (Elixir's dynamic(string())).

(defparameter +t+ +any+)
(defparameter +nil+ +nothing+)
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
         (dyn (type-or (base a) (base b)) (or (dyn-reason a) (dyn-reason b))))
        (t (type-or a b))))

(defun meet (a b)
  (let ((m (type-and (base a) (base b))))
    (if (or (dyn-p a) (dyn-p b)) (dyn m (or (dyn-reason a) (dyn-reason b))) m)))

(defun minus (a b)
  (let ((m (type-and (base a) (type-not (base b)))))
    (if (dyn-p a) (dyn m (dyn-reason a)) m)))

(defun same-type-p (a b)
  (and (eq (dyn-p a) (dyn-p b)) (type-equal-p (base a) (base b))))

(defun show (ty)
  "TY as a type specifier. (:DYN . X) shows as X: for a person, \"an
unknown value known to be a string\" is a string."
  (cond ((and (dyn-p ty) (eq (base ty) +t+)) 'dynamic)
        (t (unparse-type (base ty)))))

(defun from-values (vt)
  "Single value of a values type. A T result from a stub becomes DYNAMIC:
the stdlib says T when it means 'depends', as GETHASH and AREF do."
  (let ((ty (first-value-type vt)))
    (if (eq ty +t+) (dyn) ty)))

;;; WALK returns the type of a form's first value, and leaves the types of the
;;; others in *VALUES* for the few forms that want them.  Every form that isn't
;;; a tail call of another sets it: ONE-VALUE, NOT-FOLLOWED or GIVE.

(defparameter +one-value+ (cons '() +null+) "*VALUES* of a form with a single value.")

(defvar *values* nil
  "The values after the first of the form walked last, as (TYPES . REST): the
type of each, then that of any further one.  REST is NULL when there are no
more, as a missing value reads as NIL.  NIL: nothing is known about them.")

(defun one-value (ty) (setf *values* +one-value+) ty)

(defun not-followed (fmt &rest args)
  "An unknown result, with any number of values.  FMT and ARGS say why."
  (setf *values* nil)
  (dyn +t+ (apply #'because fmt args)))

(defun other-value (values n)
  "The type of value N, 0 being the second, in VALUES, a *VALUES*."
  (cond ((null values) (dyn))
        ((nth n (car values)))
        (t (cdr values))))

(defun other-values (vt)
  "The values after the first of a values type, as in *VALUES*."
  (flet ((gradual (ty) (if (eq ty +t+) (dyn) ty))
         (maybe (ty) (type-or ty +null+)))
    (multiple-value-bind (kind required optional more) (values-type-parts vt)
      (ecase kind
        (:unknown nil)
        (:single +one-value+)
        (:values (cons (mapcar #'gradual (cdr (append required (mapcar #'maybe optional))))
                       (if more (gradual (maybe more)) +null+)))))))

;; What a form gave, kept while others are walked: (TYPE . *VALUES*)
(defun result (ty) (cons ty *values*))
(defun give (result) (setf *values* (cdr result)) (car result))

(defun join-results (results)
  "What a form gives that ends in one of RESULTS."
  (let ((values (mapcar #'cdr (remove-if #'never-returns-p results :key #'car))))
    (setf *values*
          (and values (notany #'null values)
               (cons (loop for i below (reduce #'max (mapcar (lambda (v) (length (car v))) values))
                           collect (reduce #'join (mapcar (lambda (v) (other-value v i)) values)))
                     (reduce #'join (mapcar #'cdr values)))))
    (reduce #'join (mapcar #'car results))))

(defun same-values-p (a b)
  (if (and a b)
      (and (= (length (car a)) (length (car b)))
           (every #'same-type-p (car a) (car b))
           (same-type-p (cdr a) (cdr b)))
      (eq a b)))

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
        ;; (or list (simple-array * (*)) extended-sequence) and
        ;; the like: SBCL's spelling of SEQUENCE
        ((and (consp spec) (eq (car spec) 'or)
              (member +extended-sequence+ spec))
         (let ((rest (remove +extended-sequence+ (cdr spec))))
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

(defun result-string (ty values &optional (spell #'hint-type))
  "TY, or (values TY ...) when something is known about the other VALUES."
  (if (and (not (never-returns-p ty)) (notevery #'unknown-p (car values)))
      (format nil "(values~{ ~a~})" (mapcar spell (cons ty (car values))))
      (funcall spell ty)))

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
;;; Problems in the checker itself.  An error while checking one form must not
;;; cost you the rest, but it must not pass for a clean form either: it may be
;;; an SBCL internal that changed.  So go on, and remember it.

(defvar *problems* '() "List of (item condition), newest first.")
(defvar *item* nil "The (FORM START END PACKAGE) being checked, if any.")

(defmacro noting-problems (&body body)
  "The values of BODY, or NIL and a note in *PROBLEMS* if it gets an error."
  `(handler-case (progn ,@body)
     (error (c) (push (list *item* c) *problems*) nil)))

(defun problem-list ()
  "*PROBLEMS*, oldest first, as (start end name condition), each once.  START,
END and NAME, a string, are NIL for what isn't about one form."
  (remove-duplicates
   (loop for (item c) in (reverse *problems*)
         for (form start end) = item
         collect (list start end
                       (and (consp form)
                            (let ((*print-length* 4) (*print-level* 2) (*print-pretty* nil)
                                  (*print-case* :downcase))
                              (ignore-errors
                               (prin1-to-string (if (consp (cdr form)) (second form) (first form))))))
                       c))
   ;; Forms are checked several times over, with the same error each time.
   :test (lambda (a b) (and (eql (first a) (first b)) (eq (type-of (fourth a)) (type-of (fourth b)))))
   :from-end t))

;;; ------------------------------------------------------------------
;;; Signatures

(defstruct sig
  (required '()) (optional '()) (rest nil) (keys '()) (keyp nil)
  (allow-other-keys nil) (returns (dyn)) (values nil) (source :unknown) (lambda-list :unknown))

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
  (let ((result (function-type-result ft)) (parts (function-type-parts ft)))
    (apply #'make-sig :returns (from-values result) :values (other-values result) :source source
           (or parts (list :rest +t+)))))

(defun valid-fun-name-p (name)
  (or (symbolp name) (and (consp name) (eq (car name) 'setf) (symbolp (second name)))))

(defun declared-ftype (name)
  (or (gethash name *local-ftypes*)
      (and (valid-fun-name-p name) (declared-function-type name))))

(defun struct-accessor-sig (name)
  "SBCL's derived type for a DEFSTRUCT reader says its argument is T (the
check happens inside), so read the structure description instead."
  (multiple-value-bind (struct slot-type found) (structure-reader name)
    (when found
      (make-sig :required (list (ct struct))
                :returns (let ((ty (safe-ct slot-type)))
                           (if (or (null ty) (eq ty +t+)) (dyn) ty))
                :values +one-value+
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
            ;; and one that gives only the first value, the others
            (when (and mine (null (car (sig-values s))))
              (setf (sig-values s) (sig-values mine)))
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
           (let ((ft (function-type name)))
             (and ft
                  (sig-from-fun-type ft (if (and (symbolp name)
                                                 (eq (symbol-package name) (find-package :cl)))
                                            :stdlib :image)))))))

(defvar *exit-env* nil
  "Set by an IF with a branch that never returns, like (unless x (error ...)):
the environment that holds after it, for the rest of the body.")

;;; ------------------------------------------------------------------
;;; Forms that matter for conditions: walked as written, since what they expand
;;; to hides who handles what (see slynk-conditions).

(defun walk-quietly (thunk)
  "Walk code the type checker leaves alone, for its events only."
  (when (and *recording* *node*)
    (let ((*diags* '()) (*collect* nil) (*exit-env* nil))
      (ignore-errors (funcall thunk))))
  (dyn))

(defun walk-macrolet (form env)
  (walk-quietly
   (lambda ()
     (let ((*macro-env*
             (add-macros (second form) *macro-env*)))
       (walk-body (nth-value 1 (parse-declares (cddr form))) env)))))

(defun walk-symbol-macrolet (form env)
  (walk-quietly
   (lambda ()
     (walk-body (nth-value 1 (parse-declares (cddr form)))
                ;; the names stand for forms, whatever a variable outside is
                (append (mapcar (lambda (b) (cons (first b) (cons (dyn) nil))) (second form)) env)))))

(defun walk-local-functions (form env)
  "FLET and LABELS: each function gets a node, so that it signals where it is
called, not where it is defined."
  (let* ((defs (second form))
         (new (and *recording* *node*
                   (mapcar (lambda (d) (cons (car d) (make-node :name (node-name *node*) :key :local
                                                                :form (node-form *node*) :package *package*)))
                           defs)))
         (inside (append new *local-nodes*)))
    (dolist (def defs)
      (let ((node (cdr (assoc (car def) new :test #'equal)))
            (*local-nodes* (if (eq (car form) 'labels) inside *local-nodes*)))
        (when node (push node *nodes*))
        (let ((*node* node) (*frames* (if node '() *frames*)))
          (walk-lambda `(lambda ,@(cdr def)) env))))
    (let ((*local-nodes* inside))
      (walk-body (nth-value 1 (parse-declares (cddr form))) env))))

(defun walk-handler-case (form env)
  "Its expansion hides which conditions are caught, so read the form itself."
  (destructuring-bind (expression &rest clauses) (cdr form)
    (let* ((no-error (find :no-error clauses :key #'car))
           (clauses (remove :no-error clauses :key #'car))
           (made (mapcar (lambda (c) (make-clause :spec (car c))) clauses))
           (results (let ((*frames* (cons made *frames*)) (*exit-env* nil))
                      (list (result (walk expression env))))))
      (when no-error (setf results (list (result (walk-lambda `(lambda ,@(cdr no-error)) env)))))
      (loop for (spec ll . body) in clauses for clause in made
            do (multiple-value-bind (decls body) (parse-declares body)
                 (let* ((var (car ll))
                        (*condition-vars* (if var (acons var clause *condition-vars*) *condition-vars*))
                        (*exit-env* nil))
                   (push (result
                          (walk-body body (if var
                                              (bind env var (or (cdr (assoc var decls))
                                                                (safe-ct spec)
                                                                (dyn +t+ (because "~a isn't a type the image knows yet" spec))))
                                              env)))
                         results))))
      (join-results (nreverse results)))))

(defun walk-handler-bind (form env)
  "A handler that returns has declined, so only one that always leaves counts."
  (destructuring-bind (bindings &rest body) (cdr form)
    (let ((made (mapcar (lambda (b) (make-clause :spec (first b) :catches nil)) bindings)))
      (let ((result (let ((*frames* (cons made *frames*))) (result (walk-body body env)))))
        (loop for (nil handler) in bindings for clause in made
              for lam = (cond ((and (consp handler) (eq (car handler) 'lambda)) handler)
                              ((and (consp handler) (eq (car handler) 'function)
                                    (consp (second handler)) (eq (car (second handler)) 'lambda))
                               (second handler)))
              do (let ((*exit-env* nil))
                   (setf (clause-catches clause)
                         (if lam
                             (let ((*handler-body* t)
                                   (*condition-vars* (acons (car (second lam)) clause *condition-vars*)))
                               (never-returns-p (walk-lambda lam env)))
                             (let* ((name (and (consp handler) (member (car handler) '(function quote))
                                               (second handler)))
                                    (sig (and name (signature-of name))))
                               (when name (note-call name '()))
                               (unless name (walk handler env))
                               (and sig (never-returns-p (sig-returns sig))))))))
        (give result)))))

(defun walk-restart-case (form env)
  "Walked as written: the expansion of (restart-case (error 'foo) ...) no
longer shows FOO."
  (let ((results
          (let ((*exit-env* nil)
                (*frames* (cons (make-restart-frame
                                 :restarts (loop for (name ll) in (cddr form)
                                                 when name
                                                   collect (cons name (or (position-if (lambda (p) (member p lambda-list-keywords)) ll)
                                                                          (length ll)))))
                                *frames*)))
            (list (result (walk (second form) env))))))
    (dolist (c (cddr form))
      (let ((*exit-env* nil))
        (push (result (walk-lambda
                       `(lambda ,(second c)
                          ,@(loop for rest = (cddr c) then (cddr rest)
                                  while (member (car rest) '(:report :interactive :test))
                                  finally (return rest)))
                       env))
              results)))
    (join-results (nreverse results))))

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
          ((and (constantp var) (boundp var)) (type-of-value (symbol-value var)))
          ((gethash var *local-vartypes*))
          ;; special variable: its global declaim, read from the image
          ((let ((ty (declared-variable-type var)))
             (cond ((null ty) nil)
                   ((type-known-p ty) ty)
                   (t (dyn +t+ (because "the type declared for ~a isn't defined yet" var))))))
          ((eq (variable-kind var) :special)
           (dyn +t+ (because "~a has no declared type: add (declaim (type … ~a))" var var)))
          (t (dyn +t+ (because "~a isn't a variable the checker knows" var))))))

(defun declared-var-type (var env)
  "The type a variable is declared to hold, for checking assignments."
  (or (cdr (lookup var env))
      (and (not (lookup var env))
           (or (gethash var *local-vartypes*)
               (let ((ty (declared-variable-type var)))
                 (and ty (type-known-p ty) ty))))))

(defun bind (env var type &optional declared)
  "A static T (from (DECLARE (TYPE T X)), a T specializer, an FTYPE of T)
usually means 'not checked' in CL, so outside :PEDANTIC it is DYNAMIC."
  (when (and (eq type +t+) (not (eq *strict* :pedantic)))
    (setf type (dyn +t+ (because "~a has type T, which means not checked: declare a narrower type, or use pedantic strictness" var))))
  (acons var (cons type declared) env))

(defun type-when-assigned (entry)
  "What is known about the variable of ENTRY, one of ENV's, after a SETQ."
  (destructuring-bind (var type . declared) entry
    (declare (ignore type))
    (cadr (first (bind '() var (or declared (assigned var)) declared)))))

(defun forget-narrowing (vars env)
  "VARS have been assigned, so what tests proved about them no longer holds.
Changes ENV itself: whatever is walked from here on runs later."
  (dolist (entry env)
    (when (member (car entry) vars)
      (setf (cadr entry) (type-when-assigned entry)))))

(defun without-narrowing (vars env)
  "ENV for code that runs at some other time, when VARS may have been assigned."
  (let ((new env))
    (dolist (var (remove-duplicates vars) new)
      (let ((entry (assoc var env)))
        (when entry
          (push (list* var (type-when-assigned entry) (cddr entry)) new))))))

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
       (or (and (subtype-p a (ct 'number))
                (types-overlap-p e (ct 'number)))
           (and (subtype-p a (ct 'array))
                (types-overlap-p e (ct 'array)))
           (let ((leftover (type-and a (type-not e))))
             (and (not (types-overlap-p leftover +null+))
                  (notany (lambda (m) (not (types-overlap-p m e))) (union-members a)))))))

(defun check-arg (actual expected what &optional form)
  "The heart of it: compare a value's type with the type wanted there.
TYPE-ERROR: they can't overlap, so this fails every time it runs.
TYPE-WARNING: it may fail. Gradual (DYN) types and code a macro wrote get
only the TYPE-ERROR test, so untyped code and expansions stay quiet."
  (let ((a (base actual)) (e (base expected)))
    (cond ((eq e +t+) t)
          ((not (types-overlap-p a e))
           (report :type-error form "~a is ~a, which can never be ~a" what
                   (type-string actual) (type-string expected)))
          ((or (dyn-p actual) (dyn-p expected) (not *user-call*)) t)
          ((relaxed-ok-p a e) t)
          ((not (subtype-p a e))
           (report :type-warning form "~a is ~a, which may not be ~a" what
                   (type-string actual) (type-string expected))))))

(defmacro expanding (&body body)
  "Run BODY, which expands macros, without the warnings they may signal.
Nobody handles those here, so they would be printed at the REPL, again for
each time a form is expanded.  The compiler reports the ones that matter;
others are only about the placeholders of #. forms, which look the same to CASE."
  `(let ((*macroexpand-hook* #'funcall))
     (handler-bind ((warning #'muffle-warning)) ,@body)))

(defun expand-1 (form)
  (expanding (macroexpand-1 form *macro-env*)))

(defun expand-all (form)
  (expanding (expand-all-macros form *macro-env*)))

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
                 (when (and (eq (car f) 'multiple-value-setq) (consp (cdr f)) (listp (second f)))
                   (loop for v on (second f) while (consp v) do (push (car v) out)))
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
                            (find-symbol (subseq name 0 (- n 2)) (symbol-package op)))))
          (and struct (structure-predicate-p op struct) (safe-ct struct))))))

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
(defvar *blocks* '() "alist block-name -> what each RETURN-FROM gives, as RESULTs")

(defun never-returns-p (ty) (and (not (dyn-p ty)) (eq ty +nil+)))

(defun walk-body (forms env)
  "Walk FORMS in order. After a guard clause, the forms that follow know
what it proved: after (unless x (return)), X is not NIL."
  (let ((ty (one-value +null+)))
    (dolist (f forms ty)
      (let ((*exit-env* nil))
        (setf ty (walk f env))
        (when *exit-env* (setf env *exit-env*))))))

(defun walk (form env)
  (cond
    ((symbolp form) (one-value (var-type form env)))
    ((atom form) (one-value (type-of-value form)))
    ((not (symbolp (car form)))         ; ((lambda ...) ...)
     (mapc (lambda (a) (walk a env)) (cdr form))
     (not-followed "a call of a LAMBDA form isn't followed yet"))
    (t (let* ((user (user-form-p form))
              (*user-call* user)
              (*context* (if user form *context*))
              (ty (walk-compound (car form) form env)))
         (when (and user *collect*) (hint :type form ty))
         ty))))

(defun bind-value (env var ty decls mutated form)
  "ENV with VAR bound to a value of type TY, which FORM gave."
  (let ((decl (cdr (assoc var decls))))
    (when decl
      (check-arg ty decl (format nil "the initial value of ~(~a~)" var) form))
    (bind env var
          (cond (decl decl)
                ((member var mutated) (assigned var))
                (t ty))
          decl)))

(defun walk-let (form env sequential)
  (destructuring-bind (bindings &rest body) (cdr form)
    (multiple-value-bind (decls body) (parse-declares body)
      (let ((mutated (mutated-vars body)) (new env) (*aliases* *aliases*))
        (dolist (b bindings)
          (let* ((var (if (consp b) (car b) b))
                 (init (if (consp b) (second b) nil))
                 (ity (walk init (if sequential new env))))
            (when (and (consp b) (user-form-p b) (not (assoc var decls)))
              (hint :bind b var (hint-type (if (member var mutated) (assigned var) ity))))
            (setf new (bind-value new var ity decls mutated
                                  (if (consp b) (or (and (consp init) init) b) b)))
            (when (and (symbolp var) (null (symbol-package var))
                       (symbolp init) init (lookup init env) (not (member var mutated)))
              (push (cons var init) *aliases*))))
        (let ((*aliases* *aliases*)) (walk-body body new))))))

(defun ignored-vars (body)
  "The variables that the declarations at the start of BODY say to ignore."
  (loop for f in body
        while (and (consp f) (eq (car f) 'declare))
        append (loop for d in (cdr f)
                     when (and (consp d) (eq (car d) 'ignore)) append (cdr d))))

(defun value-type (n result form)
  "The type of value N, from 0, of FORM, which gave RESULT."
  (let ((ty (if (zerop n) (car result) (other-value (cdr result) (1- n)))))
    (if (and (plusp n) (unknown-p ty))
        (dyn +t+ (because "the type of value ~d of ~a isn't known" (1+ n) (short form)))
        ty)))

(defun walk-multiple-value-bind (form env)
  "Walked as written: it expands to a MULTIPLE-VALUE-CALL of a LAMBDA."
  (destructuring-bind (vars values-form &rest body) (cdr form)
    (let ((result (result (walk values-form env)))
          (ignored (ignored-vars body)) (new env))
      (multiple-value-bind (decls body) (parse-declares body)
        (let ((mutated (mutated-vars body)))
          (loop for var in vars for n from 0
                for ty = (value-type n result values-form)
                do (when (and (symbolp var) (user-form-p vars)
                              (not (assoc var decls)) (not (member var ignored)))
                     (hint :bind vars var (hint-type (if (member var mutated) (assigned var) ty)) n))
                   (setf new (bind-value new var ty decls mutated values-form))))
        (walk-body body new)))))

(defun walk-the (form env)
  (let* ((ty (walk (third form) env))
         (vt (parse-values-type (second form)))
         (want (and vt (first-value-type vt)))
         ;; (the fixnum ...) says nothing about the others, not that there are none.
         (others (and vt (eq (values-type-parts vt) :values) (car (other-values vt)))))
    (when (and others (every (lambda (o) (type-known-p (base o))) others))
      (setf *values*
            (cons (loop for want in others for i from 0
                        for ty = (other-value *values* i)
                        do (check-arg ty want (format nil "value ~d of ~a in THE" (+ i 2) (short (third form)))
                                      (third form))
                        collect (meet ty want))
                  (dyn))))
    (cond ((not (and want (type-known-p want))) ty)
          (t (check-arg ty want (format nil "~a in THE" (short (third form))) (third form))
             (meet ty want)))))

(defvar *go-tags* '() "The tags of the GOs walked so far in the innermost TAGBODY.")

(defun walk-tagbody (form env)
  "NIL, or no value at all when its end can't be reached, as in (loop (f))."
  (let ((statements '()) (reached t) (tags '()))
    (let ((*go-tags* '()) (*exit-env* nil))
      ;; It may go round again after any SETQ in it.
      (forget-narrowing (mutated-vars-1 (cdr form)) env)
      (dolist (f (cdr form))
        (cond ((atom f) (push (list :tag f) statements))
              ((never-returns-p (walk f env)) (push '(:never-returns) statements))))
      ;; Now that every GO is known.
      (loop for (kind tag) in (nreverse statements)
            do (cond ((eq kind :never-returns) (setf reached nil))
                     ((not reached) (setf reached (go-to-p tag form)))))
      (setf tags *go-tags*))
    ;; Some may be to the tags of a TAGBODY around this one.
    (setf *go-tags* (union tags *go-tags*))
    (if reached (one-value +null+) +nil+)))

(defun go-to-p (tag form)
  "Can a (GO TAG) in the TAGBODY FORM run?  True if in doubt."
  (or (member tag *go-tags*)
      ;; Not everything is walked: look in the expansion too.
      (let ((expansion (if (tree-find-if (lambda (x) (member x *opaque-macros*)) form)
                           :unknown
                           (handler-case (expand-all form) (error () :unknown)))))
        (or (eq expansion :unknown)
            (tree-find-if (lambda (x) (and (consp x) (eq (car x) 'go) (consp (cdr x)) (eql (second x) tag)))
                          expansion)))))

(defun tree-find-if (test tree)
  "Is TEST true of TREE, or of a list or atom in it?  Code may be circular."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((look (x)
               (cond ((funcall test x) t)
                     ((atom x) nil)
                     ((gethash x seen) nil)
                     (t (setf (gethash x seen) t)
                        (or (look (car x)) (look (cdr x)))))))
      (look tree))))

(defun walk-compound (op form env)
  (case op
    ((quote) (one-value (type-of-value (second form))))
    ((function)
     (let ((f (second form)))
       (when (and (consp f) (eq (car f) 'lambda))
         ;; Given to a function, it is taken to run there, inside the handlers
         ;; around the call. Kept in a variable or returned, who knows.
         (let ((*node* (and *callback* *node*)) (*callback* nil))
           (walk-lambda f env)))
       (one-value (ct 'function))))
    ((if)
     (destructuring-bind (test then &optional else) (cdr form)
       (walk test env)
       (multiple-value-bind (te fe) (narrow test env)
         ;; (and x (setf x (cdr x))): X was tested before it was assigned.
         (let ((vars (and (consp test) (mutated-vars-1 test))))
           (when vars (forget-narrowing vars te) (forget-narrowing vars fe)))
         (narrow-hints test env te)
         (let ((then (let ((*exit-env* nil)) (result (walk then te))))
               (else (let ((*exit-env* nil)) (result (walk else fe)))))
           (setf *exit-env* (cond ((never-returns-p (car then)) fe)
                                  ((never-returns-p (car else)) te)))
           (join-results (list then else))))))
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
              (forget-narrowing (list var) env)
           finally (return (one-value ty))))
    ((the) (walk-the form env))
    ((block)
     (let* ((*blocks* (acons (second form) '() *blocks*))
            (result (result (walk-body (cddr form) env))))
       (join-results (cons result (cdr (first *blocks*))))))
    ((return-from)
     (let ((result (result (walk (third form) env)))
           (cell (assoc (second form) *blocks*)))
       (when cell (push result (cdr cell)))
       +nil+))
    ((tagbody) (walk-tagbody form env))
    ((go) (pushnew (second form) *go-tags*) +nil+)
    ((flet labels)
     ;; local functions: walked for errors, called as DYNAMIC
     (let ((*local-fns* (append (mapcar #'car (second form)) *local-fns*)))
       (walk-local-functions form env)))
    ;; Checked as unknown for now; walked only for what they signal.
    ((macrolet) (walk-macrolet form env)
     (not-followed "~a isn't followed yet" op))
    ((symbol-macrolet) (walk-symbol-macrolet form env)
     (not-followed "~a isn't followed yet" op))
    ((unwind-protect multiple-value-prog1)
     (let ((result (result (walk (second form) env))))
       (walk-body (cddr form) env)
       (give result)))
    ((multiple-value-bind) (walk-multiple-value-bind form env))
    ((multiple-value-list) (walk (second form) env) (one-value (ct 'list)))
    ((nth-value)
     (destructuring-bind (n values-form) (cdr form)
       (walk n env)
       (let ((result (result (walk values-form env))))
         (one-value (if (typep n 'unsigned-byte)
                        (value-type n result values-form)
                        (dyn +t+ (because "which value of ~a this is depends on ~a"
                                          (short values-form) (short n))))))))
    ((multiple-value-call)
     (mapc (lambda (a) (walk a env)) (cddr form))
     ;; The function isn't type checked for now; walked only for what it signals.
     (walk-quietly (lambda ()
                     (let ((*callback* t))
                       (walk (second form) env)
                       (note-function-argument (second form)))))
     (not-followed "the checker doesn't follow the value of ~a" op))
    ((catch throw eval-when load-time-value progv)
     (mapc (lambda (a) (walk a env)) (cddr form))
     (not-followed "the checker doesn't follow the value of ~a" op))
    (t
     (cond ((eq op 'handler-case) (walk-handler-case form env))
           ((eq op 'handler-bind) (walk-handler-bind form env))
           ((eq op 'restart-case) (walk-restart-case form env))
           ((reveal-type-p op)
            (let ((ty (walk (second form) env)))
              (report :type-note form "~a is ~a" (short (second form)) (type-string ty))
              ty))
           ((member op *opaque-macros*)
            (not-followed "~a is an opaque macro, so it isn't expanded: wrap it in (the TYPE …)" op))
           ((and (special-operator-p op) (string= (symbol-name op) "WITH-SOURCE-FORM"))
            ;; SBCL-only special form: its first argument is source, not code
            (walk-body (cddr form) env))
           ((and (special-operator-p op) (not (macro-function op))
                 (not (eq (symbol-package op) (find-package :cl))))
            ;; Other implementation-only special forms. Those that are macros too
            ;; expand to standard code, below: TRULY-THE to THE.
            (not-followed "~a is an SBCL special form the checker doesn't know" op))
           ((and (special-operator-p op) (not (macro-function op)))
            (mapc (lambda (a) (walk a env)) (cdr form))
            (not-followed "the checker doesn't follow the value of ~a" op))
           ((macro-function op *macro-env*)
            (let ((exp (handler-case (expand-1 form) (error () :failed))))
              (if (eq exp :failed)
                  (not-followed "~a signalled an error when expanded" op)
                  (walk exp env))))
           (t (walk-call op form env))))))

(defun reveal-type-p (op)
  "REVEAL-TYPE in any package, so it works unqualified in a buffer too."
  (and (symbolp op) (string= (symbol-name op) "REVEAL-TYPE")
       (or (eq op 'reveal-type) (not (fboundp op)))))

(defun walk-lambda (lam env)
  (destructuring-bind (ll &rest body) (cdr lam)
    (multiple-value-bind (decls body) (parse-declares body)
      (let ((new (without-narrowing (mutated-vars body) env)))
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
                    collect (whole-streams
                             (reduce #'join
                                     (mapcar (lambda (m)
                                               (let ((s (nth i (sb-mop:method-specializers m))))
                                                 (if (typep s 'sb-mop:eql-specializer)
                                                     (ct `(eql ,(sb-mop:eql-specializer-object s)))
                                                     (or (safe-ct (class-name s)) +t+))))
                                             methods)))))
         (returns (if (every (lambda (m) (typep m 'sb-mop:standard-reader-method)) methods)
                      (reduce #'join
                              (mapcar (lambda (m)
                                        (or (safe-ct (sb-mop:slot-definition-type
                                                      (sb-mop:accessor-method-slot-definition m)))
                                            +t+))
                                      methods))
                      (dyn))))
    (make-sig :required req :rest +t+ :returns (if (eq returns +t+) (dyn) returns)
              :values (and (every (lambda (m) (typep m 'sb-mop:standard-reader-method)) methods)
                           +one-value+)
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
         (deferring (deferring-p name))
         (types (mapcar (lambda (a)
                          (let ((*callback* (and (not deferring) (function-form-p a))))
                            (prog1 (walk a env)
                              (when *callback* (note-function-argument a)))))
                        args)))
    (note-call name args)
    (when (and *handler-body* (eq name 'invoke-restart))
      (return-from walk-call +nil+))
    (when (eq name 'values)
      (setf *values* (cons (cdr types) +null+))
      (return-from walk-call (if types (first types) +null+)))
    (when *where* (pushnew name *callees* :test #'equal))
    (when (member name *local-fns* :test #'equal)
      (return-from walk-call
        (not-followed "~a is a local function, whose result isn't followed yet: wrap the call in (the TYPE …)" name)))
    (when (eq name 'make-instance)
      (return-from walk-call (one-value (check-make-instance args types))))
    (let ((sig (or (signature-of name)
                   (and (fboundp* name) (typep (fdefinition name) 'generic-function)
                        (sb-mop:generic-function-methods (fdefinition name))
                        (generic-sig (fdefinition name))))))
      (cond
        ((null sig)
         (when (and *report-undefined* (not (fboundp* name)) (not (equal name *where*)))
           (report :type-warning form "undefined function ~a" name))
         (setf *values* nil)
         (dyn +t+ (cond ((equal name *where*)
                         (because "~a calls itself, and its own result type isn't known yet: add (declaim (ftype (function (…) TYPE) ~a))" name name))
                        ((not (fboundp* name))
                         (because "~a isn't defined in the image yet: load it, or add (declaim (ftype (function (…) TYPE) ~a))" name name))
                        (t (because "SBCL has no type for ~a: add (declaim (ftype (function (…) TYPE) ~a))" name name)))))
        (t (check-call name sig args types form)
           (setf *values* (refine-values name types (sig-values sig)))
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
  (flet ((all (ty) (and types (every (lambda (a) (subtype-p (base a) ty)) types)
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
                     ((subtype-p seq (ct 'list)) (ct 'list))
                     ((subtype-p seq (ct 'string)) (ct 'string))
                     ((subtype-p seq (ct 'vector)) (ct 'vector))))))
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

(defun refine-values (name types values)
  "As REFINE-RESULT, for the values after the first."
  (case name
    ((floor ceiling truncate round)
     (flet ((all (ty) (every (lambda (a) (subtype-p (base a) ty)) types)))
       (let ((ty (cond ((all (ct 'integer)) (ct 'integer))
                       ((all (ct 'rational)) (ct 'rational))
                       (t (ct 'real)))))
         (cons (list (if (some #'dyn-p types) (dyn ty) ty)) +null+))))
    (t values)))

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

(defun signature-string (name sig)
  "The DECLAIM FTYPE you would write for NAME, with T for an argument of
unknown type: (declaim (ftype (function (string &key (:start fixnum)) t) f)).
Second and third values: its argument types, in parentheses, and its result."
  (flet ((ty (x) (if (and (dyn-p x) (eq (base x) +t+)) "t" (hint-type x))))
    (let ((arguments
            (format nil "(~{~a~^ ~})"
                    (append (mapcar #'ty (sig-required sig))
                            (and (sig-optional sig) (cons "&optional" (mapcar #'ty (sig-optional sig))))
                            (and (sig-rest sig) (not (sig-keyp sig)) (list "&rest" (ty (sig-rest sig))))
                            (and (sig-keyp sig)
                                 (cons "&key" (mapcar (lambda (k) (format nil "(~(~s~) ~a)" (car k) (ty (cdr k))))
                                                      (sig-keys sig)))))))
          (result (result-string (sig-returns sig) (sig-values sig) #'ty)))
      (values (format nil "(declaim (ftype (function ~a ~a) ~a))" arguments result
                      (let ((*print-case* :downcase)) (prin1-to-string name)))
              arguments result))))

(defun sig-equal (a b)
  (and a b
       (= (length (sig-required a)) (length (sig-required b)))
       (every #'same-type-p (sig-required a) (sig-required b))
       (= (length (sig-optional a)) (length (sig-optional b)))
       (every #'same-type-p (sig-optional a) (sig-optional b))
       (equal (mapcar #'car (sig-keys a)) (mapcar #'car (sig-keys b)))
       (same-type-p (sig-returns a) (sig-returns b))
       (same-values-p (sig-values a) (sig-values b))))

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
                        (let ((e env) (reqs (getf (function-type-parts ft) :required)))
                          (loop for p in ll for ty in reqs
                                until (member p lambda-list-keywords)
                                do (setf e (bind e p ty ty)))
                          e)
                        env))
               (*blocks* (acons (if (consp name) (second name) name) '() '()))
               (body (result (with-node (name nil form) (walk-body rest env))))
               (ret (join-results (cons body (cdr (first *blocks*)))))
               (others *values*)
               (declared (and ft (sig-from-fun-type ft :declared))))
          (when ft
            (check-arg ret (sig-returns declared)
                       (format nil "the result of ~(~a~)" name)
                       (or (car (last rest)) form))
            (when (and others (not (never-returns-p ret)))
              (loop for want in (car (sig-values declared)) for i from 0
                    do (check-arg (other-value others i) want
                                  (format nil "value ~d of the result of ~(~a~)" (+ i 2) name)
                                  (or (car (last rest)) form)))))
          (hint :return form name
                (if (and ft (not (dyn-p (sig-returns declared))))
                    (result-string (sig-returns declared) (sig-values declared))
                    (result-string ret others))
                ll (and ft t))
          (let ((new (lambda-list-sig ll decls ret)))
            (setf (sig-values new) others)
            ;; A DEFUN with its own DECLAIM FTYPE needs no lens line.
            (when (and *collect* (not ft))
              (apply #'hint :signature form (multiple-value-list (signature-string name new))))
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
        (with-node (name (append quals (mapcar (lambda (p) (if (consp p) (second p) t))
                                               (loop for p in ll until (member p lambda-list-keywords)
                                                     collect p)))
                    form)
          (walk-body body env))))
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
        (ftype (let ((ft (safe-ct (second spec))))
                 (when (and ft (function-type-p ft))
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
        (t (when *recording* (note-macro-definitions form))
           (let ((*where* nil) (*diags* '()))
             (walk form '())
             (reverse *diags*)))))

(defun note-macro-definitions (form)
  "Record the events of the functions a definer of the user's own makes, like
(defun-careful f ...). For the events only: its types aren't checked."
  (let ((op (car form)))
    (when (and (symbolp op) (macro-function op *macro-env*)
               (not (eq (symbol-package op) (find-package :cl)))
               (not (member op *opaque-macros*)))
      (let ((new (ignore-errors (expand-1 form))) (*collect* nil) (*hints* '()))
        (when (and (consp new) (not (eq new form)))
          (labels ((definitions (f)
                     (when (consp f)
                       (case (car f)
                         ((defun defmethod) (ignore-errors (check-form-1 f)))
                         ((progn locally) (mapc #'definitions (cdr f)))
                         ((eval-when) (mapc #'definitions (cddr f)))
                         (t (note-macro-definitions f))))))
            (definitions new)))))))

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

(defun first-token-end (text start end &optional (n 0))
  "Position after the first atom of the list at START in TEXT, or NIL.
With N, after the atom that many further on, all before it being atoms too.
Not a search for its name, which may come up again: (s (trim s))."
  (let ((pos (1+ start)))
    (loop
      (setf pos (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))
                                 text :start (min pos end) :end end))
      (cond ((null pos) (return nil))
            ((char= (char text pos) #\;)
             (setf pos (or (position #\Newline text :start pos :end end) end)))
            (t (setf pos (loop for p from pos to end
                               when (or (= p end) (token-boundary-p text p))
                                 return p))
               (when (minusp (decf n)) (return pos)))))))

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
                                   (strict *strict*) collect boundaries)
  "Check a buffer's toplevel forms without running them.
ITEMS: list of (FORM START END PACKAGE). RANGE-FN: cons -> (start . end) in
TEXT, or NIL. Every DEFUN is checked against the others, so the order of
definitions doesn't matter.
BOUNDARIES: names, as strings, of functions that should handle every error.
Returns (values diagnostics hints signals problems), signals as SIGNAL-REPORTS
makes them and problems as PROBLEM-LIST does: diagnostics are (start end severity
message), and hints are as HINT-ENTRY makes them."
  (let ((*sigs* (make-hash-table :test 'equal))
        (*forms* (make-hash-table :test 'equal))
        (*deps* (make-hash-table :test 'equal))
        (*local-ftypes* (make-hash-table :test 'equal))
        (*local-vartypes* (make-hash-table :test 'eq))
        (*user-conses* (make-hash-table :test 'eq))
        (*strict* strict) (*report-undefined* nil)
        (*macro-env* macro-env) (*opaque-macros* opaque-macros)
        (*mutated-cache* (make-hash-table :test 'eq))
        (*nodes* '()) (*buffer-conditions* (make-hash-table :test 'eq))
        (*problems* '()) (*item* nil)
        (out '()) (hints '()) (sites '()))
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
                   (let* ((*package* package) (*item* it)
                          (*toplevel-mutated*
                            (or (gethash form *mutated-cache*)
                                (setf (gethash form *mutated-cache*)
                                      (or (noting-problems (toplevel-mutated form)) '())))))
                     (noting-problems (setf diags (append diags (check-form-1 form)))))))
               (values diags *hints*))))
      (dolist (it items)
        (let ((*item* it)) (noting-problems (note-conditions (first it)))))
      ;; Declaims first, then settle the inferred signatures (a function's
      ;; result can depend on one defined further down), then the real pass.
      (dolist (it items)
        (when (and (consp (first it)) (eq (car (first it)) 'declaim))
          (let ((*package* (fourth it)) (*item* it)) (noting-problems (note-declaim (first it))))))
      (loop repeat 3
            for before = (loop for k being the hash-keys of *sigs* using (hash-value v)
                               collect (cons k v))
            do (let ((*strict* nil)) (run nil))
            until (and before
                       (= (length before) (hash-table-count *sigs*))
                       (every (lambda (e) (sig-equal (cdr e) (gethash (car e) *sigs*))) before)))
      (multiple-value-bind (diags raw-hints) (let ((*recording* t)) (run collect))
        (dolist (d diags)
          (let ((r (noting-problems (form-range (diag-form d) (diag-context d) range-fn text))))
            (when r
              (push (list (car r) (cdr r) (diag-severity d) (diag-message d)) out))))
        (dolist (h raw-hints)
          (let ((e (noting-problems (hint-entry h range-fn text))))
            (when e (push e hints)))))
      (note-unknown-callees)
      ;; A bug here must not cost you the type checker's answers.
      (noting-problems
       (multiple-value-bind (found signal-hints)
           (signal-reports *nodes* (solve-signals *nodes*) range-fn text boundaries)
         (setf sites found)
         (when collect (setf hints (append hints signal-hints))))))
    (values (nreverse out) hints sites (problem-list))))

;;; Libraries. A loaded library's macros, packages and types are all in the
;;; image, so its source files are enough: nothing is compiled or loaded again.

(defun scan-toplevels (items &key opaque-macros)
  "Work out what the functions defined by ITEMS, (FORM START END PACKAGE) as
for CHECK-TOPLEVELS, can signal, and keep it for later checks. ITEMS can come
from many files: all are solved together, so their order doesn't matter.
Returns how many functions there were, how many can signal something, and how
many forms could not be checked."
  (let ((*sigs* (make-hash-table :test 'equal)) (*forms* (make-hash-table :test 'equal))
        (*deps* (make-hash-table :test 'equal)) (*local-ftypes* (make-hash-table :test 'equal))
        (*local-vartypes* (make-hash-table :test 'eq)) (*user-conses* (make-hash-table :test 'eq))
        (*strict* nil) (*report-undefined* nil) (*macro-env* nil) (*opaque-macros* opaque-macros)
        (*mutated-cache* (make-hash-table :test 'eq))
        ;; Only affects types, and finding it out is most of a check's time.
        (*toplevel-mutated* '())
        (*nodes* '()) (*buffer-conditions* (make-hash-table :test 'eq)) (*recording* t)
        (*collect* nil) (*hints* '()) (*diags* '()) (*problems* '()))
    (dolist (it items)
      (let ((*package* (fourth it)) (*item* it))
        (noting-problems (check-form-1 (first it)))))
    (solve-signals *nodes* :summarize t)
    (let ((functions (remove :local *nodes* :key #'node-key)))
      (values (length functions) (count-if #'node-out functions) (length *problems*)))))

(defun hint-entry (h range-fn text)
  "The raw hint H, as made by HINT, for Emacs: a property list with its :KIND, or
NIL if its place isn't known. :LABEL is the text to show. All but :TYPE go at
one place, the offset :AT."
  (destructuring-bind (kind form &rest data) h
    (let ((r (and (consp form) (funcall range-fn form)))
          (*print-case* :downcase))
      (when r
        (ecase kind
          ;; The type of the form from :START to :END; :REASON says why it is unknown.
          (:type
           (let* ((ty (first data)) (why (and (unknown-p ty) (dyn-reason ty))))
             (list* :kind :type :start (car r) :end (cdr r) :label (hint-type ty)
                    (and why (list :reason why)))))
          ;; after the variable's name in (VAR INIT), or as number N of (VAR VAR ...)
          (:bind
           (destructuring-bind (var label &optional n) data
             (let ((pos (first-token-end text (car r) (cdr r) (or n 0))))
               ;; #+, #| and such in the list throw the counting off.
               (when (and pos
                          (or (null n)
                              (let ((from (- pos (length (symbol-name var)))))
                                (and (> from (car r))
                                     (string-equal (symbol-name var) text :start2 from :end2 pos)))))
                 (list :kind :bind :at pos :label label)))))
          ;; after the lambda list of a DEFUN; :DECLARED when a DECLAIM FTYPE says it
          (:return
           (destructuring-bind (name label ll declared) data
             (declare (ignore name))
             (let* ((llr (and (consp ll) (funcall range-fn ll)))
                    (pos (or (and llr (cdr llr))
                             ;; () reads as NIL, which has no range: find it
                             (let ((p (search "()" text :start2 (car r) :end2 (cdr r))))
                               (and p (+ p 2))))))
               (when pos
                 (list* :kind :return :at pos :label label (and declared (list :declared t)))))))
          ;; for a line above the DEFUN: the whole DECLAIM, or for a shorter line
          ;; its argument types and result apart
          (:signature
           (destructuring-bind (label arguments result) data
             (list :kind :signature :at (car r) :label label :arguments arguments :result result)))
          ;; after a test: what it proves about :VAR
          (:narrow
           (destructuring-bind (var label) data
             (list :kind :narrow :at (cdr r) :label label :var (string-downcase (symbol-name var))))))))))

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
