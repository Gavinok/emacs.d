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
;;;;   * the conditions a function can signal (see "Conditions" below)
;;;;
;;;; Severities: :TYPE-ERROR (the types can never overlap, so the call fails
;;;; every time it runs), :TYPE-WARNING (it may fail), :TYPE-NOTE.

;; Emacs sends or loads slynk-internals first.  By hand, LOAD finds it next to this file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SLYNK-INTERNALS")
    (load (merge-pathnames "slynk-internals.lisp" '#.(or *compile-file-truename* *load-truename* #p"")))))

(defpackage #:slynk-types
  (:use #:cl #:slynk-internals)
  (:export #:check-toplevels #:check-form #:check-defun #:reveal-type
           #:*strict* #:*loaded-date* #:print-diagnostics #:reset #:signature-of
           #:install #:uninstall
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
;;; Conditions: which ones can a function let out?
;;;
;;; While the walker goes through a body it records EVENTs: a condition
;;; signalled here, or a call that lets out whatever its callee does, each
;;; with the handlers around it. SOLVE-SIGNALS then propagates along the
;;; calls until nothing changes. No body is walked again for that, so a long
;;; chain of calls costs nothing extra.
;;;
;;; What it says is a "can", and silence proves nothing: SBCL doesn't record
;;; what compiled code signals, so a callee is known only when it is in this
;;; buffer, in one checked before (*SEEN-SIGNALS*), or in *KNOWN-SIGNALS*.
;;; Left out on purpose: WARN, and the TYPE-ERRORs nearly any call can give.

(defvar *recording* nil "Record events? Only in a buffer check's last pass.")
(defvar *node* nil "The function body whose events are being recorded.")
(defvar *nodes* '() "Every NODE of this check.")
(defvar *frames* '() "HANDLER-CASE and HANDLER-BIND forms around this one, innermost first.")
(defvar *local-nodes* '() "alist local function name -> NODE")
(defvar *condition-vars* '() "alist handler variable -> the CLAUSE that binds it")
(defvar *buffer-conditions* nil "Condition name -> parents, for the buffer's DEFINE-CONDITIONs.")
(defvar *callback* nil "True while walking a function given directly as an argument.")
(defvar *handler-body* nil "True inside a HANDLER-BIND handler.")

(defstruct node name key form package (events '()) (out '()))
(defstruct event kind what form frames)   ; KIND: :CONDITION, :CALL, :LOCAL, :RETHROW
(defstruct clause spec (catches t) (caught '()))
;; ORIGIN: the function that signals it. RESTARTS: alist of the restarts set up
;; between there and here -> how many arguments each needs. Some way here goes
;; through each of them; not every way need do.
(defstruct signalled name seriousp origin (restarts '()))
(defstruct restart-frame restarts)      ; in *FRAMES*, for a RESTART-CASE

(defun merge-signalled (new list)
  "LIST with the condition NEW in it. Second value: is that any different?"
  (let ((old (find (signalled-name new) list :key #'signalled-name)))
    (cond ((null old) (values (cons new list) t))
          ((subsetp (signalled-restarts new) (signalled-restarts old) :key #'car) (values list nil))
          (t (let ((both (copy-signalled old)))
               (setf (signalled-restarts both)
                     (union (signalled-restarts old) (signalled-restarts new) :key #'car))
               (values (substitute both old list) t))))))

(defun merge-all-signalled (new list)
  (dolist (c new list) (setf list (merge-signalled c list))))

(defvar *seen-signals* (make-hash-table :test 'equal)
  "Function name -> alist of (method key . SIGNALLEDs), from the last check of
the buffer that defines it. This is what makes calls between files work.")
(defvar *unknown-callees* '() "What the last check called and knows nothing about.")
(defun forget-signals () (clrhash *seen-signals*) t)

(defvar *deferring-functions* '("MAKE-THREAD")
  "Names, in any package, of functions that call their function argument
later or elsewhere, so the handlers around the call don't cover it.")

(defun literal-arg (args key default)
  "The constant value of keyword KEY in ARGS, DEFAULT, or :UNKNOWN."
  (let ((tail (loop for tail on args by #'cddr when (eq (car tail) key) return tail)))
    (cond ((null tail) default)
          ((constantp (second tail)) (ignore-errors (eval (second tail))))
          (t :unknown))))

(defun eof-signals (position &rest more)
  "END-OF-FILE unless the argument at POSITION, EOF-ERROR-P, is a literal NIL."
  (lambda (args)
    (append (unless (and (nthcdr position args) (null (nth position args))) '("END-OF-FILE"))
            more)))

(defvar *known-signals*
  (list
   (cons "OPEN" (lambda (args)
                  (unless (and (null (literal-arg (cdr args) :if-does-not-exist :error))
                               (eq (literal-arg (cdr args) :direction :input) :input))
                    '("FILE-ERROR"))))
   (cons "READ-LINE" (eof-signals 1)) (cons "READ-CHAR" (eof-signals 1))
   (cons "READ-BYTE" (eof-signals 1)) (cons "PEEK-CHAR" (eof-signals 2))
   (cons "READ" (eof-signals 1 "READER-ERROR"))
   (cons "READ-FROM-STRING" (eof-signals 1 "READER-ERROR"))
   (cons "PARSE-INTEGER" (lambda (args)
                           (when (null (literal-arg (cdr args) :junk-allowed nil)) '("PARSE-ERROR"))))
   '("LOAD" "FILE-ERROR") '("DELETE-FILE" "FILE-ERROR") '("RENAME-FILE" "FILE-ERROR")
   '("TRUENAME" "FILE-ERROR") '("FILE-WRITE-DATE" "FILE-ERROR") '("FILE-AUTHOR" "FILE-ERROR")
   '("DIRECTORY" "FILE-ERROR") '("ENSURE-DIRECTORIES-EXIST" "FILE-ERROR")
   ;; usocket looks the class up in a table, by the error it got.
   '("USOCKET:HANDLE-CONDITION" "USOCKET:SOCKET-ERROR" "USOCKET:NS-ERROR")
   '("SB-BSD-SOCKETS:SOCKET-CONNECT" "SB-BSD-SOCKETS:SOCKET-ERROR")
   (cons "UIOP/RUN-PROGRAM:RUN-PROGRAM"
         (lambda (args)
           (unless (eq (literal-arg (cdr args) :ignore-error-status nil) t)
             '("UIOP/RUN-PROGRAM:SUBPROCESS-ERROR")))))
  "What functions without source here signal: (NAME CONDITION...), or
(NAME . FUNCTION) where FUNCTION gets the call's argument forms and returns
the conditions. Names are strings, \"PACKAGE:NAME\", or just the name for CL,
so an entry for a library that isn't loaded does no harm.")

(defun known-symbol (string)
  (let* ((colon (position #\: string))
         (package (find-package (if colon (subseq string 0 colon) "COMMON-LISP"))))
    (and package (find-symbol (if colon (subseq string (1+ colon)) string) package))))

(defun known-signals (name args)
  (when (symbolp name)
    (loop for (known . what) in *known-signals*
          when (eq (known-symbol known) name)
            return (loop for c in (if (functionp what) (funcall what args) what)
                         for sym = (known-symbol c)
                         when sym collect (make-signalled :name sym :seriousp t :origin name)))))

(defun condition-subtype-p (name spec)
  "Is the condition NAME surely a SPEC? The buffer's DEFINE-CONDITIONs win
over the image's."
  (cond ((and (consp spec) (eq (car spec) 'or)) (some (lambda (s) (condition-subtype-p name s)) (cdr spec)))
        ((and (consp spec) (eq (car spec) 'and)) (every (lambda (s) (condition-subtype-p name s)) (cdr spec)))
        ((or (eq name spec) (member spec '(t condition))) t)
        (t (multiple-value-bind (parents here)
               (if *buffer-conditions* (gethash name *buffer-conditions*) (values nil nil))
             (if here
                 (some (lambda (p) (condition-subtype-p p spec)) parents)
                 (let ((a (safe-ct name)) (b (safe-ct spec)))
                   (and a b (subtype-p a b))))))))

(defun note-event (kind what)
  (when (and *recording* *node*)
    (push (make-event :kind kind :what what :form *context* :frames *frames*)
          (node-events *node*))))

(defmacro with-node ((name key form) &body body)
  "Record BODY's events as those of the function NAME. KEY tells methods apart."
  `(let* ((*node* (and *recording* (make-node :name ,name :key ,key :form ,form :package *package*)))
          (*frames* '()) (*local-nodes* '()) (*condition-vars* '()))
     (when *node* (push *node* *nodes*))
     ,@body))

(defun function-form-p (form)
  (and (consp form) (member (car form) '(lambda function))))

(defun deferring-p (name)
  (and (symbolp name) (member (symbol-name name) *deferring-functions* :test #'string=)))

(defun note-function-argument (arg)
  "#'NAME given to a function: taken to be called there."
  (when (and (consp arg) (eq (car arg) 'function) (not (function-form-p (second arg))))
    (note-call (second arg) '())))

(defun possible-conditions (form)
  "The condition names FORM, the first argument of ERROR, can evaluate to, as
in (error (case errno (1 'refused) (t 'os-error))). Second value: is that all
of them?"
  (flet ((all (forms)
           (let ((names '()) (known t))
             (dolist (f forms (values names known))
               (multiple-value-bind (more ok) (possible-conditions f)
                 (setf names (union names more) known (and known ok)))))))
    (cond ((null form) (values '() t))
          ((atom form) (values '() nil))
          (t (case (car form)
               ((quote) (if (symbolp (second form)) (values (list (second form)) t) (values '() nil)))
               ((make-condition) (possible-conditions (second form)))
               ((if) (all (cddr form)))
               ((or) (all (cdr form)))
               ;; A table of conditions with a default: the default is their
               ;; common parent, or the author would not fall back on it.
               ((gethash) (if (cdddr form) (possible-conditions (fourth form)) (values '() nil)))
               ((cond) (all (mapcar (lambda (c) (car (last c))) (cdr form))))
               ((case ecase ccase typecase etypecase ctypecase)
                (all (mapcar (lambda (c) (car (last (cdr c)))) (cddr form))))
               ((progn let let* and when unless the) (all (last form)))
               (t (values '() nil)))))))

(defun note-call (name args)
  "Record what the call of NAME with the forms ARGS can signal."
  (when (and *recording* *node*)
    (cond
      ((assoc name *local-nodes* :test #'equal)
       (note-event :local (cdr (assoc name *local-nodes* :test #'equal))))
      ((member name '(error cerror signal))
       (let* ((datum (if (eq name 'cerror) (second args) (first args)))
              (clause (and (symbolp datum) (cdr (assoc datum *condition-vars*))))
              (seriousp (not (eq name 'signal))))
         (flet ((note (condition)
                  (note-event :condition (make-signalled :name condition :seriousp seriousp
                                                         :origin (node-name *node*)
                                                         :restarts (and (eq name 'cerror)
                                                                        '((continue . 0)))))))
           (cond (clause (note-event :rethrow clause))
                 ((stringp datum) (note (if seriousp 'simple-error 'simple-condition)))
                 (t (multiple-value-bind (names all) (possible-conditions datum)
                      (mapc #'note names)
                      ;; some other condition, decided at run time
                      (unless (and all names) (note (if seriousp 'error 'condition)))))))))
      (t (note-event :call (cons name args))
         (when (member name '(funcall apply)) (note-named-call args))))))

(defun note-named-call (args)
  "FUNCALL or APPLY with the forms ARGS: note the call of a function given as
a quoted name, or by strings through UIOP:SYMBOL-CALL."
  (flet ((quoted (form)
           (if (and (consp form) (eq (car form) 'quote)) (second form) (and (atom form) form))))
    (let ((f (first args)))
      (when (and (consp f) (eq (car f) 'quote) (symbolp (second f)) (second f))
        (note-call (second f) (rest args)))
      (when (and (consp f) (member (car f) '(quote function))
                 (symbolp (second f)) (string= (symbol-name (second f)) "SYMBOL-CALL"))
        (note-symbol-call (quoted (second args)) (quoted (third args)))))))

(defun note-symbol-call (package name)
  (let* ((package (and package (typep package '(or symbol string)) (find-package package)))
         (symbol (and package name (typep name '(or symbol string)) (find-symbol (string name) package))))
    (when symbol (note-call symbol '()))))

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

;;; Solving

(defun run-frames (conds frames)
  "The CONDS that get past FRAMES, with the restarts they pick up on the way.
Second value: did a clause catch a new one?"
  (let ((changed nil))
    (flet ((run (c)
             (dolist (frame frames c)
               (if (restart-frame-p frame)
                   (setf c (copy-signalled c)
                         (signalled-restarts c) (union (signalled-restarts c) (restart-frame-restarts frame)
                                                       :key #'car))
                   (let ((clause (find-if (lambda (cl)
                                            (condition-subtype-p (signalled-name c) (clause-spec cl)))
                                          frame)))
                     (when clause
                       (unless (find (signalled-name c) (clause-caught clause) :key #'signalled-name)
                         (setf changed t)
                         ;; Signalled again, its old restarts are gone.
                         (let ((c (copy-signalled c)))
                           (setf (signalled-restarts c) '())
                           (push c (clause-caught clause))))
                       (when (clause-catches clause) (return nil))))))))
      (values (remove nil (mapcar #'run conds)) changed))))

(defvar *guess-rethrown* t
  "Take a handler variable nothing known reaches to be its clause's type?")

(defun event-conditions (event defined)
  "What EVENT signals, before any handler. DEFINED: name -> nodes."
  (let ((what (event-what event)))
    (ecase (event-kind event)
      (:condition (list what))
      (:local (node-out what))
      (:rethrow
       (or (clause-caught what)
           ;; Nothing known reaches the clause: all we have is its type.
           (and *guess-rethrown*
                (symbolp (clause-spec what)) (not (eq (clause-spec what) t))
                (list (make-signalled :name (clause-spec what) :seriousp t)))))
      (:call
       (destructuring-bind (name . args) what
         (or (known-signals name args)
             (multiple-value-bind (nodes here) (gethash name defined)
               (if here
                   (loop for n in nodes append (node-out n))
                   (loop for (nil . conds) in (gethash name *seen-signals*) append conds)))))))))

(defun solve-signals (nodes &key summarize)
  "Fill in NODE-OUT of all NODES. Everything only grows, so this ends.
With SUMMARIZE, later checks see only the SUMMARIZE-SIGNALS of each function."
  (let ((defined (make-hash-table :test 'equal)))
    (dolist (n nodes)
      (unless (eq (node-key n) :local) (push n (gethash (node-name n) defined))))
    ;; Guess what a handler signals again only once it's settled what it can get.
    (dolist (*guess-rethrown* '(nil t))
      (loop for again = nil
            do (dolist (n nodes)
                 (dolist (e (reverse (node-events n)))
                   (multiple-value-bind (conds changed)
                       (run-frames (event-conditions e defined) (event-frames e))
                     (when changed (setf again t))
                     (dolist (c conds)
                       (multiple-value-bind (out new) (merge-signalled c (node-out n))
                         (when new (setf again t (node-out n) out)))))))
            while again))
    ;; What the image keeps for other buffers. A name only this check knows
    ;; is in a package about to be deleted, so leave those out.
    (flet ((durable-p (name)
             (let* ((s (if (consp name) (second name) name)) (p (and (symbolp s) (symbol-package s))))
               (and p (not (search "SLYNK-FLYMAKE-SCRATCH-" (package-name p)))))))
      (maphash (lambda (name ns)
                 (when (durable-p name)
                   (dolist (n ns)
                     (let ((entry (assoc (node-key n) (gethash name *seen-signals*) :test #'equal))
                           (conds (loop for c in (node-out n)
                                        when (durable-p (signalled-name c))
                                          collect (let ((c (copy-signalled c)))
                                                    (unless (durable-p (signalled-origin c))
                                                      (setf (signalled-origin c) nil))
                                                    (setf (signalled-restarts c)
                                                          (remove-if-not #'durable-p (signalled-restarts c)
                                                                         :key #'car))
                                                    c))))
                       (when summarize
                         (setf conds
                               (loop for s in (summarize-signals (mapcar #'signalled-name conds))
                                     for from = (or (find s conds :key #'signalled-name)
                                                    (find s conds :key (lambda (c) (summary-condition
                                                                                    (signalled-name c)))))
                                     collect (make-signalled :name s :seriousp (signalled-seriousp from)
                                                             :origin (signalled-origin from)
                                                             :restarts
                                                             (let ((all '()))
                                                               (dolist (c conds all)
                                                                 (when (or (eq s (summary-condition (signalled-name c)))
                                                                           (and (not (eq s 'error))
                                                                                (condition-subtype-p (signalled-name c) s)))
                                                                   (setf all (union all (signalled-restarts c)
                                                                                    :key #'car)))))))))
                       (if entry
                           (setf (cdr entry) conds)
                           (push (cons (node-key n) conds) (gethash name *seen-signals*)))))))
               defined))
    defined))

(defun specific-first (conds)
  "CONDS with no condition after one of its supertypes, as HANDLER-CASE clauses must be."
  (let ((left (sort (copy-list conds) #'string< :key (lambda (c) (symbol-name (signalled-name c)))))
        (out '()))
    (loop while left
          do (let ((next (or (find-if (lambda (c)
                                        (notany (lambda (d)
                                                  (and (not (eq c d))
                                                       (condition-subtype-p (signalled-name d) (signalled-name c))))
                                                left))
                                      left)
                             (first left))))
               (push next out)
               (setf left (remove next left))))
    (nreverse out)))

(defun name-string (name)
  (let ((*print-case* :downcase) (*print-pretty* nil)) (prin1-to-string name)))

(defun likely-first (conds node)
  "CONDS for showing to a person: those of the libraries NODE itself calls
before those from deeper down, and plain ERROR last."
  (let ((called (remove-duplicates
                 (loop for e in (node-events node)
                       for name = (and (eq (event-kind e) :call) (car (event-what e)))
                       ;; Nearly everything calls something in CL.
                       when (and name (symbolp name) (not (eq (symbol-package name) (find-package :cl))))
                         collect (library-name name))
                 :test #'string=)))
    (stable-sort (copy-list conds) #'<
                 :key (lambda (c)
                        (let ((name (signalled-name c)))
                          (cond ((eq name 'error) 2)
                                ((or (member (library-name name) called :test #'string=)
                                     (equal (library-name name) "this buffer"))
                                 0)
                                (t 1)))))))

(defun name-some (strings limit)
  "STRINGS with commas between, those after the first LIMIT as a count."
  (format nil "~{~a~^, ~}~@[ +~d~]" (subseq strings 0 (min limit (length strings)))
          (and (> (length strings) limit) (- (length strings) limit))))

(defun signal-reports (nodes defined range-fn text boundaries)
  "Returns (values sites hints). A site is (start end KIND conditions message ranks
restarts),
one per form that lets conditions out of its function, KIND being :BOUNDARY
for an error in a function named in BOUNDARIES, else :CALL. RANKS go with the
conditions: a condition ranks before its supertypes, in the whole buffer. So do
RESTARTS: for each condition, a list of (restart arguments-needed)."
  (let ((sites (make-hash-table :test 'equal)) (out '()) (hints '()))
    (dolist (n nodes)
      (let ((*package* (node-package n)))
        (dolist (e (node-events n))
          (let* ((conds (run-frames (event-conditions e defined) (event-frames e)))
                 (range (and conds (event-form e)
                             (ignore-errors (form-range (event-form e) nil range-fn text)))))
            (when range
              (let ((site (or (gethash range sites)
                              (setf (gethash range sites) (list n '())))))
                (when (eq (event-kind e) :call)
                  ;; "(from read)" says nothing at a call of READ
                  (setf conds (mapcar (lambda (c)
                                        (let ((c (copy-signalled c)))
                                          (when (equal (signalled-origin c) (car (event-what e)))
                                            (setf (signalled-origin c) nil))
                                          c))
                                      conds)))
                (setf (second site)
                      (merge-all-signalled conds (second site)))))))
        (when (and (node-out n) (not (eq (node-key n) :local)) (consp (node-form n)))
          (let* ((form (node-form n))
                 (range (funcall range-fn form))
                 (ll (find-if #'listp (cddr form)))
                 (llr (and (consp ll) (funcall range-fn ll)))
                 (pos (cond (llr (cdr llr))
                            (range (let ((p (search "()" text :start2 (car range) :end2 (cdr range))))
                                     (and p (+ p 2)))))))
            (when (and pos (member (car form) '(defun defmethod)))
              (push (list pos :signals
                          (name-some (mapcar (lambda (c) (name-string (signalled-name c)))
                                             (likely-first (specific-first (node-out n)) n))
                                     ;; The line has other hints to hold too.
                                     1))
                    hints))))))
    (let ((order (mapcar #'signalled-name
                         (specific-first
                          (remove-duplicates (loop for site being the hash-values of sites
                                                   append (second site))
                                             :key #'signalled-name)))))
     (maphash
     (lambda (range site)
       (destructuring-bind (n conds) site
         (let* ((*package* (node-package n))
                (conds (specific-first conds))
                (serious (remove-if-not #'signalled-seriousp conds))
                (name (node-name n))
                (boundary (and serious (not (eq (node-key n) :local))
                               (member (if (consp name) (second name) name) boundaries :test #'string-equal))))
           (flet ((describe-them (cs)
                    (name-some
                            (mapcar (lambda (c)
                                      (let ((from (signalled-origin c)))
                                        (format nil "~a~@[ (from ~a)~]" (name-string (signalled-name c))
                                                (and from (not (equal from name)) (name-string from)))))
                                    (likely-first cs n))
                            4)))
             (push (list (car range) (cdr range) (if boundary :boundary :call)
                         (mapcar (lambda (c) (name-string (signalled-name c))) conds)
                         (if boundary
                             (format nil "~a doesn't handle ~a" (name-string name) (describe-them serious))
                             (format nil "can signal ~a" (describe-them conds)))
                         (mapcar (lambda (c) (position (signalled-name c) order)) conds)
                         (mapcar (lambda (c)
                                   (loop for (restart . n) in (signalled-restarts c)
                                         collect (list (name-string restart) n)))
                                 conds))
                   out)))))
     sites))
    (values (sort out #'< :key #'first) hints)))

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
    ((tagbody) (let ((*exit-env* nil))
                 ;; It may go round again after any SETQ in it.
                 (forget-narrowing (mutated-vars-1 (cdr form)) env)
                 (dolist (f (cdr form)) (when (consp f) (walk f env))))
     (one-value +null+))
    ((go) +nil+)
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
           ((and (special-operator-p op) (not (eq (symbol-package op) (find-package :cl))))
            ;; other implementation-only special forms (TRULY-THE, ...)
            (not-followed "~a is an SBCL special form the checker doesn't know" op))
           ((special-operator-p op)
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
      (setf *unknown-callees*
            (remove-duplicates
             (loop for n in *nodes*
                   append (loop for e in (node-events n)
                                for name = (and (eq (event-kind e) :call) (car (event-what e)))
                                when (and name (symbolp name) (fboundp* name)
                                          (not (macro-function name)) (not (special-operator-p name))
                                          (not (nth-value 1 (gethash name *seen-signals*)))
                                          (null (known-signals name '())))
                                  collect name))))
      ;; A bug here must not cost you the type checker's answers.
      (noting-problems
       (multiple-value-bind (found signal-hints)
           (signal-reports *nodes* (solve-signals *nodes*) range-fn text boundaries)
         (setf sites found)
         (when collect (setf hints (append hints signal-hints))))))
    (values (nreverse out) hints sites (problem-list))))

;;; Libraries. A loaded library's macros, packages and types are all in the
;;; image, so its source files are enough: nothing is compiled or loaded again.

(defun note-conditions (form)
  "Remember where FORM's DEFINE-CONDITIONs are in the hierarchy."
  (when (consp form)
    (case (car form)
      (define-condition (setf (gethash (second form) *buffer-conditions*)
                              (or (third form) '(condition))))
      ((progn eval-when) (mapc #'note-conditions (cdr form))))))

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

(defun unknown-callees ()
  "Functions of other packages that this check found called, about which
nothing is known. For slynk-flymake, inside CHECK-TOPLEVELS's caller."
  *unknown-callees*)

(defun signals-of (name)
  "What the function NAME is known to signal: a list of condition names."
  (remove-duplicates
   (mapcar #'signalled-name
           (or (known-signals name '())
               (loop for (nil . conds) in (gethash name *seen-signals*) append conds)))))

(defun summary-condition (name)
  "What a caller would handle for the condition NAME out of a library: its
most general ancestor that its library exports, and ERROR for one that is
internal or says only that something went wrong."
  (flet ((public-p (s)
           (eq (nth-value 1 (find-symbol (symbol-name s) (symbol-package s))) :external)))
    (let* ((class (find-class name nil)) (home (symbol-package name)) (cl (find-package :cl)))
      (cond ((or (null class) (null home)) name)
            ((eq home cl)
             (if (member name '(simple-error type-error simple-type-error program-error
                                control-error cell-error unbound-variable undefined-function
                                unbound-slot))
                 'error
                 name))
            (t (sb-mop:finalize-inheritance class)
               (let ((ancestors (remove-if-not
                                 (lambda (s) (and (eq (symbol-package s) home) (public-p s)
                                                  (subtypep s 'serious-condition)))
                                 (mapcar #'class-name (sb-mop:class-precedence-list class)))))
                 (cond (ancestors
                        (find-if (lambda (a) (every (lambda (b) (subtypep b a)) ancestors)) ancestors
                                 :from-end t))
                       ((subtypep name 'error) 'error)
                       (t name))))))))

;;; The hierarchy, for choosing what to handle

(defun symbol-named (string package)
  "The existing symbol that STRING, \"name\", \"pkg:name\" or \"pkg::name\",
names in PACKAGE, or NIL. Nothing is interned."
  (let* ((colon (position #\: string))
         (home (if colon (find-package (string-upcase (subseq string 0 colon))) package)))
    (and home (values (find-symbol (string-upcase (string-left-trim ":" (subseq string (or colon 0))))
                                   home)))))

(defun library-name (symbol)
  "A heading for the library SYMBOL is from: \"dexador\" for DEXADOR.ERROR."
  (let ((package (and symbol (symbol-package symbol))))
    (cond ((null package) "this buffer")
          ((eq package (find-package :cl)) "Common Lisp")
          (t (let ((name (string-downcase (package-name package))))
               (subseq name 0 (position-if (lambda (c) (find c "./")) name)))))))

(defun condition-children (name)
  "The conditions directly below NAME, leaving out internal ones but not what
is below those."
  (let ((class (find-class name nil)))
    (when class
      (sort (remove-duplicates
             (loop for sub in (sb-mop:class-direct-subclasses class)
                   for s = (class-name sub)
                   when (and s (symbol-package s))
                     append (if (eq :external (nth-value 1 (find-symbol (symbol-name s) (symbol-package s))))
                                (list s)
                                (condition-children s))))
            #'string<))))

(defun condition-tree (names package operators)
  "What there is to choose from when code can signal NAMES, strings as
printed in PACKAGE: each and the conditions below it, as a list of
(name depth lastp library parent documentation specificity), every parent
followed by its children, by library. The library of the functions named by
OPERATORS, what the code calls, comes first and CL last. Of any two related
conditions the more specific has the greater SPECIFICITY."
  (let* ((*package* package) (called (mapcar (lambda (o) (library-name (symbol-named o package)))
                                             operators))
         (packages (remove nil (mapcar (lambda (o) (let ((s (symbol-named o package)))
                                                     (and s (symbol-package s))))
                                       operators)))
         (rows '()) (seen '())
         (roots (loop for string in names for i from 0
                      for symbol = (symbol-named string package)
                      for class = (and symbol (find-class symbol nil))
                      collect (list string (and class symbol) i))))
    (labels ((doc (class)
               (let ((d (and class (ignore-errors (documentation class t)))))
                 (and d (string-trim " " (subseq d 0 (position #\Newline d))))))
             (row (string symbol depth lastp library parent specificity)
               (push (list string depth lastp library parent
                           (doc (and symbol (find-class symbol))) specificity)
                     rows))
             (short (symbol)
               ;; As the library called exports it: DEXADOR:HTTP-REQUEST-FAILED
               ;; rather than DEXADOR.ERROR:HTTP-REQUEST-FAILED.
               (let ((p (find-if (lambda (p)
                                   (multiple-value-bind (s status) (find-symbol (symbol-name symbol) p)
                                     (and (eq s symbol) (eq status :external))))
                                 packages)))
                 (if (and p (not (eq symbol (find-symbol (symbol-name symbol) package))))
                     (string-downcase (format nil "~a:~a" (package-name p) (symbol-name symbol)))
                     (name-string symbol))))
             (specificity (symbol)
               (let ((class (find-class symbol)))
                 (sb-mop:finalize-inheritance class)
                 (length (sb-mop:class-precedence-list class))))
             (add (symbol depth lastp library parent)
               (unless (member symbol seen)
                 (push symbol seen)
                 (row (short symbol) symbol depth lastp library parent (specificity symbol))
                 ;; Every library's conditions are below CL's.
                 (unless (eq (symbol-package symbol) (find-package :cl))
                   (loop for (child . more) on (remove-if (lambda (c) (member c seen))
                                                          (condition-children symbol))
                         do (add child (1+ depth) (null more) library (short symbol))))))
             (place (root)
               (let ((library (library-name (second root))))
                 (cond ((equal library "this buffer") 0)
                       ((member library called :test #'string=) 1)
                       ((eq (second root) 'error) 4)
                       ((equal library "Common Lisp") 3)
                       (t 2)))))
      ;; A root below another root belongs in that one's tree.
      (setf roots (remove-if (lambda (r)
                               (and (second r)
                                    (some (lambda (o)
                                            (and (second o) (not (eq (second o) (second r)))
                                                 (not (eq (symbol-package (second o)) (find-package :cl)))
                                                 (subtypep (second r) (second o))))
                                          roots)))
                             roots)
            roots (stable-sort (sort roots #'string<
                                     :key (lambda (r) (concatenate 'string (library-name (second r)) " "
                                                                   (first r))))
                               #'< :key #'place))
      (dolist (r roots)
        (destructuring-bind (string symbol i) r
          (if symbol
              (add symbol 0 t (library-name symbol) nil)
              ;; Only the buffer defines it so far. NAMES come most specific
              ;; first, and nothing in the image can be below it.
              (row string nil 0 t "this buffer" nil (- 10000 i))))))
    (nreverse rows)))

(defun summarize-signals (names)
  "NAMES as SUMMARY-CONDITIONs, without any that another of them covers, but
for ERROR and SERIOUS-CONDITION, which would cover everything."
  (let ((all (remove-duplicates (remove nil (mapcar #'summary-condition names)))))
    (remove-if (lambda (n)
                 (some (lambda (m) (and (not (eq m n)) (not (member m '(error serious-condition condition)))
                                        (ignore-errors (subtypep n m))))
                       all))
               all)))

(defun hint-entry (h range-fn text)
  (destructuring-bind (kind form &rest data) h
    (let ((r (and (consp form) (funcall range-fn form)))
          (*print-case* :downcase))
      (ecase kind
        ;; (START END :type LABEL [REASON]): REASON says why a type is unknown
        (:type (when r (list* (car r) (cdr r) :type (hint-type (first data))
                              (let ((why (and (unknown-p (first data)) (dyn-reason (first data)))))
                                (and why (list why))))))
        ;; after the variable's name in (VAR INIT), or as number N of (VAR VAR ...)
        (:bind (when r
                 (destructuring-bind (var label &optional n) data
                   (let ((pos (first-token-end text (car r) (cdr r) (or n 0))))
                     ;; #+, #| and such in the list throw the counting off.
                     (when (and pos
                                (or (null n)
                                    (let ((from (- pos (length (symbol-name var)))))
                                      (and (> from (car r))
                                           (string-equal (symbol-name var) text :start2 from :end2 pos)))))
                       (list pos :bind label))))))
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
        ;; and its argument types and result apart, for a shorter line
        (:signature (when r (list* (car r) :signature data)))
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
