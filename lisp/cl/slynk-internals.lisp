;;;; slynk-internals.lisp: all that slynk-types and slynk-flymake need from inside SBCL.
;;;;
;;;; SBCL's internal packages (sb-kernel, sb-int, sb-impl, sb-c) may change with
;;;; any release, so the two of them go through here and never name one of those
;;;; themselves; a test sees to that.  When a new SBCL breaks something, this is
;;;; the file to fix, and the `sly-flymake-test-sbcl-internals' test, which calls
;;;; every function here, says which part.
;;;;
;;;; (Not called slynk-sbcl: SLY's own SBCL backend has that name.)
;;;;
;;;; What SBCL documents and supports (sb-mop, sb-introspect, sb-cltl2, sb-ext,
;;;; sb-thread) is used here where it gives the same answers as the internals,
;;;; and directly in the other files.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-cltl2)
  (require :sb-introspect))

(defpackage #:slynk-internals
  (:use #:cl)
  (:export
   ;; types
   #:type-object #:+any+ #:+nothing+ #:ct #:safe-ct #:type-known-p #:unparse-type
   #:type-or #:type-and #:type-not #:type-equal-p #:subtype-p #:types-overlap-p
   #:union-members #:whole-streams #:type-of-value #:+extended-sequence+
   ;; types of several values, and of functions
   #:parse-values-type #:first-value-type #:values-type-parts
   #:function-type-p #:function-type-parts #:function-type-result
   ;; what the image knows
   #:function-type #:declared-function-type #:global-function-type
   #:structure-p #:structure-slots #:structure-predicate-p #:structure-reader
   #:variable-kind #:declared-variable-type
   ;; reading, macros and the compiler
   #:comma-p #:comma-kind #:comma-expr #:feature-expression-true-p
   #:add-macros #:expand-all-macros
   #:local-variable-types #:compiler-error #:compiler-position
   #:message-without-references #:call-keeping-assumed-types #:function-codes #:method-codes #:code-serial #:code-uses #:code-fingerprint
   #:wrap-function))

(in-package #:slynk-internals)

;;; ------------------------------------------------------------------
;;; Types.  SBCL parses a type specifier into an object, on which union,
;;; intersection and the rest are exact and fast.  No public equivalent:
;;; SUBTYPEP takes specifiers, and has no way to intersect two.

(deftype type-object () 'sb-kernel:ctype)

(defun ct (spec)
  "The type that SPEC specifies.  Signals an error if it can't be one."
  (sb-kernel:specifier-type spec))

;; There is one object for each of these, so EQ finds them.
(defvar +any+ (ct t) "The type T.")
(defvar +nothing+ (ct nil) "The type NIL, of what never returns.")

(defun type-known-p (ty)
  "Is all of TY defined?  Not so for an undefined DEFTYPE, say."
  (not (sb-kernel:contains-unknown-type-p ty)))

(defun safe-ct (spec)
  "SPEC as a type, or NIL when it is not a known type (an undefined
DEFTYPE, a class the image doesn't have yet)."
  (let ((ty (ignore-errors (ct spec))))
    (and ty (type-known-p ty) ty)))

(defun unparse-type (ty) (sb-kernel:type-specifier ty))

(defun type-or (a b) (sb-kernel:type-union a b))
(defun type-and (a b) (sb-kernel:type-intersection a b))
(defun type-not (a) (sb-kernel:type-negation a))
(defun type-equal-p (a b) (values (sb-kernel:type= a b)))

(defun subtype-p (a b)
  "Is A surely a subtype of B?"
  (values (sb-kernel:csubtypep a b)))

(defun types-overlap-p (a b)
  "Can a value be both A and B?  True also when SBCL can't tell."
  (values (sb-kernel:types-equal-or-intersect a b)))

(defun union-members (ty)
  "The types that TY is a union of, or NIL when it isn't one."
  (and (typep ty 'sb-kernel:union-type) (sb-kernel:union-type-types ty)))

(defun whole-streams (ty)
  "TY, but with every STREAM in it if it has both of SBCL's kinds of stream.
There are no others, but SBCL can't tell."
  (if (subtype-p (ct '(or sb-gray:fundamental-stream sb-kernel:ansi-stream)) ty)
      (type-or ty (ct 'stream))
      ty))

(defun type-of-value (x) (sb-kernel:ctype-of x))

(defvar +extended-sequence+ 'sb-kernel:extended-sequence
  "A member of the union SBCL shows for SEQUENCE.")

;;; Several values

(defun parse-values-type (spec)
  "The type that SPEC specifies, which can be a (VALUES ...) one, or NIL."
  (ignore-errors (sb-kernel:values-specifier-type spec)))

(defun first-value-type (vt) (sb-kernel:single-value-type vt))

(defun values-type-parts (vt)
  "Returns :SINGLE for the type of one value, :UNKNOWN for that of any number of
any values, else (values :VALUES REQUIRED OPTIONAL REST), REST being NIL when
there are no more."
  (cond ((eq vt sb-kernel:*wild-type*) :unknown)
        ((sb-kernel:values-type-p vt)
         (values :values (sb-kernel:values-type-required vt) (sb-kernel:values-type-optional vt)
                 (sb-kernel:values-type-rest vt)))
        (t :single)))

;;; Functions

(defun function-type-p (ty)
  "Is TY the type of a function, saying what it takes and returns?"
  (sb-kernel:fun-type-p ty))

(defun function-type-result (ft)
  "What a function of type FT returns, as from PARSE-VALUES-TYPE."
  (sb-kernel:fun-type-returns ft))

(defun function-type-parts (ft)
  "FT's arguments: (:REQUIRED types :OPTIONAL types :REST type-or-nil :KEYP bool
:KEYS ((keyword . type) ...) :ALLOW-OTHER-KEYS bool), or NIL when it doesn't say."
  (unless (sb-kernel:fun-type-wild-args ft)
    (list :required (sb-kernel:fun-type-required ft)
          :optional (sb-kernel:fun-type-optional ft)
          :rest (sb-kernel:fun-type-rest ft)
          :keyp (sb-kernel:fun-type-keyp ft)
          :keys (mapcar (lambda (k) (cons (sb-kernel:key-info-name k) (sb-kernel:key-info-type k)))
                        (sb-kernel:fun-type-keywords ft))
          :allow-other-keys (sb-kernel:fun-type-allowp ft))))

;;; ------------------------------------------------------------------
;;; What the image knows

(defun function-type (name)
  "The declared or derived type of the function NAME, or NIL when there is none
or it names a type that isn't defined."
  (let ((ft (sb-int:info :function :type name)))
    (and (function-type-p ft) (type-known-p ft) ft)))

(defun declared-function-type (name)
  "As FUNCTION-TYPE, but only when somebody declared it.  sb-cltl2 has no way to
tell: it gives an FTYPE for functions with a derived one too."
  (and (eq (sb-int:info :function :where-from name) :declared)
       (function-type name)))

(defun global-function-type (name)
  "The best type SBCL has for calls of NAME, or NIL."
  (let ((ft (ignore-errors (sb-int:global-ftype name))))
    (and (function-type-p ft) ft)))

(defun structure-p (name)
  "Does NAME name a structure class?  Not so for a (:TYPE LIST) DEFSTRUCT."
  (typep (find-class name nil) 'structure-class))

(defun structure-slots (name)
  "The names of the structure's own slots, without those it includes."
  (mapcar #'sb-mop:slot-definition-name (sb-mop:class-direct-slots (find-class name))))

(defun structure-predicate-p (function name)
  "Is FUNCTION the predicate that the DEFSTRUCT of NAME made?"
  (let ((dd (ignore-errors (sb-kernel:find-defstruct-description name nil))))
    (and dd (eq (sb-kernel:dd-predicate-name dd) function))))

(defun structure-reader (name)
  "If NAME reads a structure's slot, returns the structure's name, the slot's type
as a specifier, and T.  The derived type of a reader takes a T."
  (let ((st (and (symbolp name) (sb-int:info :function :source-transform name))))
    (when (and (consp st) (typep (car st) 'sb-kernel:defstruct-description)
               (typep (cdr st) 'sb-kernel:defstruct-slot-description))
      (values (sb-kernel:dd-name (car st)) (sb-kernel:dsd-type (cdr st)) t))))

(defun variable-kind (name)
  ":SPECIAL, :CONSTANT, :GLOBAL, :SYMBOL-MACRO or NIL."
  (values (sb-cltl2:variable-information name)))

(defun declared-variable-type (name)
  "The type that a DECLAIM gives the variable NAME, or NIL.  Check TYPE-KNOWN-P.
Not from sb-cltl2, which leaves out a type of T: declared T isn't undeclared."
  (and (eq (sb-int:info :variable :where-from name) :declared)
       (sb-int:info :variable :type name)))

;;; ------------------------------------------------------------------
;;; Reading and macros

;; A backquote's commas are objects that hold a form.
(defun comma-p (x) (sb-int:comma-p x))
(defun comma-kind (x) (sb-int:comma-kind x))
(defun comma-expr (x) (sb-int:comma-expr x))

(defun feature-expression-true-p (expression)
  "Is EXPRESSION, from after #+, true here?
FEATUREP warns \"~S is no longer present in *FEATURES*\" for SBCL's internal
features (#+system-tlabs in SBCL's own sources, read for sync status).  Absent
is the right answer; don't print it per read."
  (handler-bind ((warning #'muffle-warning))
    (and (sb-int:featurep expression) t)))

(defun add-macros (definitions env)
  "ENV with the macros DEFINITIONS, as in MACROLET."
  (sb-cltl2:augment-environment
   env :macro (loop for (name ll . body) in definitions
                    collect (list name (sb-cltl2:enclose (sb-cltl2:parse-macro name ll body env) env)))))

(defun expand-all-macros (form env) (sb-cltl2:macroexpand-all form env))

;;; ------------------------------------------------------------------
;;; The compiler

(defun local-variable-types (env)
  "The local variables in the lexical environment ENV, a macro's: a list of
(name . type specifier), innermost first."
  (let ((vars '()))
    (when env
      (dolist (entry (sb-c::lexenv-vars env))
        (let ((name (car entry)) (thing (cdr entry)))
          (when (and (symbolp name) (symbol-package name)
                     (typep thing 'sb-c::lambda-var)
                     (not (assoc name vars)))
            (push (cons name (or (ignore-errors (unparse-type (sb-c::leaf-type thing))) t))
                  vars)))))
    (nreverse vars)))

(deftype compiler-error () "What the compiler signals for code it can't compile."
  'sb-c:compiler-error)

(defun compiler-position (&optional errorp)
  "What the compiler is at, for the handler of a condition it signals.
ERRORP: it is a COMPILER-ERROR, signaled while the form is still being converted:
then the compiler's context is only what that form is in.
Returns (values path form): PATH, a list of positions from a list of the toplevel
form on down, so that it starts with 0, or FORM itself, or neither."
  (let ((ctx sb-c::*compiler-error-context*))
    (cond ((and errorp (boundp 'sb-c::*current-path*)
                (member 'sb-c::original-source-start sb-c::*current-path*))
           (values (reverse (sb-c::source-path-original-source sb-c::*current-path*)) nil))
          ((sb-c::node-p ctx)
           (values (reverse (sb-c::source-path-original-source (sb-c::node-source-path ctx))) nil))
          ((sb-c::compiler-error-context-p ctx)
           (values (reverse (sb-c::compiler-error-context-original-source-path ctx)) nil))
          ((consp ctx) (values nil ctx))
          (t (values nil nil)))))

(defun message-without-references (condition)
  "CONDITION as text, without \"See also: The SBCL Manual, ...\"."
  (let ((sb-int:*print-condition-references* nil))
    (princ-to-string condition)))

(defun call-keeping-assumed-types (symbols thunk)
  "Call THUNK, which compiles something.  Compiling a call to an undefined
function records an \"assumed type\" for it in the global info database: put
those of SYMBOLS back afterwards."
  (let ((saved (mapcar (lambda (s) (cons s (sb-int:info :function :assumed-type s))) symbols)))
    (unwind-protect (funcall thunk)
      (loop for (s . old) in saved
            unless (eq old (sb-int:info :function :assumed-type s))
              do (if old
                     (setf (sb-int:info :function :assumed-type s) old)
                     (sb-int:clear-info :function :assumed-type s))))))

;;; ------------------------------------------------------------------
;;; Compiled code

(defun function-codes (function)
  "The code objects of FUNCTION: those of its methods for a generic function, and
none for an interpreted function."
  (typecase function
    (generic-function (mapcan #'method-codes (sb-mop:generic-function-methods function)))
    (compiled-function (list (sb-kernel:fun-code-header (sb-kernel:%fun-fun function))))))

(defun method-codes (method)
  "The code objects of METHOD."
  (let ((function (sb-mop:method-function method)))
    ;; What the DEFMETHOD's body was compiled to; FUNCTION only calls it.
    (function-codes (or (and (typep function 'sb-pcl::%method-function)
                             (sb-pcl::%method-function-fast-function function))
                        function))))

(defun code-serial (code)
  "A number that is higher for code made later."
  (sb-kernel:%code-serialno code))

(defun code-uses (code)
  "Returns (values macros functions): the names of the macros that were expanded
in CODE, and of the functions it calls, inlined or not."
  (let ((macros '()) (functions '()))
    (dotimes (i (sb-kernel:code-n-entries code) (values macros functions))
      (let ((xrefs (sb-kernel:%simple-fun-xrefs (sb-kernel:%code-entry-point code i))))
        (when xrefs
          (sb-c:map-packed-xref-data
           (lambda (kind name form-number)
             (declare (ignore form-number))
             (case kind
               (:macroexpands (pushnew name macros :test #'equal))
               (:calls (pushnew name functions :test #'equal))))
           xrefs))))))

(defun code-fingerprint (code)
  "A number that is the same for CODE compiled again from the same source.
It covers the constants and the instructions.  These as the disassembler prints
them, with the names of the functions they call, but without the addresses, which
are different each time.
Not always the same for code that uses special variables: once such a variable
has been bound, SBCL compiles a faster way to get at it."
  (let ((hash 1) (budget 5000))
    (labels ((mix (n)
               (setf hash (ldb (byte 62 0) (* 1099511628211 (logxor hash n)))))
             (mix-constant (x)
               (when (plusp (decf budget)) ; it may be circular
                 (typecase x
                   (null (mix 1))
                   ;; Another gensym each time, with the counter in its name.
                   (symbol (mix (if (symbol-package x)
                                    (sxhash x)
                                    (sxhash (string-right-trim "0123456789" (symbol-name x))))))
                   ((or number character string pathname) (mix (sxhash x)))
                   (cons (mix 2) (mix-constant (car x)) (mix-constant (cdr x)))
                   (simple-vector (mix 3) (map nil #'mix-constant x))
                   (sb-kernel:fdefn (mix 4) (mix-constant (sb-kernel:fdefn-name x)))
                   (sb-impl::comma (mix (comma-kind x)) (mix-constant (comma-expr x)))
                   (t (mix-constant (type-of x)))))))
      (loop for i from sb-vm:code-constants-offset below (sb-kernel:code-header-words code)
            do (mix-constant (sb-kernel:code-header-ref code i)))
      (with-input-from-string
          (in (with-output-to-string (out)
                (with-standard-io-syntax
                  (let ((*print-readably* nil) (*print-length* 20) (*print-level* 4)
                        (*package* (find-package :keyword)))
                    (sb-disassem:disassemble-code-component code :stream out)))))
        (loop for line = (read-line in nil) while line
              do (let ((text (instruction-text line)))
                   (unless (string= text "") (mix (sxhash text))))))
      hash)))

(defun instruction-text (line)
  "LINE of a disassembly without what depends on where the code is: the address
and bytes at its start, and in the rest numbers after RIP, #x, @, { and #:NAME.
\"\" if there is nothing else."
  (let ((out '()) (i 0))
    ;; "E10: L0:   FF151AA3F2FE     CALL [RIP-17652966]     ; NAME"
    (flet ((token ()
             (let* ((start (or (position #\Space line :start i :test-not #'char=) (length line)))
                    (end (or (position #\Space line :start start) (length line))))
               (values (subseq line start end) end))))
      (loop (multiple-value-bind (token end) (token)
              (let ((labelp (and (plusp (length token)) (char= (char token 0) #\L))))
                (when labelp (push token out))
                (cond ((or labelp (string= token ";") (find #\: token)) (setf i end))
                      (t (when (and (plusp (length token)) (every (lambda (c) (digit-char-p c 16)) token))
                           (setf i end))
                         (return)))))))
    (loop while (< i (length line))
          do (let ((after (find-if (lambda (mark) (let ((e (+ i (length mark))))
                                                    (and (<= e (length line)) (string= mark line :start2 i :end2 e))))
                                   '("[RIP" "#x" "@ " "{" "#:"))))
               (cond (after
                      (push after out) (incf i (length after))
                      (when (string= after "#:") ; its name is the same but for the counter
                        (loop while (and (< i (length line)) (not (digit-char-p (char line i)))
                                         (char/= (char line i) #\Space))
                              do (push (string (char line i)) out) (incf i)))
                      (loop while (and (< i (length line)) (or (digit-char-p (char line i) 16) (find (char line i) "+-")))
                            do (incf i)))
                     ;; The comments are lined up, after more or fewer digits.
                     ((and (char= (char line i) #\Space) (equal (first out) " ")) (incf i))
                     (t (push (string (char line i)) out) (incf i)))))
    (let* ((text (string-trim " " (apply #'concatenate 'string (nreverse out))))
           (comment (search " ; " text :from-end t)))
      ;; Code from a file and code from EVAL call the same function in different
      ;; ways, one of them with the address from a table.
      (cond ((or (search "; LISP-LINKAGE-TABLE" text)
                 (eql 0 (search "NOP" text))) ; to align what follows
             "")
            ((and comment (or (eql 0 (search "CALL " text)) (eql 0 (search "JMP " text))))
             (let ((name (subseq text (+ comment 3))))
               (concatenate 'string (subseq text 0 (1+ (position #\Space text)))
                            (if (eql 0 (search "SB-" name))
                                (subseq name (1+ (or (position #\: name :from-end t) -1)))
                                name))))
            (t text)))))

(defun wrap-function (name key function)
  "Have calls of NAME call FUNCTION instead, with the old definition and the
arguments.  Again with the same KEY replaces the earlier one."
  (sb-int:encapsulate name key function))

;; Slynk module: `slynk-require' checks for this (see sly-cl-forms-require).
(provide :slynk-internals)
