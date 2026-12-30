;;;; protocol.lisp: the client protocol.
;;;;
;;;; Every question the checker asks about the world goes through a generic
;;;; function that dispatches on a CLIENT object, as Eclector does.  The core
;;;; ships PORTABLE-CLIENT, which knows only ANSI CL, the bundled signature
;;;; table and what the buffer itself declares.  An implementation adds a
;;;; subclass (src/clients/sbcl.lisp, src/clients/ccl.lisp) and a library adds
;;;; methods for its own macros and functions.
;;;;
;;;;   FUNCTION-SIGNATURE client name env   -> SIGNATURE or NIL
;;;;   VARIABLE-TYPE      client name env   -> type spec or NIL
;;;;   INFER-FORM         client op form env -> type, or NIL to decline
;;;;   NARROW             client predicate   -> what (PREDICATE X) proves of X
;;;;   EXPAND-P           client op          -> may a call to macro OP be expanded?
;;;;   TYPE-RELATION      client a b         -> :SUBTYPE, :DISJOINT, :OVERLAP or :UNKNOWN
;;;;   TYPE-MEET / TYPE-JOIN / TYPE-MINUS client a b -> type spec
;;;;   LITERAL-TYPE       client object      -> type spec of a constant

(in-package #:cl-types)

(defclass client () ()
  (:documentation "Base class of all clients. Specialize the protocol on a subclass."))

(defclass portable-client (client) ()
  (:documentation "Knows ANSI CL and the bundled signature table, nothing else."))

(defvar *client* nil "The client of the current check.")

(defstruct signature
  "What a function takes and returns. Each type is a type specifier."
  (required '()) (optional '()) (rest nil) (keys '()) (allow-other-keys nil)
  (result t)
  (signals '()) ; condition types it can let out, as far as is known
  (source nil)) ; a keyword saying where it came from: :buffer :declaim :image :table ...

(defgeneric function-signature (client name env)
  (:documentation "The SIGNATURE of the global function NAME, or NIL if unknown.
ENV is the checker's environment; methods usually ignore it."))

(defgeneric variable-type (client name env)
  (:documentation "The globally declared type of the special variable NAME, or NIL."))

(defgeneric infer-form (client operator form env)
  (:documentation "The type of FORM, whose car is OPERATOR, or NIL to let the
checker handle it. A library types its own macro without it being expanded:

  (defmethod cl-types:infer-form ((c cl-types:client) (op (eql 'with-foo)) form env)
    (cl-types:infer-body (cddr form) env))

Call INFER on subforms so they are checked too."))

(defgeneric narrow (client predicate)
  (:documentation "The type that (PREDICATE X) being true proves X is, or NIL."))

(defgeneric expand-p (client operator)
  (:documentation "True if a call to the macro OPERATOR may be macroexpanded.
The default expands macros that aren't in the CL package: standard macros
expand into implementation internals, so the walker handles the ones it
knows and treats the rest as DYNAMIC."))

(defgeneric type-relation (client a b)
  (:documentation "How type spec A relates to B: :SUBTYPE (every A is a B),
:DISJOINT (no A is a B), :OVERLAP (some are), or :UNKNOWN."))

(defgeneric type-meet (client a b))
(defgeneric type-join (client a b))
(defgeneric type-minus (client a b))
(defgeneric literal-type (client object))

;;; ------------------------------------------------------------------
;;; Defaults for every client.

(defmethod function-signature ((c client) name env)
  (declare (ignore env))
  (bundled-signature name))

(defmethod variable-type ((c client) name env)
  (declare (ignore c name env))
  nil)

(defmethod infer-form ((c client) operator form env)
  (declare (ignore operator form env))
  nil)

(defmethod expand-p ((c client) operator)
  (not (eq (symbol-package operator) (find-package :cl))))

(defparameter *predicate-types*
  '((stringp . string) (numberp . number) (integerp . integer) (rationalp . rational)
    (floatp . float) (realp . real) (complexp . complex) (characterp . character)
    (symbolp . symbol) (keywordp . keyword) (consp . cons) (listp . list)
    (null . null) (vectorp . vector) (arrayp . array) (simple-vector-p . simple-vector)
    (simple-string-p . simple-string) (bit-vector-p . bit-vector)
    (hash-table-p . hash-table) (functionp . function) (packagep . package)
    (pathnamep . pathname) (streamp . stream) (random-state-p . random-state)
    (readtablep . readtable) (compiled-function-p . compiled-function)))

(defmethod narrow ((c client) predicate)
  (cdr (assoc predicate *predicate-types*)))

(defun ctype-of-spec (spec)
  (handler-case (ctype:specifier-ctype nil spec)
    (error () nil)))

(defun host-facts (a b)
  "What the host's SUBTYPEP proves: (values SUBTYPE-P DISJOINT-P SURE-P)."
  (flet ((safe (x y) (handler-case (subtypep x y) (error () (values nil nil)))))
    (multiple-value-bind (sub sure) (safe a b)
      (multiple-value-bind (empty sure2) (if sub (values nil t) (safe `(and ,a ,b) nil))
        (values sub empty (and sure sure2))))))

(defun ctype-facts (a b)
  "What ctype proves, or NIL for all three if it can't parse A or B."
  (let ((ca (ctype-of-spec a)) (cb (ctype-of-spec b)))
    (if (and ca cb)
        (multiple-value-bind (sub sure) (ctype:subctypep nil ca cb)
          (multiple-value-bind (disjoint sure2) (if sub (values nil t) (ctype:disjointp nil ca cb))
            (values sub disjoint (and sure sure2))))
        (values nil nil nil))))

(defmethod type-relation ((c client) a b)
  "A relation is taken as proved when ctype or the host's SUBTYPEP proves
it.  ctype gives the same answers on every implementation, and knows more
than CCL's or ECL's SUBTYPEP; the host knows its own types (like
SB-KERNEL:EXTENDED-SEQUENCE) and covers ctype's gaps (ctype 2026-12 thinks
SIMPLE-STRING isn't a subtype of STRING on SBCL)."
  (multiple-value-bind (csub cdis csure) (ctype-facts a b)
    (multiple-value-bind (hsub hdis hsure) (host-facts a b)
      (cond ((or csub hsub) :subtype)
            ((or cdis hdis) :disjoint)
            ((or csure hsure) :overlap)
            (t :unknown)))))

(defmethod type-meet ((c client) a b)
  (cond ((eq a t) b) ((eq b t) a)
        ((eq (type-relation c a b) :subtype) a)
        ((eq (type-relation c b a) :subtype) b)
        (t `(and ,a ,b))))

(defmethod type-join ((c client) a b)
  (cond ((or (eq a t) (eq b t)) t)
        ((eq a nil) b) ((eq b nil) a)
        ((eq (type-relation c a b) :subtype) b)
        ((eq (type-relation c b a) :subtype) a)
        (t `(or ,a ,b))))

(defmethod type-minus ((c client) a b)
  (cond ((eq (type-relation c a b) :subtype) nil)
        ((eq (type-relation c a b) :disjoint) a)
        (t `(and ,a (not ,b)))))

(defmethod literal-type ((c client) x)
  (typecase x
    (null 'null)
    ((eql t) 'boolean)
    (keyword 'keyword)
    (symbol 'symbol)
    (integer `(integer ,x ,x))
    (ratio 'ratio)
    (float (type-of x))
    (character 'character)
    (string 'simple-string)
    (cons 'cons)
    (simple-vector 'simple-vector)
    (vector 'vector)
    (array 'array)
    (hash-table 'hash-table)
    (function 'function)
    (t t)))

(defun make-default-client ()
  "The best client for this implementation: its subclass of PORTABLE-CLIENT
when one is loaded, else PORTABLE-CLIENT."
  (let ((name (or #+sbcl (find-symbol "SBCL-CLIENT" :cl-types)
                  #+ccl (find-symbol "CCL-CLIENT" :cl-types)
                  #+ecl (find-symbol "ECL-CLIENT" :cl-types)
                  #+miser (find-symbol "MISER-CLIENT" :cl-types))))
    (make-instance (if (and name (find-class name nil)) name 'portable-client))))

;;; Gradual wrappers the walker uses: they keep (:DYN . X) as DYN.

(defun meet (a b)
  (let ((m (type-meet *client* (dyn-base a) (dyn-base b))))
    (if (or (dyn-p a) (dyn-p b)) (dyn m (or (dyn-reason a) (dyn-reason b))) m)))

(defun join (a b)
  (cond ((null a) b) ((null b) a)
        ((or (dyn-p a) (dyn-p b))
         (dyn (type-join *client* (dyn-base a) (dyn-base b)) (or (dyn-reason a) (dyn-reason b))))
        (t (type-join *client* a b))))

(defun minus (a b)
  (let ((m (type-minus *client* (dyn-base a) b)))
    (if (dyn-p a) (dyn m (dyn-reason a)) m)))

(defun never-p (ty) (and (not (dyn-p ty)) (eq ty nil)))
