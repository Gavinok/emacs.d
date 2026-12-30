;;;; walker.lisp: infer the type of each form, report calls that can't work.
;;;;
;;;; INFER returns the type of a form's first value.  Every question about
;;;; the world (what a function takes, what a predicate proves, how two types
;;;; relate) goes through *CLIENT*.  The walker handles the special forms and
;;;; the standard macros it knows itself, so it never sees an implementation's
;;;; expansion of LOOP or DEFUN; other standard macros are DYNAMIC, and user
;;;; macros are expanded in the image (EXPAND-P says which).
;;;;
;;;; The environment ENV is a list of (VAR TYPE . DECLARED): the type the
;;;; variable has now (narrowed by tests) and the type it was declared with,
;;;; or NIL for an untyped variable.

(in-package #:cl-types)

(defvar *strictness* :relaxed
  ":CERTAIN reports only calls that fail every time they run (:TYPE-ERROR).
:RELAXED also reports a known type that may not fit (:TYPE-WARNING).")

(defstruct diagnostic severity form context located message start end)
(defstruct hint kind form data label start end)

(defvar *diags* '())
(defvar *hints* '())
(defvar *collect* nil "Collect inlay hints as well as diagnostics.")
(defvar *context* nil "The innermost call being checked, to locate atoms in.")
(defvar *source-map* (make-hash-table :test 'eq) "cons -> (START . END), from the reader.")
(defvar *located* nil
  "The innermost form being checked that the user wrote, so a problem inside
a macro's expansion is reported at the macro call.")
(defvar *buffer-ftypes* (make-hash-table :test 'equal) "From the buffer's DECLAIMs: name -> SIGNATURE.")
(defvar *buffer-vartypes* (make-hash-table :test 'eq) "From the buffer's DECLAIMs: name -> type.")
(defvar *inferred* (make-hash-table :test 'equal) "From the buffer's DEFUNs: name -> SIGNATURE.")
(defvar *buffer-macros* (make-hash-table :test 'eq)
  "From the buffer's DEFMACROs: name -> expander (form) -> expansion, so a
macro edited or added in the buffer expands as written, not as loaded.")
;; Used by conditions.lisp, declared here so the walker binds them specially.
(defvar *signals* :none "What the function being walked can let out, or :NONE outside one.")
(defvar *catching* '() "Condition types caught around the form being walked, innermost first.")
(defvar *signal-sites* '() "(FORM FUNCTION-NAME . CONDITIONS) for each place that lets conditions out.")
(defvar *function-name* nil "The DEFUN or DEFMETHOD being walked.")
(defvar *boundaries* '()
  "Names (strings) of functions that should handle every error, like a
request handler: an error they can let out is reported.")

(defvar *buffer-defined* (make-hash-table :test 'equal)
  "Every function name the buffer defines, by any form the checker knows.")
(defvar *buffer-predicates* (make-hash-table :test 'eq) "DEFSTRUCT predicate -> structure name.")
(defvar *local-fns* '() "alist name -> SIGNATURE, for FLET and LABELS.")
(defvar *blocks* '() "alist block name -> list of types it returns with RETURN-FROM.")

(defun short (form)
  (let ((*print-length* 4) (*print-level* 3) (*print-case* :downcase) (*print-gensym* nil)
        (*print-pretty* t) (*print-right-margin* most-positive-fixnum))
    (prin1-to-string form)))

(defun report (severity form fmt &rest args)
  "Report a problem with FORM. SEVERITY is :TYPE-ERROR, :TYPE-WARNING or :TYPE-NOTE."
  (when (or (not (eq severity :type-warning)) (eq *strictness* :relaxed))
    (push (make-diagnostic :severity severity :form form :context *context* :located *located*
                           :message (let ((*print-case* :downcase) (*print-pretty* nil))
                                      (apply #'format nil fmt args)))
          *diags*)))

(defun add-hint (kind form &rest data)
  "Record an inlay hint of KIND (:BIND :RETURN :SIGNATURE) about FORM."
  (when *collect* (push (make-hint :kind kind :form form :data data) *hints*)))

;;; ------------------------------------------------------------------
;;; Environment

(defun lookup (var env) (assoc var env))

(defun bind (env var type &optional declared)
  (cons (list* var type declared) env))

(defun var-type (var env)
  (let ((e (lookup var env)))
    (cond (e (second e))
          (t (let ((g (or (gethash var *buffer-vartypes*)
                          (variable-type *client* var env))))
               (if g g (dyn t (format nil "~(~a~) has no declared type" var))))))))

(defun declared-type (var env)
  (let ((e (lookup var env)))
    (if e (cddr e) (or (gethash var *buffer-vartypes*) (variable-type *client* var env)))))

(defun rebind (env var type)
  "ENV with VAR's current type replaced by TYPE, keeping its declared type."
  (let ((e (lookup var env)))
    (if e (cons (list* var type (cddr e)) env) env)))

(defun parse-declarations (body)
  "Split BODY into (values TYPES REST) where TYPES is an alist var -> type
from its leading DECLARE forms. A docstring before them is skipped."
  (let ((types '()))
    (loop while (or (and (consp (car body)) (eq (caar body) 'declare))
                    (and (stringp (car body)) (cdr body)))
          do (let ((f (pop body)))
               (when (consp f)
                 (dolist (d (cdr f))
                   (when (consp d)
                     (cond ((eq (car d) 'type)
                            (dolist (v (cddr d)) (push (cons v (second d)) types)))
                           ((and (symbolp (car d))
                                 (not (member (car d) '(ignore ignorable special optimize inline
                                                        notinline dynamic-extent ftype)))
                                 (ignore-errors (subtypep (car d) t)))
                            (dolist (v (cdr d)) (push (cons v (car d)) types)))))))))
    (values types body)))

(defun assigned-vars (body)
  "Symbols that BODY assigns with SETQ, SETF, INCF, DECF, PUSH or POP."
  (let ((out '()))
    (labels ((walk (f)
               (when (consp f)
                 (case (car f)
                   (quote nil)
                   ((setq setf psetq psetf)
                    (loop for (place) on (cdr f) by #'cddr
                          when (symbolp place) do (pushnew place out))
                    (mapc #'walk (cdr f)))
                   ((incf decf pop)
                    (when (symbolp (second f)) (pushnew (second f) out))
                    (mapc #'walk (cdr f)))
                   (push (when (symbolp (third f)) (pushnew (third f) out))
                    (mapc #'walk (cdr f)))
                   (t (loop for x on f while (consp x) do (walk (car x))))))))
      (mapc #'walk body))
    out))

;;; ------------------------------------------------------------------
;;; Checking one value against a type

(defun ordinal (n) (format nil "~:R" n))

(defun check-argument (actual expected form what)
  "Report if a value of type ACTUAL, from FORM, can't be EXPECTED. WHAT
describes the place, as in \"argument 1 of CAR\"."
  (unless (or (eq expected t) (null form))
    (let ((rel (or (buffer-relation (dyn-base actual) expected)
                   (type-relation *client* (dyn-base actual) expected))))
      (case rel
        (:disjoint
         (report :type-error form "~a is ~a, but ~a must be ~a"
                 (short form) (a-type actual) what (a-type expected)))
        ((:overlap :unknown)
         (unless (dyn-p actual)
           (report :type-warning form "~a may not be ~a: it is ~a, and ~a must be ~a"
                   (short form) (a-type expected) (a-type actual)
                   what (a-type expected))))))))

;;; ------------------------------------------------------------------
;;; The walker

(defvar *handlers* (make-hash-table :test 'eq) "operator -> function (form env) -> type")

(defmacro define-handler (operators (form env) &body body)
  `(let ((fn (lambda (,form ,env) (declare (ignorable ,form ,env)) ,@body)))
     (dolist (op ',(if (listp operators) operators (list operators)))
       (setf (gethash op *handlers*) fn))))

(defun infer-body (forms env)
  "The type of the last of FORMS, checking all of them."
  (let ((ty 'null))
    (dolist (f forms ty)
      (setf ty (infer f env)))))

(defun infer (form env)
  "The type of FORM's first value in ENV, checking FORM and its subforms."
  (cond ((symbolp form)
         (cond ((or (keywordp form) (member form '(nil t))) (literal-type *client* form))
               ((and (constantp form) (boundp form) (not (lookup form env)))
                (literal-type *client* (symbol-value form)))
               (t (var-type form env))))
        ((atom form) (literal-type *client* form))
        ((not (symbolp (car form)))
         (cond ((and (consp (car form)) (eq (caar form) 'lambda))
                (infer-lambda (car form) env)
                (dolist (a (cdr form)) (infer a env))
                (dyn t "a LAMBDA called directly"))
               (t (dyn t "not a form"))))
        ((source-of form *source-map*)
         (let ((*located* form)) (infer-compound (car form) form env)))
        (t (infer-compound (car form) form env))))

(defun infer-compound (op form env)
  (let ((ext (infer-form *client* op form env)))
    (cond (ext ext)
          ((assoc op *local-fns*) (infer-call op form env))
          ((gethash op *handlers*) (funcall (gethash op *handlers*) form env))
          ((string= (symbol-name op) "REVEAL-TYPE")
           (funcall (gethash 'reveal-type *handlers*) form env))
          ((special-operator-p op)
           (dolist (a (cdr form)) (when (consp a) (infer a env)))
           (dyn t (format nil "~(~a~) is not modeled yet" op)))
          ((or (gethash op *buffer-macros*) (macro-function op))
           (if (expand-p *client* op)
               (multiple-value-bind (expansion ok)
                   (handler-case
                       (values (let ((local (gethash op *buffer-macros*)))
                                 (if local (funcall local form) (macroexpand-1 form)))
                               t)
                     (error () (values nil nil)))
                 (if ok
                     (infer expansion env)
                     (dyn t (format nil "macro ~(~a~) signalled an error when expanded" op))))
               (dyn t (format nil "macro ~(~a~) is not expanded" op))))
          (t (infer-call op form env)))))

;;; Calls

(defvar *report-undefined* t "Warn about calls to functions defined nowhere the checker can see.")

(defun lookup-signature (name)
  "A callee's signature, best source first: local functions, the buffer's
DECLAIMs, what the buffer defines, what other checked buffers define, the
image's methods, then the client."
  (or (cdr (assoc name *local-fns*))
      (gethash name *buffer-ftypes*)
      (gethash name *inferred*)
      (stored-signature name)
      (and (ignore-errors (typep (fdefinition name) 'generic-function))
           (generic-function-signature name))
      (function-signature *client* name nil)))

(defun undefined-p (name)
  (and *report-undefined* (symbolp name) (not (keywordp name))
       (not (fboundp name)) (not (gethash name *buffer-defined*))
       (not (stored-signature name)) (not (assoc name *local-fns*))))

(defun infer-call (name form env)
  (let* ((args (cdr form))
         (types (let ((*context* form)) (mapcar (lambda (a) (infer a env)) args)))
         (sig (lookup-signature name)))
    (note-called name)
    (note-signals (append (and sig (signature-signals sig)) (known-signals name args)) form)
    (if (null sig)
        (progn
          (when (undefined-p name)
            (let ((*context* form))
              (report :type-warning form "~(~a~) is not defined in this buffer, any checked buffer or the image" name)))
          (dyn t (format nil "nothing is known about ~(~a~)" name)))
        (let ((*context* form))
          (check-call name sig args types form)
          (let ((r (signature-result sig)))
            (cond ((dyn-p r) r)
                  ((eq r t) (dyn t (format nil "~(~a~) returns T" name)))
                  (t r)))))))

(defun check-call (name sig args types form)
  (let* ((req (signature-required sig)) (opt (signature-optional sig))
         (nreq (length req)) (nopt (length opt)) (n (length args))
         (keys (signature-keys sig))
         (takes-keys (or keys (signature-allow-other-keys sig))))
    (cond ((< n nreq)
           (report :type-error form "~(~a~) takes at least ~d argument~:p, but is given ~d"
                   name nreq n))
          ((and (> n (+ nreq nopt)) (not (signature-rest sig)) (not takes-keys))
           (report :type-error form "~(~a~) takes at most ~d argument~:p, but is given ~d"
                   name (+ nreq nopt) n)))
    (loop for a in args for ty in types for i from 1
          for expected = (cond ((<= i nreq) (nth (1- i) req))
                               ((<= i (+ nreq nopt)) (nth (- i nreq 1) opt))
                               (takes-keys nil)
                               (t (or (signature-rest sig) t)))
          when expected
            do (check-argument ty expected a (format nil "the ~a argument of ~(~a~)" (ordinal i) name)))
    (when takes-keys
      (let ((rest (nthcdr (+ nreq nopt) args))
            (rest-types (nthcdr (+ nreq nopt) types)))
        (cond ((oddp (length rest))
               (report :type-error form "~(~a~) gets an odd number of keyword arguments" name))
              (t
               (loop for (k v) on rest by #'cddr
                     for (nil vty) on rest-types by #'cddr
                     do (cond ((not (keywordp k)))
                              ((assoc k keys)
                               (check-argument vty (cdr (assoc k keys)) v
                                               (format nil "~s to ~(~a~)" k name)))
                              ((not (signature-allow-other-keys sig))
                               (unless (and (eq k :allow-other-keys) v)
                                 (report :type-error k "~(~a~) takes no keyword ~s" name k)))))))))))

;;; ------------------------------------------------------------------
;;; Narrowing (occurrence typing)

(defun predicate-narrows (predicate)
  (or (gethash predicate *buffer-predicates*) (narrow *client* predicate)))

(defun test-narrowing (test env)
  "Returns (values ENV-IF-TRUE ENV-IF-FALSE)."
  (flet ((on-var (var ty)
           (if (and (symbolp var) (lookup var env))
               (let ((now (var-type var env)))
                 (values (rebind env var (meet now ty))
                         (rebind env var (minus now ty))))
               (values env env))))
    (cond ((and (symbolp test) (not (constantp test)) (lookup test env))
           (on-var test '(not null)))
          ((atom test) (values env env))
          ((member (car test) '(not null))
           (multiple-value-bind (then else) (test-narrowing (second test) env)
             (values else then)))
          ((and (eq (car test) 'typep) (symbolp (second test))
                (consp (third test)) (eq (car (third test)) 'quote))
           (on-var (second test) (second (third test))))
          ((eq (car test) 'and)
           (let ((then env))
             (dolist (sub (cdr test)) (setf then (test-narrowing sub then)))
             (values then env)))
          ((eq (car test) 'or)
           (let ((else env))
             (dolist (sub (cdr test))
               (setf else (nth-value 1 (test-narrowing sub else))))
             (values env else)))
          ((and (symbolp (car test)) (= (length test) 2) (predicate-narrows (car test)))
           (on-var (second test) (predicate-narrows (car test))))
          (t (values env env)))))

;;; ------------------------------------------------------------------
;;; Special forms and the standard macros

(define-handler quote (form env)
  (literal-type *client* (second form)))

(define-handler function (form env)
  (when (and (consp (second form)) (eq (car (second form)) 'lambda))
    (infer-lambda (second form) env))
  'function)

(define-handler (progn locally) (form env)
  (infer-body (nth-value 1 (parse-declarations (cdr form))) env))

(define-handler (prog1 multiple-value-prog1) (form env)
  (prog1 (infer (second form) env) (infer-body (cddr form) env)))

(define-handler if (form env)
  (destructuring-bind (test then &optional else) (cdr form)
    (infer test env)
    (multiple-value-bind (tenv eenv) (test-narrowing test env)
      (join (infer then tenv) (infer else eenv)))))

(define-handler (when unless) (form env)
  (destructuring-bind (test &rest body) (cdr form)
    (infer test env)
    (multiple-value-bind (tenv eenv) (test-narrowing test env)
      (join (infer-body body (if (eq (car form) 'when) tenv eenv)) 'null))))

(define-handler cond (form env)
  (let ((result nil) (env env) (exhaustive nil))
    (dolist (clause (cdr form))
      (when (consp clause)
        (let ((test (car clause)))
          (let ((tty (infer test env)))
            (multiple-value-bind (tenv eenv) (test-narrowing test env)
              (setf result (join result (if (cdr clause) (infer-body (cdr clause) tenv) tty))
                    env eenv)
              (when (eq test t) (setf exhaustive t)))))))
    (if exhaustive result (join result 'null))))

(define-handler and (form env)
  (let ((ty 'boolean) (env env))
    (dolist (f (cdr form))
      (setf ty (infer f env)
            env (test-narrowing f env)))
    (if (cdr form) (join ty 'null) 'boolean)))

(define-handler or (form env)
  (let ((ty nil) (env env))
    (dolist (f (cdr form))
      (setf ty (join ty (minus (infer f env) 'null))
            env (nth-value 1 (test-narrowing f env))))
    (if (cdr form) (join ty 'null) 'null)))

(define-handler the (form env)
  (destructuring-bind (type value) (cdr form)
    (let ((ty (infer value env)))
      (check-argument ty type value (format nil "(the ~(~a~) ...)" type))
      (meet ty type))))

(define-handler (setq setf) (form env)
  (let ((ty 'null))
    (loop for (place value) on (cdr form) by #'cddr
          do (setf ty (infer value env))
             (cond ((symbolp place)
                    (let ((decl (declared-type place env)))
                      (when decl
                        (check-argument ty decl value (format nil "~(~a~), declared ~(~a~)," place decl)))))
                   (t (infer place env))))
    ty))

(define-handler (incf decf) (form env)
  (let ((place (second form)))
    (when (cddr form) (check-argument (infer (third form) env) 'number (third form)
                                      (format nil "~(~a~)" (car form))))
    (if (symbolp place)
        (let ((ty (var-type place env)))
          (check-argument ty 'number place (format nil "~(~a~)" (car form)))
          (meet ty 'number))
        (progn (infer place env) 'number))))

(define-handler push (form env)
  (infer (second form) env)
  (unless (symbolp (third form)) (infer (third form) env))
  'cons)

(define-handler (let let*) (form env)
  (destructuring-bind (bindings &rest body) (cdr form)
    (multiple-value-bind (decls body) (parse-declarations body)
      (let ((assigned (assigned-vars body))
            (new env))
        (dolist (b bindings)
          (let* ((var (if (consp b) (car b) b))
                 (init (if (consp b) (second b) nil))
                 (ty (if (consp b) (infer init (if (eq (car form) 'let*) new env)) 'null))
                 (decl (cdr (assoc var decls))))
            (when decl
              (check-argument ty decl init (format nil "~(~a~), declared ~(~a~)," var decl)))
            (let ((now (cond (decl (meet ty decl))
                             ((member var assigned)
                              (dyn t (format nil "~(~a~) is assigned in the body" var)))
                             (t ty))))
              (when (consp b) (add-hint :bind b var now))
              (setf new (bind new var now decl)))))
        (infer-body body new)))))

(define-handler (multiple-value-bind) (form env)
  (destructuring-bind (vars value &rest body) (cdr form)
    (multiple-value-bind (decls body) (parse-declarations body)
      (let ((first (infer value env)) (new env))
        (loop for v in vars for i from 0
              do (setf new (bind new v (or (cdr (assoc v decls))
                                           (if (zerop i) first (dyn t "a later value")))
                                 (cdr (assoc v decls)))))
        (infer-body body new)))))

(define-handler (dolist) (form env)
  (destructuring-bind ((var list &optional result) &rest body) (cdr form)
    (check-argument (infer list env) 'list list "dolist")
    (multiple-value-bind (decls body) (parse-declarations body)
      (let ((new (bind env var (or (cdr (assoc var decls)) (dyn t "an element of a list")))))
        (infer-body body new)
        (if result (infer result new) 'null)))))

(define-handler (dotimes) (form env)
  (destructuring-bind ((var count &optional result) &rest body) (cdr form)
    (check-argument (infer count env) 'integer count "dotimes")
    (multiple-value-bind (decls body) (parse-declarations body)
      (let ((new (bind env var (or (cdr (assoc var decls)) '(integer 0)))))
        (infer-body body new)
        (if result (infer result new) 'null)))))

(define-handler block (form env)
  (let* ((*blocks* (acons (second form) '() *blocks*))
         (ty (infer-body (cddr form) env)))
    (reduce #'join (cdr (assoc (second form) *blocks*)) :initial-value ty)))

(define-handler (return-from return) (form env)
  (let* ((name (if (eq (car form) 'return) nil (second form)))
         (value (if (eq (car form) 'return) (second form) (third form)))
         (ty (infer value env))
         (b (assoc name *blocks*)))
    (when b (push ty (cdr b)))
    nil))

(define-handler (typecase etypecase) (form env)
  (let* ((key (second form)) (result nil) (env* env))
    (infer key env)
    (dolist (clause (cddr form))
      (let* ((type (if (member (car clause) '(t otherwise)) t (car clause)))
             (cenv (if (and (symbolp key) (lookup key env*))
                       (rebind env* key (meet (var-type key env*) type))
                       env*)))
        (setf result (join result (infer-body (cdr clause) cenv)))
        (when (and (symbolp key) (lookup key env*))
          (setf env* (rebind env* key (minus (var-type key env*) type))))))
    (if (eq (car form) 'etypecase) result (join result 'null))))

(define-handler (case ecase) (form env)
  (infer (second form) env)
  (let ((result nil))
    (dolist (clause (cddr form))
      (setf result (join result (infer-body (cdr clause) env))))
    (if (eq (car form) 'ecase) result (join result 'null))))

(define-handler (unwind-protect) (form env)
  (prog1 (infer (second form) env) (infer-body (cddr form) env)))

(define-handler (ignore-errors) (form env)
  (join (let ((*catching* (cons '(error) *catching*))) (infer-body (cdr form) env)) 'null))

(define-handler (flet labels) (form env)
  (destructuring-bind (defs &rest body) (cdr form)
    (let* ((sigs (remove nil (mapcar (lambda (d)
                                       (let ((sig (signature-from-lambda-list (second d) :local)))
                                         (and sig (cons (first d) sig))))
                                     defs)))
           (*local-fns* (append sigs *local-fns*)))
      (dolist (d defs) (infer-lambda `(lambda ,@(cdr d)) env))
      (infer-body (nth-value 1 (parse-declarations body)) env))))

(define-handler (declaim proclaim declare in-package defpackage defmacro defstruct
                 defclass defgeneric define-condition deftype eval-when)
    (form env)
  (when (eq (car form) 'eval-when) (infer-body (cddr form) env))
  (dyn t (format nil "~(~a~) is not checked" (car form))))

(define-handler (defvar defparameter defconstant) (form env)
  (when (cddr form)
    (let ((ty (infer (third form) env))
          (decl (or (gethash (second form) *buffer-vartypes*)
                    (variable-type *client* (second form) env))))
      (when decl
        (check-argument ty decl (third form) (format nil "~(~a~), declared ~(~a~)," (second form) decl)))))
  'symbol)

(define-handler reveal-type (form env)
  (let ((ty (infer (second form) env)))
    (report :type-note form "~a is ~a~@[ (~a)~]"
            (short (second form)) (type-string ty) (dyn-reason ty))
    ty))

(defmacro reveal-type (form)
  "Evaluate FORM. While checking, a :TYPE-NOTE says what type it has."
  form)

(define-handler %opaque (form env) (dyn t "a #. form, not evaluated while checking"))

;;; ------------------------------------------------------------------
;;; Lambda lists and DEFUN

(defun lambda-list-vars (ll)
  "LL's variables as (VAR STATE INIT), STATE :required :optional :rest :key or :aux."
  (multiple-value-bind (req opt rest keys aok aux)
      (handler-case (alexandria:parse-ordinary-lambda-list ll :allow-specializers t)
        (error () (return-from lambda-list-vars '())))
    (declare (ignore aok))
    (append (mapcar (lambda (v) (list (if (consp v) (car v) v) :required nil)) req)
            (mapcar (lambda (o) (list (first o) :optional (second o))) opt)
            (and rest (list (list rest :rest nil)))
            (mapcar (lambda (k) (list (cadar k) :key (second k))) keys)
            (mapcar (lambda (a) (list (first a) :aux (second a))) aux))))

(defun lambda-env (ll decls env &optional ftype)
  "ENV with LL's variables bound, typed by DECLS and the SIGNATURE FTYPE."
  (let ((ireq 0) (iopt 0))
    (dolist (v (lambda-list-vars ll) env)
      (destructuring-bind (var state init) v
        (when (and init (member state '(:optional :key :aux))) (infer init env))
        (let* ((from-ftype
                 (and ftype
                      (case state
                        (:required (prog1 (nth ireq (signature-required ftype)) (incf ireq)))
                        (:optional (prog1 (nth iopt (signature-optional ftype)) (incf iopt)))
                        (:key (cdr (assoc (alexandria:make-keyword var) (signature-keys ftype))))
                        (t nil))))
               (decl (or (cdr (assoc var decls)) (and (not (eq from-ftype t)) from-ftype)))
               (ty (cond (decl decl)
                         ((eq state :rest) 'list)
                         (t (dyn t (format nil "argument ~(~a~) has no declared type" var))))))
          (setf env (bind env var ty decl)))))))

(defun infer-lambda (lam env)
  (destructuring-bind (ll &rest body) (cdr lam)
    (multiple-value-bind (decls body) (parse-declarations body)
      (infer-body body (lambda-env ll decls env)))))

(defun signature-from-defun (ll decls ftype result)
  (let ((sig (or (signature-from-lambda-list ll :buffer) (make-signature :source :buffer))))
    (when ftype
      (setf (signature-required sig) (signature-required ftype)
            (signature-optional sig) (signature-optional ftype)
            (signature-keys sig) (or (signature-keys ftype) (signature-keys sig))))
    ;; Declared argument types
    (let ((i 0))
      (dolist (v (lambda-list-vars ll))
        (when (eq (second v) :required)
          (let ((d (cdr (assoc (first v) decls))))
            (when d (setf (nth i (signature-required sig)) d)))
          (incf i))))
    (setf (signature-result sig)
          (cond ((and ftype (not (eq (signature-result ftype) t))) (signature-result ftype))
                (t result)))
    sig))

(define-handler defun (form env)
  (destructuring-bind (name ll &rest body) (cdr form)
    (multiple-value-bind (decls body*) (parse-declarations body)
      (let* ((ftype (gethash name *buffer-ftypes*))
             (*blocks* (acons (if (consp name) (second name) name) '() *blocks*))
             (*signals* '()) (*function-name* name) (*catching* '())
             (result (infer-body body* (lambda-env ll decls env ftype))))
        (setf result (reduce #'join (cdr (assoc (if (consp name) (second name) name) *blocks*))
                             :initial-value result))
        (when (and ftype (not (eq (signature-result ftype) t)))
          (let ((*context* form))
            (when (eq (type-relation *client* (dyn-base result) (signature-result ftype)) :disjoint)
              (report :type-error form "~(~a~) returns ~a, but its FTYPE says ~a"
                      name (type-string result) (type-string (signature-result ftype))))))
        (let ((sig (signature-from-defun ll decls ftype result)))
          (setf (signature-signals sig) *signals*)
          (setf (gethash name *inferred*) sig)
          (add-hint :return form name ll (signature-result sig) (and ftype t))
          (when *signals* (add-hint :signals form (signals-label *signals*)))
          (add-hint :signature form name sig))
        'symbol))))

;;; More standard macros, handled here so their expansions never matter.

(define-handler handler-case (form env)
  (let ((ty (let ((*catching* (cons (loop for c in (cddr form)
                                          unless (eq (car c) :no-error) collect (car c))
                                    *catching*)))
              (infer (second form) env))))
    (dolist (clause (cddr form) ty)
      (destructuring-bind (type (&optional var) &rest body) clause
        (declare (ignore type))
        (setf ty (join ty (infer-body (nth-value 1 (parse-declarations body))
                                      (if var (bind env var (dyn t "a condition")) env))))))))

(define-handler handler-bind (form env)
  (dolist (b (second form)) (when (consp b) (infer (second b) env)))
  (infer-body (cddr form) env))

(define-handler destructuring-bind (form env)
  (destructuring-bind (ll value &rest body) (cdr form)
    (check-argument (infer value env) 'list value "destructuring-bind")
    (multiple-value-bind (decls body) (parse-declarations body)
      (let ((new env))
        (labels ((vars (ll)
                   (cond ((null ll))
                         ((symbolp ll) (unless (char= (char (symbol-name ll) 0) #\&)
                                         (setf new (bind new ll (or (cdr (assoc ll decls))
                                                                    (dyn t "a destructured value"))
                                                         (cdr (assoc ll decls))))))
                         ((consp ll) (let ((x (car ll)))
                                       (vars (if (and (consp x) (not (consp (car x)))) (car x) x))
                                       (vars (cdr ll)))))))
          (vars ll))
        (infer-body body new)))))

(define-handler with-output-to-string (form env)
  (destructuring-bind ((var &rest args) &rest body) (cdr form)
    (dolist (a args) (infer a env))
    (infer-body (nth-value 1 (parse-declarations body)) (bind env var 'stream))
    'string))

(define-handler with-open-file (form env)
  (destructuring-bind ((var path &rest args) &rest body) (cdr form)
    (check-argument (infer path env) '(or string pathname stream) path "with-open-file")
    (dolist (a args) (infer a env))
    (unless (and (member :if-does-not-exist args) (null (literal-arg args :if-does-not-exist :error)))
      (note-signals '(file-error) form))
    (infer-body (nth-value 1 (parse-declarations body)) (bind env var '(or stream null)))))

(defun buffer-macro-expander (form)
  "An expander for the DEFMACRO FORM, compiled but not installed.
&WHOLE and &ENVIRONMENT are supported; the environment is always NIL."
  (destructuring-bind (name ll &rest body) (cdr form)
    (declare (ignore name))
    (let ((whole (gensym "WHOLE")) (env-var nil) (whole-var nil) (clean '()))
      (loop while ll
            do (let ((x (if (consp ll) (pop ll) (prog1 (list '&rest ll) (setf ll nil)))))
                 (cond ((consp x) (if (eq (car x) '&rest) (setf clean (append (reverse x) clean)) (push x clean)))
                       ((eq x '&whole) (setf whole-var (pop ll)))
                       ((eq x '&environment) (setf env-var (pop ll)))
                       (t (push x clean)))))
      (compile nil `(lambda (,whole)
                      (let (,@(when whole-var `((,whole-var ,whole)))
                            ,@(when env-var `((,env-var nil))))
                        (declare (ignorable ,@(remove nil (list whole-var env-var))))
                        (destructuring-bind ,(nreverse clean) (cdr ,whole)
                          ,@body)))))))
