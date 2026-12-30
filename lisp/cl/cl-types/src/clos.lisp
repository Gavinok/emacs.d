;;;; clos.lisp: structures, classes, conditions and generic functions.
;;;;
;;;; As in the emacs.d checker: generic function arguments against the
;;;; methods' specializers, MAKE-INSTANCE initargs against slot :TYPEs,
;;;; readers' results from slot types.  Here the buffer's own DEFSTRUCT,
;;;; DEFCLASS, DEFINE-CONDITION, DEFGENERIC and DEFMETHOD forms are read
;;;; first and win over the image, and the image is read through closer-mop,
;;;; so it works the same on every implementation.

(in-package #:cl-types)

(defstruct class-info
  name supers (slots '()) ; slots: list of (NAME INITARGS TYPE)
  (init-keys '()) (allow-other-keys nil))

(defvar *buffer-classes* (make-hash-table :test 'eq) "name -> CLASS-INFO, from the buffer.")
(defvar *buffer-methods* (make-hash-table :test 'equal)
  "generic function name -> list of specializer lists, from the buffer's DEFMETHODs.")

(defun defined-in-buffer (name) (setf (gethash name *buffer-defined*) t))

(defun add-sig (name sig) (setf (gethash name *inferred*) sig) (defined-in-buffer name))

(defun symbolicate (&rest parts) (source-symbol (format nil "~{~a~}" parts) *package*))

;;; DEFSTRUCT

(defun note-defstruct (form)
  (destructuring-bind (name-and-options &rest slots) (cdr form)
    (let* ((name (if (consp name-and-options) (car name-and-options) name-and-options))
           (options (if (consp name-and-options) (cdr name-and-options) '()))
           (conc (format nil "~a-" name))
           (constructors '()) (default-constructor t)
           (predicate (symbolicate name "-P"))
           (copier (symbolicate "COPY-" name))
           (include nil))
      (dolist (o options)
        (let ((key (if (consp o) (car o) o)) (args (if (consp o) (cdr o) '())))
          (case key
            (:conc-name (setf conc (if (and args (car args)) (string (car args)) "")))
            (:constructor (cond ((null args))
                                ((null (car args)) (setf default-constructor nil))
                                (t (setf default-constructor nil)
                                   (push args constructors))))
            (:predicate (setf predicate (and args (car args))))
            (:copier (setf copier (and args (car args))))
            (:include (setf include (car args))))))
      (when (stringp (car slots)) (pop slots))
      (let* ((own (mapcar (lambda (s)
                            (let ((sname (if (consp s) (car s) s)))
                              (list sname (list (alexandria:make-keyword sname))
                                    (or (and (consp s) (getf (cddr s) :type)) t))))
                          slots))
             (inherited (let ((c (and include (gethash include *buffer-classes*))))
                          (and c (class-info-slots c))))
             (all (append inherited own)))
        (setf (gethash name *buffer-classes*)
              (make-class-info :name name :supers (and include (list include)) :slots all))
        (dolist (s all)
          (add-sig (symbolicate conc (first s))
                   (make-signature :required (list name) :result (third s) :source :defstruct)))
        (when default-constructor
          (add-sig (symbolicate "MAKE-" name)
                   (make-signature :keys (mapcar (lambda (s) (cons (car (second s)) (third s))) all)
                                   :result name :source :defstruct)))
        (dolist (c constructors)
          (let ((sig (if (cdr c)
                         (signature-from-lambda-list (second c) :defstruct)
                         (make-signature :keys (mapcar (lambda (s) (cons (car (second s)) (third s))) all)))))
            (when sig
              (setf (signature-result sig) name)
              (add-sig (first c) sig))))
        (when predicate
          (add-sig predicate (make-signature :required '(t) :result 'boolean :source :defstruct))
          (setf (gethash predicate *buffer-predicates*) name))
        (when copier
          (add-sig copier (make-signature :required (list name) :result name :source :defstruct)))))))

;;; DEFCLASS and DEFINE-CONDITION

(defun note-defclass (form)
  (destructuring-bind (name supers slots &rest options) (cdr form)
    (declare (ignore options))
    (let ((info (make-class-info :name name :supers supers)))
      (dolist (s slots)
        (let* ((sname (if (consp s) (car s) s))
               (opts (if (consp s) (cdr s) '()))
               (type (or (getf opts :type) t))
               (initargs '()))
          (loop for (k v) on opts by #'cddr
                do (case k
                     (:initarg (push v initargs))
                     ((:reader :accessor)
                      (add-sig v (make-signature :required (list name) :result type :source :defclass)))))
          (push (list sname initargs type) (class-info-slots info))))
      (setf (gethash name *buffer-classes*) info))))

;;; DEFGENERIC and DEFMETHOD

(defun method-specializers* (ll)
  "The specializers of the required parameters of a DEFMETHOD lambda list."
  (loop for p in ll
        until (member p lambda-list-keywords)
        collect (if (consp p) (second p) t)))

(defun note-defmethod (form)
  (let* ((name (second form))
         (rest (cddr form))
         (ll (find-if #'listp rest)))
    (defined-in-buffer name)
    (push (method-specializers* ll) (gethash name *buffer-methods*))
    (when (and (eq name 'initialize-instance) (consp (car ll)) (consp (car ll)))
      (let ((info (gethash (second (car ll)) *buffer-classes*)))
        (when info
          (multiple-value-bind (req opt rest keys aok)
              (ignore-errors (alexandria:parse-ordinary-lambda-list ll :allow-specializers t))
            (declare (ignore req opt rest))
            (dolist (k keys) (push (caar k) (class-info-init-keys info)))
            (when aok (setf (class-info-allow-other-keys info) t))))))))

(defun specializer-type (s)
  (cond ((and (consp s) (eq (car s) 'eql))
         (let ((x (second s))) `(eql ,(if (and (consp x) (eq (car x) 'quote)) (second x) x))))
        (t s)))

(defun image-method-specializers (name)
  (ignore-errors
   (and (fboundp name)
        (typep (fdefinition name) 'generic-function)
        (mapcar (lambda (m)
                  (mapcar (lambda (s)
                            (if (typep s 'c2mop:eql-specializer)
                                `(eql ,(c2mop:eql-specializer-object s))
                                (class-name s)))
                          (c2mop:method-specializers m)))
                (c2mop:generic-function-methods (fdefinition name))))))

(defun generic-function-signature (name)
  "A signature from the methods of the buffer and the image: each required
argument must fit the union of the methods' specializers."
  (let* ((methods (append (gethash name *buffer-methods*)
                          (unless (gethash name *buffer-methods*) (image-method-specializers name))))
         (n (and methods (reduce #'min (mapcar #'length methods)))))
    (when (and methods (plusp n))
      (make-signature
       :required (loop for i below n
                       collect (let ((types (remove-duplicates
                                             (mapcar (lambda (m) (specializer-type (nth i m))) methods)
                                             :test #'equal)))
                                 (if (or (member t types) (member 'standard-object types))
                                     t
                                     (if (cdr types) `(or ,@types) (car types)))))
       :rest t :result t :source :methods))))

;;; Initargs, for MAKE-INSTANCE, MAKE-CONDITION, ERROR and friends

(defun class-initargs (name &optional (seen '()))
  "Returns (values ALIST-of-initarg->type KNOWN-P ALLOW-OTHER-KEYS)."
  (let ((info (gethash name *buffer-classes*)))
    (cond ((member name seen) (values '() nil nil))
          (info
           (let ((pairs (loop for (nil initargs type) in (class-info-slots info)
                              append (mapcar (lambda (k) (cons k type)) initargs)))
                 (known t) (aok (class-info-allow-other-keys info)))
             (dolist (k (class-info-init-keys info)) (push (cons k t) pairs))
             (dolist (super (class-info-supers info))
               (multiple-value-bind (more ok other) (class-initargs super (cons name seen))
                 (setf pairs (append pairs more))
                 (unless ok (setf known nil))
                 (when other (setf aok t))))
             (values pairs known aok)))
          (t
           (let ((class (find-class name nil)))
             (if (null class)
                 (values '() nil nil)
                 (handler-case
                     (progn
                       (unless (c2mop:class-finalized-p class) (c2mop:finalize-inheritance class))
                       (let ((pairs (loop for s in (c2mop:class-slots class)
                                          append (mapcar (lambda (k) (cons k (c2mop:slot-definition-type s)))
                                                         (c2mop:slot-definition-initargs s))))
                             (aok nil))
                         (dolist (m (ignore-errors
                                     (c2mop:compute-applicable-methods-using-classes
                                      #'initialize-instance (list class))))
                           (let ((ll (c2mop:method-lambda-list m)))
                             (when (member '&allow-other-keys ll) (setf aok t))
                             (dolist (p (cdr (member '&key ll)))
                               (unless (member p lambda-list-keywords)
                                 (let ((v (if (consp p) (car p) p)))
                                   (push (cons (if (consp v) (car v) (alexandria:make-keyword v)) t) pairs))))))
                         (values pairs t aok)))
                   (error () (values '() nil nil)))))))))

(defun quoted-symbol (form)
  (and (consp form) (eq (car form) 'quote) (symbolp (second form)) (second form)))

(defun check-initargs (class-name args types what)
  "Check the initargs in ARGS (with their TYPES) for CLASS-NAME."
  (multiple-value-bind (pairs known aok) (class-initargs class-name)
    (when known
      (cond ((oddp (length args))
             (report :type-error *context* "~a gets an odd number of initargs" what))
            (t
             (loop for (k v) on args by #'cddr
                   for (nil vt) on types by #'cddr
                   when (keywordp k)
                     do (let ((e (assoc k pairs)))
                          (cond (e (check-argument vt (cdr e) v
                                                   (format nil "initarg ~s of ~(~a~)" k class-name)))
                                ((or aok (eq k :allow-other-keys)))
                                (t (report :type-warning k "~(~a~) has no initarg ~s" class-name k))))))))))

(defun infer-instance-call (op form env)
  "MAKE-INSTANCE, MAKE-CONDITION, ERROR, SIGNAL, WARN and CERROR with a quoted class."
  (let* ((args (cdr form))
         (class-arg (if (eq op 'cerror) (second args) (first args)))
         (class (quoted-symbol class-arg))
         (rest (if (eq op 'cerror) (cddr args) (cdr args)))
         (types (let ((*context* form)) (mapcar (lambda (a) (infer a env)) args))))
    (note-called op)
    (when (member op '(error signal cerror))
      (let ((c (condition-of-error-form op args)))
        (when c (note-signals (list c) form))))
    (when class
      (let ((*context* form))
        (check-initargs class rest (if (eq op 'cerror) (cddr types) (cdr types))
                        (format nil "(~(~a~) '~(~a~) ...)" op class))))
    (case op
      ((make-instance make-condition) (if class class (dyn t "the class isn't known")))
      ((error) nil)
      (t (dyn t (format nil "~(~a~) returns T" op))))))

(define-handler (make-instance make-condition error signal warn cerror) (form env)
  (infer-instance-call (car form) form env))

(define-handler (defmethod) (form env)
  (let* ((rest (cddr form))
         (ll (find-if #'listp rest))
         (body (cdr (member ll rest))))
    (multiple-value-bind (decls body) (parse-declarations body)
      (let* ((req (loop for p in ll until (member p lambda-list-keywords) collect p))
             (plain (append (mapcar (lambda (p) (if (consp p) (car p) p)) req) (nthcdr (length req) ll)))
             (spec-decls (loop for p in req
                               when (and (consp p) (not (eq (second p) t)))
                                 collect (cons (car p) (specializer-type (second p))))))
        (let ((*signals* '()) (*function-name* (second form)) (*catching* '()))
          (infer-body body (lambda-env plain (append decls spec-decls) env)))))
    'standard-method))

(define-handler (defgeneric) (form env) 'generic-function)

(defun collect-definitions (items)
  "Read what the buffer defines before anything is walked."
  (dolist (it items)
    (let ((f (first it)) (*package* (fourth it)))
      (when (consp f)
        (ignore-errors
         (case (car f)
           (defstruct (note-defstruct f))
           ((defclass define-condition) (note-defclass f))
           (defmethod (note-defmethod f))
           (defgeneric (defined-in-buffer (second f)))
           ((defun defmacro) (defined-in-buffer (second f)))))))))

(defun finish-definitions ()
  "Generic function signatures, once every DEFMETHOD has been seen."
  (maphash (lambda (name methods)
             (declare (ignore methods))
             (let ((sig (generic-function-signature name)))
               (when sig (setf (gethash name *inferred*) sig))))
           *buffer-methods*))

;;; Types of the buffer's own classes, which the image may not know yet

(defparameter +built-in-types+
  '(or number character symbol list array function hash-table package pathname stream)
  "Types no user class or structure is a subtype of (unless it says so).")

(defun buffer-class-supers (name &optional seen)
  "Every superclass of the buffer class NAME, itself included."
  (let ((info (gethash name *buffer-classes*)))
    (if (or (null info) (member name seen))
        (list name)
        (cons name (loop for s in (class-info-supers info)
                         append (buffer-class-supers s (cons name seen)))))))

(defun user-class-p (name)
  (and (symbolp name) (gethash name *buffer-classes*)
       ;; a class that derives from something like STREAM may be a built-in subtype
       (every (lambda (s) (or (gethash s *buffer-classes*)
                              (member s '(standard-object structure-object condition error warning
                                          serious-condition simple-error t))))
              (buffer-class-supers name))))

(defun built-in-p (type)
  (eq (type-relation *client* type +built-in-types+) :subtype))

(defun buffer-relation (a b)
  "How A relates to B when either is a class the buffer defines, or NIL to
let TYPE-RELATION answer."
  (cond ((and (user-class-p a) (user-class-p b))
         (if (member b (buffer-class-supers a)) :subtype nil))
        ((user-class-p b) (and (built-in-p a) :disjoint))
        ((user-class-p a) (and (built-in-p b) :disjoint))))
