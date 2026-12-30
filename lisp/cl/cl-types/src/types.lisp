;;;; types.lisp: gradual types on top of ordinary type specifiers.
;;;;
;;;; A type here is a CL type specifier, or (:DYN . SPEC) for a gradual type,
;;;; modeled on the DYNAMIC type of the SBCL checker in Gavin's emacs.d:
;;;; (:DYN . T) is plain DYNAMIC ("unknown", like mypy's Any), and
;;;; (:DYN . STRING) is "unknown, but at least a string", which is what an
;;;; untyped variable becomes after a STRINGP test.  A DYNAMIC value never
;;;; gets a "may fail" warning; only a provable clash is an error.
;;;;
;;;; The algebra itself (subtype, disjoint, meet) goes through the client, so
;;;; a client can swap CL:SUBTYPEP for a portable reimplementation such as
;;;; ctype without touching the walker.

(in-package #:cl-types)

(deftype dynamic () "The type of a value the checker knows nothing about." t)

(defvar *dyn-reasons* (make-hash-table :test 'eq)
  "(:DYN . SPEC) -> a sentence saying why nothing more is known.")

(defun dyn (&optional (spec t) reason)
  (let ((d (cons :dyn spec)))
    (when reason (setf (gethash d *dyn-reasons*) reason))
    d))

(defun dyn-p (ty) (and (consp ty) (eq (car ty) :dyn)))
(defun dyn-base (ty) (if (dyn-p ty) (cdr ty) ty))
(defun dyn-reason (ty) (and (dyn-p ty) (values (gethash ty *dyn-reasons*))))
(defun unknown-p (ty) (and (dyn-p ty) (eq (cdr ty) t)))

(defun simplify-spec (spec)
  "Make SPEC read like a person would write it: (integer 5 5) is a fixnum,
(values x &optional) is x, and an OR drops repeats."
  (cond ((atom spec) spec)
        ((eq (car spec) 'values)
         (let ((parts (remove '&optional (remove-if (lambda (x) (eq x '&rest)) (cdr spec)))))
           (if (= (length parts) 1) (simplify-spec (first parts)) spec)))
        ((and (eq (car spec) 'integer) (integerp (second spec)) (eql (second spec) (third spec)))
         (if (typep (second spec) 'fixnum) 'fixnum 'integer))
        ((eq (car spec) 'or)
         (let ((parts (remove-duplicates (mapcar #'simplify-spec (cdr spec)) :test #'equal :from-end t)))
           (if (= (length parts) 1) (first parts) (cons 'or parts))))
        ((and (eq (car spec) 'and) (= (length spec) 2)) (simplify-spec (second spec)))
        (t spec)))

(defun show-type (ty)
  "TY as a type specifier for a message or a hint. (:DYN . X) shows as X."
  (if (unknown-p ty) 'dynamic (simplify-spec (dyn-base ty))))

(defun type-string (ty)
  (let ((*print-case* :downcase) (*print-pretty* nil) (*print-gensym* nil))
    (prin1-to-string (show-type ty))))

(defun a-type (ty)
  "TY for a sentence: \"a string\", \"an integer\", \"of type (or null string)\"."
  (let ((s (type-string ty)))
    (cond ((char= (char s 0) #\() (format nil "of type ~a" s))
          ((member (char s 0) '(#\a #\e #\i #\o #\u)) (format nil "an ~a" s))
          (t (format nil "a ~a" s)))))
