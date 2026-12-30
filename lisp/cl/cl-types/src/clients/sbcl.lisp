;;;; clients/sbcl.lisp: what SBCL knows, through its supported contribs only.
;;;;
;;;; sb-introspect:function-type gives the type SBCL derived or was told for
;;;; any function in the image, the CL package included; sb-cltl2 gives
;;;; DECLAIMed FTYPEs of functions not defined yet, and declared variable
;;;; types.  No sb-kernel or sb-int: an SBCL release can't break this file.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect)
  (require :sb-cltl2))

(in-package #:cl-types)

(defclass sbcl-client (portable-client) ()
  (:documentation "PORTABLE-CLIENT plus SBCL's function and variable types."))

(defun sbcl-ftype (name)
  (or (ignore-errors
       (and (fboundp name) (not (macro-function name))
            (not (and (symbolp name) (special-operator-p name)))
            (sb-introspect:function-type name)))
      (ignore-errors
       (let ((decl (assoc 'ftype (third (multiple-value-list (sb-cltl2:function-information name))))))
         (and decl (cons 'function (cddr decl)))))))

(defmethod function-signature ((c sbcl-client) name env)
  (declare (ignore env))
  (or (let ((spec (sbcl-ftype name)))
        (and spec (parse-function-type spec :sbcl)))
      (call-next-method)))

(defmethod variable-type ((c sbcl-client) name env)
  (declare (ignore env))
  (or (ignore-errors
       (let ((ty (cdr (assoc 'type (third (multiple-value-list (sb-cltl2:variable-information name)))))))
         (and ty (not (eq ty t)) ty)))
      (call-next-method)))
