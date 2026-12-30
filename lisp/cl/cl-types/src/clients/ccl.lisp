;;;; clients/ccl.lisp: what Clozure CL knows.
;;;;
;;;; CCL keeps no type for most functions, so the bundled table stays the
;;;; source of types; CCL adds the arity of every function in the image (from
;;;; its arglist) and declared variable types (CLtL2 VARIABLE-INFORMATION).
;;;; CCL's FUNCTION-INFORMATION doesn't return DECLAIMed FTYPEs, so those
;;;; come only from the buffer.

(in-package #:cl-types)

(defclass ccl-client (portable-client) ()
  (:documentation "PORTABLE-CLIENT plus CCL's arglists and variable types."))

(defmethod function-signature ((c ccl-client) name env)
  (declare (ignore env))
  (or (call-next-method)
      (lambda-list-signature name (lambda (n) (ccl:arglist n)) :ccl)))

(defmethod variable-type ((c ccl-client) name env)
  (declare (ignore env))
  (or (ignore-errors
       (let ((ty (cdr (assoc 'type (third (multiple-value-list (ccl:variable-information name nil)))))))
         (and ty (not (eq ty t)) ty)))
      (call-next-method)))
