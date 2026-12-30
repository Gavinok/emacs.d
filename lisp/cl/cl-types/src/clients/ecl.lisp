;;;; clients/ecl.lisp: what ECL knows.
;;;;
;;;; Like CCL: the bundled table gives types, and ECL adds the arity of every
;;;; function in the image, from EXT:FUNCTION-LAMBDA-LIST.

(in-package #:cl-types)

(defclass ecl-client (portable-client) ()
  (:documentation "PORTABLE-CLIENT plus ECL's lambda lists."))

(defmethod function-signature ((c ecl-client) name env)
  (declare (ignore env))
  (or (call-next-method)
      (lambda-list-signature name (lambda (n) (ext:function-lambda-list n)) :ecl)))
