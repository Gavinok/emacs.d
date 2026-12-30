;;;; clients/miser.lisp: what Miser knows.
;;;;
;;;; Miser documents MISER-EXT:FUNCTION-LAMBDA-LIST, which gives the arity of
;;;; every function in the image.  Its proclaimed function types are only in
;;;; an internal package, so they aren't used: the bundled table and the
;;;; buffer's DECLAIMs give the types.

(in-package #:cl-types)

(defclass miser-client (portable-client) ()
  (:documentation "PORTABLE-CLIENT plus Miser's lambda lists."))

(defmethod function-signature ((c miser-client) name env)
  (declare (ignore env))
  (or (call-next-method)
      (lambda-list-signature name (lambda (n) (miser-ext:function-lambda-list n)) :miser)))
