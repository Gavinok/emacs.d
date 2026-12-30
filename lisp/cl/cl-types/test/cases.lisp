;;;; cases.lisp: one top-level form per case, for test/compare.lisp.
;;;; Each case's name says what it tests.  Cases ending in -ok should get
;;;; nothing from either checker.

(in-package #:cl-user)

(defun constant-to-car () (car "abc"))

(defun declared-argument (s) (declare (string s)) (1+ s))

(defun let-inferred (n) (let ((name (symbol-name n))) (+ 1 name)))

(defun returns-a-string () "str")
(defun across-functions () (char-code (returns-a-string)))

(declaim (ftype (function (string) fixnum) takes-string))
(defun takes-string (s) (length s))
(defun declaimed-ftype-call () (takes-string 42))

(defun too-many-arguments (h) (gethash 1 h 2 3))

(defun too-few-arguments () (cons 1))

(defun unknown-keyword () (parse-integer "12" :foo 1))

(defun odd-keywords () (parse-integer "12" :start))

(defun keyword-argument-type () (parse-integer "12" :radix "ten"))

(defun narrowing-ok (x) (if (stringp x) (length x) 0))

(defun narrowed-then-misused (x) (if (stringp x) (1+ x) 0))

(defun typecase-narrowing (x) (typecase x (string (1+ x)) (t 0)))

(defun the-mismatch () (the fixnum "a"))

(defun setq-declared () (let ((n 0)) (declare (fixnum n)) (setq n "a") n))

(defun let-declared-init () (let ((x "a")) (declare (fixnum x)) x))

(declaim (type fixnum *count*))
(defvar *count* "zero")

(declaim (ftype (function () fixnum) returns-fixnum))
(defun returns-fixnum () "not a fixnum")

(defun maybe-nil (s) (declare (type (or string null) s)) (char s 0))

(defun unknown-argument-ok (x) (length (car x)))

(defun aref-on-list () (aref '(1 2) 0))

(defun dotimes-variable () (dotimes (i 3) (car i)))

(defun dolist-over-string () (dolist (x "abc") (print x)))

(defun local-function-arity () (flet ((f (a) a)) (f 1 2)))

(defmacro add-one (x) `(1+ ,x))
(defun through-user-macro () (add-one "a"))

(defun if-branches-join (c) (+ 1 (if c "a" 2)))

(defun string=-number () (string= 1 "a"))

(defun format-destination () (format nil 42))

(defun inside-handler-case () (handler-case (car "a") (error () nil)))

(defun inside-loop () (loop for x in '(1 2) collect (car x)))

(defun inside-destructuring-bind (l)
  (destructuring-bind (a b) l (declare (string a)) (+ a b)))

(defun symbol-name-of-string () (symbol-name "foo"))

(defun undefined-function-call () (no-such-function 1))

(defun nested-call () (length (1+ 2)))

(defun when-narrowing (x) (when (numberp x) (char x 0)))

(defun and-narrowing (x y) (and (stringp x) (stringp y) (+ x y)))

(defun not-null-narrowing-ok (s) (declare (type (or string null) s)) (if s (char s 0) #\a))

;;; Structures, classes, conditions and generic functions

(defstruct point x (y 0 :type fixnum))

(defun struct-accessor-on-string () (point-x "no"))

(defun struct-slot-type () (make-point :y "a"))

(defun struct-unknown-slot () (make-point :z 1))

(defun struct-predicate-narrowing-ok (p) (if (point-p p) (1+ (point-y p)) 0))

(defclass animal ()
  ((name :initarg :name :type string :accessor animal-name)))

(defun initarg-type () (make-instance 'animal :name 3))

(defun unknown-initarg () (make-instance 'animal :nmae "x"))

(defun class-accessor-on-number () (animal-name 5))

(defgeneric speak (x))
(defmethod speak ((a animal)) (animal-name a))

(defun no-method-applies () (speak 42))

(defmethod shout ((s string)) (1+ s))

(define-condition bad-input (error) ((value :initarg :value :type integer)))

(defun condition-initarg-type () (error 'bad-input :value "x"))
