;;;; slynk-types-fuzz.lisp: is what slynk-types says true?
;;;;
;;;; Makes random functions, most of them passing several values around, checks
;;;; them, runs them, and compares:
;;;;   * each value a function returned with the type inferred for it, and
;;;;   * each form reported as a :TYPE-ERROR, which claims that it can never work,
;;;;     with whether it ever returned.
;;;;
;;;; Run by `sly-flymake-test-sbcl-types-fuzz', or by hand, for longer:
;;;;   sbcl --load slynk-types.lisp --load slynk-types-fuzz.lisp \
;;;;        --eval '(print (slynk-types-fuzz:run 42 20000))' --quit

(defpackage #:slynk-types-fuzz
  (:use #:cl)
  (:export #:run))

(in-package #:slynk-types-fuzz)

(defvar *random*)
(defvar *variables* 0 "How many variables the function being made has.")
(defvar *blocks* '() "The blocks around the form being made.")
(defvar *callable* '() "The functions that can be called.")
(defvar *table* (let ((h (make-hash-table :test 'equal)))
                  (setf (gethash 1 h) "one" (gethash :k h) nil (gethash "abc" h) 3)
                  h))

(defun pick (list) (nth (random (length list) *random*) list))
(defun one-in (n) (zerop (random n *random*)))
(defun new-variable () (intern (format nil "V~d" (incf *variables*)) '#:slynk-types-fuzz))

(defun leaf (vars)
  (if (and vars (one-in 2))
      (pick vars)
      (pick '(0 1 7 -3 2.5 "abc" "" :k 'foo nil t #\a 3/2 '(1 2)))))

(defun random-form (depth vars name)
  "A form for the body of the function NAME, using VARS."
  (flet ((form (&optional (vars vars)) (random-form (1- depth) vars name))
         (new (n) (loop repeat n collect (new-variable))))
    (if (<= depth 0)
        (leaf vars)
        (ecase (random 42 *random*)
          ((0 1 2) `(values ,@(loop repeat (random 4 *random*) collect (form))))
          ((3 4) `(if ,(form) ,(form) ,(form)))
          (5 (let ((v (new-variable))) `(let ((,v ,(form))) ,(form (cons v vars)))))
          ((6 7 8 9)
           (let ((new (new (random 4 *random*))))
             `(multiple-value-bind ,new ,(form)
                ,@(when (one-in 3) (list (form (append new vars))))
                ,(form (append new vars)))))
          (10 `(nth-value ,(random 4 *random*) ,(form)))
          (11 `(multiple-value-list ,(form)))
          (12 `(return-from ,name ,(form)))
          (13 (let* ((b (new-variable)) (*blocks* (cons b *blocks*))) `(block ,b ,(form) ,(form))))
          (14 (if *blocks* `(return-from ,(pick *blocks*) ,(form)) (form)))
          (15 `(progn ,(form) ,(form)))
          (16 `(,(pick '(prog1 multiple-value-prog1 unwind-protect)) ,(form) ,(form)))
          (17 `(handler-case ,(form) (error () ,(form))))
          (18 (destructuring-bind (a b) (new 2)
                `(handler-case ,(form)
                   (error (c) c ,(form))
                   (:no-error (&optional ,a ,b &rest r) r ,(form (list* a b vars))))))
          (19 `(restart-case ,(if (one-in 2) (form) `(invoke-restart 'foo ,(leaf vars))) (foo (x) x ,(form))))
          (20 `(,(pick '(floor truncate round ceiling)) ,(form) ,@(when (one-in 2) (list (pick '(2 -3 2.5 3/2))))))
          (21 `(gethash ,(leaf vars) *table* ,@(when (one-in 2) (list (form)))))
          (22 `(parse-integer ,(pick '("12" "x" "")) :junk-allowed ,(pick '(t nil))))
          (23 (if vars `(progn (setq ,(pick vars) ,(form)) ,(form)) (form)))
          (24 (if vars `(progn (multiple-value-setq (,(pick vars) ,(pick vars)) ,(form)) ,(form)) (form)))
          ((25 26) (if *callable* `(,(pick *callable*) ,(form) ,(form)) (form)))
          (27 `(cond (,(form) ,(form)) (,(form)) (t ,(form))))
          (28 `(when ,(form) ,(form)))
          (29 (if vars
                  `(,(pick '(typecase etypecase)) ,(pick vars)
                    (integer ,(form)) (string ,(form)) (null ,(form)))
                  (form)))
          (30 `(the (values t ,(pick '(t (or integer null) list))) ,(form)))
          (31 (let ((v (new-variable)))
                `(loop for ,v in '(1 2) do ,(form (cons v vars))
                       ,@(when (one-in 2) `(finally (return ,(form)))))))
          ((32 33) `(,(pick '(1+ car length string-upcase symbol-name char-code abs reverse first)) ,(form)))
          (34 `(,(pick '(+ - * < = char nth cons eql)) ,(form) ,(form)))
          (35 (let ((v (new-variable)))
                `(let ((,v ,(form)))
                   (declare (type ,(pick '(integer string list (or null integer))) ,v))
                   ,(form (cons v vars)))))
          (36 (destructuring-bind (v w) (new 2)
                `(multiple-value-bind (,v ,w) ,(form)
                   (declare (type ,(pick '(integer string t list)) ,v)
                            (type ,(pick '(integer list (or null integer))) ,w))
                   ,(form (list* v w vars)))))
          ;; Each of these ends: it goes back at most once, or leaves.
          (38 `(loop ,(form) (when ,(form) (return ,(form))) (return ,(form))))
          (39 (let ((v (new-variable)))
                `(loop for ,v in '(1 2) ,(pick '(when unless)) ,(form (cons v vars))
                       ;; A type error in one that never runs would be
                       ;; reported for the whole LOOP, which does return.
                       ,@(ecase (random 3 *random*)
                           (0 `(,(pick '(collect return count)) ,(form (cons v vars))))
                           (1 `(append (list ,(form (cons v vars)))))
                           (2 `(,(pick '(maximize sum)) ,(pick '(7 2.5))))))))
          (40 (destructuring-bind (a b n) (new 3)
                `(let ((,n 0))
                   (tagbody ,(form) (when ,(form) (go ,b))
                      ,a ,(form) (when (> (incf ,n) 1) (go ,b)) (go ,a)
                      ,b ,(form)))))
          (41 (let ((b (new-variable)))
                `(block ,b (tagbody (when ,(form) (return-from ,b ,(form))) (return-from ,b ,(form))))))
          (37 `(the ,(pick '(integer (values integer string) (values list integer) string)) ,(form)))))))

(defun compiled (name body)
  (handler-bind ((warning #'muffle-warning))
    (let ((*error-output* (make-broadcast-stream)))
      (compile nil `(lambda (a b)
                      (declare (ignorable a b) (optimize (debug 0) (safety 3))
                               (sb-ext:muffle-conditions warning sb-ext:compiler-note))
                      (block ,name ,body))))))

(defun outcome (function args)
  "The list of values, or :FAILED."
  (handler-case (sb-ext:with-timeout 2 (multiple-value-list (apply function (copy-tree args))))
    (error () :failed)
    (sb-ext:timeout () :failed)))

(defvar *returned* nil)

(defun ever-returns-p (form name body all-args)
  "Does FORM, a part of BODY, return for any of ALL-ARGS?"
  (let ((*returned* nil)
        (function (compiled name (subst `(multiple-value-prog1 ,form (setf *returned* t)) form body :test #'eq))))
    (dolist (args all-args *returned*) (outcome function args))))

(defun fits-p (value type)
  (let ((type (slynk-types::base type)))
    (or (eq type slynk-types::+t+) (typep value (slynk-internals:unparse-type type)))))

(defun wrong-value (values sig)
  "The number of the first of VALUES that SIG is wrong about, or NIL.  One that
isn't there is NIL, so look past the end too."
  (loop for i from 0 to (max 3 (length values))
        unless (fits-p (nth i values)
                       (if (zerop i)
                           (slynk-types::sig-returns sig)
                           (slynk-types::other-value (slynk-types::sig-values sig) (1- i))))
          return i))

(defun check-one (name body all-args)
  "What is wrong with what the checker says about (DEFUN NAME (A B) BODY), as a
list, and how many claims were tested."
  (let* ((form `(defun ,name (a b) (declare (ignorable a b)) ,body))
         (slynk-types::*toplevel-mutated* (slynk-types::toplevel-mutated form))
         (slynk-types::*problems* '())
         (diags (progn (slynk-types::note-user-conses form) (slynk-types::check-defun-1 form)))
         (sig (gethash name slynk-types::*sigs*))
         (wrong (mapcar (lambda (p) (list :problem p)) slynk-types::*problems*))
         (claims 0))
    (setf (fdefinition name) (compiled name body))
    (dolist (args all-args)
      (let ((values (outcome name args)))
        (unless (eq values :failed)
          (incf claims)
          (let ((i (wrong-value values sig)))
            (when i (push (list :value i :of (cons name args) :is values :but-inferred
                                (slynk-types::result-string (slynk-types::sig-returns sig) (slynk-types::sig-values sig)))
                          wrong))))))
    (dolist (d diags)
      (let ((at (slynk-types::diag-context d)))
        ;; These two catch the error themselves, and return.
        (when (and (eq (slynk-types::diag-severity d) :type-error)
                   (consp at) (not (member (car at) '(handler-case restart-case))))
          (incf claims)
          (when (ever-returns-p at name body all-args)
            (push (list :returned at :but (slynk-types::diag-message d)) wrong)))))
    (values (and wrong (list :body body :wrong wrong)) claims)))

(defun run (seed count)
  "Try COUNT functions.  Returns (values mistakes number-of-claims-tested)."
  (let ((*random* (sb-ext:seed-random-state seed)) (*print-pretty* nil)
        (slynk-types:*strict* :pedantic) (slynk-types::*report-undefined* nil)
        (mistakes '()) (claims 0))
    (loop repeat (ceiling count 3)
          do (slynk-types:reset)
             (let ((*callable* '()))
               ;; Each can call those before it.
               (dolist (name '(f1 f2 f3))
                 (let ((*variables* 0) (*blocks* '()))
                   (multiple-value-bind (mistake n)
                       (check-one name (random-form (+ 2 (random 4 *random*)) '(a b) name)
                                  '((1 "abc") (nil nil) (:k 7) (2.5 (1 2)) ("" t)))
                     (incf claims n)
                     (if mistake (push mistake mistakes) (push name *callable*)))))))
    (values (nreverse mistakes) claims)))
