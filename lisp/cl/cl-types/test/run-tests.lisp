;;;; run-tests.lisp: regression tests for the core, on any implementation.
;;;;
;;;;   sbcl --non-interactive --load test/run-tests.lisp
;;;;   ccl --batch --load test/run-tests.lisp --eval '(quit)'
;;;;
;;;; Checks that test/cases.lisp gives exactly the diagnostics below (case,
;;;; severity, the text pointed at) with the default client, and a few hints.

(defpackage #:cl-types/test (:use #:cl) (:export #:run-tests))
(in-package #:cl-types/test)

(defvar *here* (directory-namestring (or *load-truename* *compile-file-truename*)))
(unless (find-package "CL-TYPES") (load (merge-pathnames "../load.lisp" *here*)))

(defparameter *expected*
  '

(("constant-to-car" "type-error" "\"abc\"") ("declared-argument" "type-error" "s")
 ("let-inferred" "type-error" "name") ("across-functions" "type-error" "(returns-a-string)")
 ("declaimed-ftype-call" "type-error" "42") ("too-many-arguments" "type-error" "(gethash 1 h 2 3)")
 ("too-few-arguments" "type-error" "(cons 1)") ("unknown-keyword" "type-error" ":foo")
 ("odd-keywords" "type-error" "(parse-integer \"12\" :start)")
 ("keyword-argument-type" "type-error" "\"ten\"") ("narrowed-then-misused" "type-error" "x")
 ("typecase-narrowing" "type-error" "x") ("the-mismatch" "type-error" "\"a\"")
 ("setq-declared" "type-error" "\"a\"") ("let-declared-init" "type-error" "\"a\"")
 ("*count*" "type-error" "\"zero\"")
 ("returns-fixnum" "type-error" "(defun returns-fixnum () \"not a fixnum\")")
 ("maybe-nil" "type-warning" "s") ("aref-on-list" "type-error" "'(1 2)")
 ("dotimes-variable" "type-error" "i") ("dolist-over-string" "type-error" "\"abc\"")
 ("local-function-arity" "type-error" "(f 1 2)") ("through-user-macro" "type-error" "\"a\"")
 ("if-branches-join" "type-warning" "(if c \"a\" 2)") ("string=-number" "type-error" "1")
 ("format-destination" "type-error" "42") ("inside-handler-case" "type-error" "\"a\"")
 ("inside-destructuring-bind" "type-error" "a") ("symbol-name-of-string" "type-error" "\"foo\"")
 ("nested-call" "type-error" "(1+ 2)") ("when-narrowing" "type-error" "x")
 ("and-narrowing" "type-error" "x") ("and-narrowing" "type-error" "y")
 ("undefined-function-call" "type-warning" "(no-such-function 1)")
 ("struct-accessor-on-string" "type-error" "\"no\"") ("struct-slot-type" "type-error" "\"a\"")
 ("struct-unknown-slot" "type-error" ":z") ("initarg-type" "type-error" "3")
 ("unknown-initarg" "type-warning" ":nmae") ("class-accessor-on-number" "type-error" "5")
 ("no-method-applies" "type-error" "42") ("shout" "type-error" "s")
 ("condition-initarg-type" "type-error" "\"x\"")))

(defvar *failures* 0)

(defun check (name ok &optional detail)
  (format t "~&~:[FAIL~;PASS~] ~a~@[: ~a~]~%" ok name (unless ok detail))
  (unless ok (incf *failures*)))

(defun case-at (items pos)
  (let ((it (find-if (lambda (it) (and (<= (second it) pos) (< pos (third it)))) items)))
    (and it (string-downcase (symbol-name (second (first it)))))))

(defun run-cases ()
  (let ((text (cl-types::read-file-text (merge-pathnames "cases.lisp" *here*))))
    (multiple-value-bind (items problems map) (cl-types:read-source text)
      (unwind-protect
           (let* ((diags (cl-types:check-items items map text))
                  (got (mapcar (lambda (d)
                                 (list (case-at items (cl-types:diagnostic-start d))
                                       (string-downcase (symbol-name (cl-types:diagnostic-severity d)))
                                       (subseq text (cl-types:diagnostic-start d) (cl-types:diagnostic-end d))))
                               diags)))
             (check "cases.lisp reads cleanly" (null problems) problems)
             (dolist (e *expected*)
               (check (format nil "~a: ~a at ~s" (first e) (second e) (third e))
                      (member e got :test #'equal)))
             (check "nothing unexpected" (subsetp got *expected* :test #'equal)
                    (set-difference got *expected* :test #'equal)))
        nil))))

(defun hint-labels (text)
  (multiple-value-bind (diags hints) (cl-types:check-string text :hints t)
    (declare (ignore diags))
    (mapcar (lambda (h) (list (cl-types:hint-kind h) (cl-types:hint-start h) (cl-types:hint-label h)))
            hints)))

(defun stringish (label) (member label '("string" "simple-string") :test #'string=))

(defun run-hints ()
  (let* ((text "(defun label (p) (declare (symbol p)) (string-upcase (symbol-name p)))")
         (hs (hint-labels text)))
    (check "→ after the lambda list"
           (find-if (lambda (h) (and (eq (first h) :return) (= (second h) (1+ (search ")" text)))
                                     (stringish (third h))))
                    hs)
           hs)
    (check "signature for the line above"
           (find-if (lambda (h) (and (eq (first h) :signature) (search "(symbol) → " (third h)))) hs) hs))
  (let* ((text "(defun f () (let ((name (symbol-name 'x)) (n 0)) (list name n)))")
         (hs (hint-labels text)))
    (check "∈ after a LET variable"
           (find-if (lambda (h) (and (eq (first h) :bind) (= (second h) (+ (search "name" text) 4))
                                     (stringish (third h))))
                    hs)
           hs)))

(defun run-store ()
  "A signature learned from one buffer is used in another, and changing it
asks for the other buffer to be checked again."
  (cl-types:reset-store)
  (cl-types:check-string "(defun cl-types-test-helper () \"s\")" :buffer-id "a")
  (let ((diags (cl-types:check-string "(defun user () (char-code (cl-types-test-helper)))" :buffer-id "b")))
    (check "a result from another buffer is checked"
           (and (= 1 (length diags)) (search "char-code" (cl-types:diagnostic-message (first diags))))
           (mapcar #'cl-types:diagnostic-message diags)))
  (multiple-value-bind (d h p stale)
      (cl-types:check-string "(defun cl-types-test-helper () #\\c)" :buffer-id "a")
    (declare (ignore d h p))
    (check "changing it asks for the caller's buffer" (equal stale '("b")) stale))
  (check "the caller is clean after that"
         (null (cl-types:check-string "(defun user () (char-code (cl-types-test-helper)))" :buffer-id "b")))
  (cl-types:reset-store))

(defun run-conditions ()
  (let ((text "(define-condition config-missing (error) ())
(defun read-config (path) (with-open-file (s path) (read s)))
(defun load-config (path) (if (probe-file path) (read-config path) (error 'config-missing)))
(defun safe-load (path) (handler-case (load-config path) (file-error () nil)))
(defun handler (path) (load-config path))
(defun quiet (s) (ignore-errors (parse-integer s)))"))
    (multiple-value-bind (diags hints) (cl-types:check-string text :hints t :boundaries '("handler"))
      (flet ((signals-at (name)
               (let ((pos (search (format nil "(defun ~a" name) text)))
                 (find-if (lambda (h) (and (eq (cl-types:hint-kind h) :signals)
                                           (< pos (cl-types:hint-start h) (+ pos 40))))
                          hints))))
        (check "signals: read-config can let out end-of-file and more"
               (let ((h (signals-at "read-config"))) (and h (search "+2" (cl-types:hint-label h)))))
        (check "signals: load-config adds its own condition"
               (let ((h (signals-at "load-config"))) (and h (search "config-missing +3" (cl-types:hint-label h)))))
        (check "signals: handler-case takes file-error off" 
               (let ((h (signals-at "safe-load"))) (and h (search "+2" (cl-types:hint-label h)))))
        (check "signals: ignore-errors lets nothing out" (null (signals-at "quiet")))
        (check "signals: a boundary that lets an error out is reported"
               (find-if (lambda (d) (search "handler doesn't handle" (cl-types:diagnostic-message d))) diags)
               (mapcar #'cl-types:diagnostic-message diags))))))

(defun run-tests ()
  (setf *failures* 0)
  (format t "~&cl-types tests on ~a ~a, client ~a~%" (lisp-implementation-type) (lisp-implementation-version)
          (class-name (class-of (cl-types:make-default-client))))
  (run-cases)
  (run-hints)
  (run-store)
  (run-conditions)
  (format t "~&~d failure~:p~%" *failures*)
  (zerop *failures*))

(unless (run-tests)
  #+sbcl (sb-ext:exit :code 1) #+ccl (ccl:quit 1))
