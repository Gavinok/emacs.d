;;; sly-affected-tests-test.el --- Tests for sly-affected-tests  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Reuses the fake connection of sly-flymake-test.el.  The
;; `sly-flymake-test-affected-sbcl-*' tests run the exact forms Emacs would
;; send in a real SBCL (skipped when sbcl isn't on PATH).  FiveAM itself is
;; not needed: they load a small stand-in package named IT.BESE.FIVEAM with
;; the handful of functions and classes the adapter uses, so the adapter
;; matches what FiveAM was believed to provide, not FiveAM itself.  The
;; framework-independent parts (source text, xref walk, recording, snapshot)
;; are exercised for real.
;;
;; Run:
;;   emacsclient --eval '(progn (load "/path/to/sly-affected-tests-test.el") (ert-run-tests-batch "^sly-flymake-test"))'

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (load (expand-file-name "sly-flymake-test" dir) nil t)
  (load (expand-file-name "sly-affected-tests" dir) nil t))

(defvar sly-affected-tests-test--messages nil)
(defvar sly-compilation-finished-hook)
(defvar slime-compilation-finished-hook)
(defvar sly-net-process-close-hooks)
(defvar slime-net-process-close-hooks)

(defmacro sly-affected-tests-test--env (&rest body)
  "Run BODY against the fake Lisp with clean state, hooks and no timers."
  (declare (indent 0))
  `(let ((sly-affected-tests--running nil)
         (sly-affected-tests--in-flight nil)
         (sly-affected-tests--watchdog nil)
         (sly-affected-tests--wait-timer nil)
         (sly-affected-tests--compiles 0)
         (sly-affected-tests--auto-timer nil)
         (sly-affected-tests-timeout nil)
         (sly-affected-tests-last-result nil)
         (sly-affected-tests-show-passes nil)
         (sly-compilation-finished-hook nil)
         (slime-compilation-finished-hook nil)
         (sly-net-process-close-hooks nil)
         (slime-net-process-close-hooks nil)
         (sly-affected-tests-test--messages nil))
     (sly-flymake-test--with-fake-lisp
       (cl-letf (((symbol-function 'message)
                  (lambda (fmt &rest args)
                    (push (apply #'format fmt args) sly-affected-tests-test--messages)))
                 ((symbol-function 'display-buffer) (lambda (&rest _) nil)))
         (unwind-protect (progn ,@body)
           (sly-affected-tests--finish)
           (when-let* ((b (get-buffer "*sly-affected-tests*"))) (kill-buffer b)))))))

(defun sly-affected-tests-test--no-hooks-p ()
  "Non-nil if no hook of ours is left on."
  (not (cl-some (lambda (hook)
                  (cl-some (lambda (fn) (memq fn (symbol-value hook)))
                           '(sly-affected-tests--count-compile sly-affected-tests--after-compile
                             sly-affected-tests--connection-closed)))
                '(sly-compilation-finished-hook slime-compilation-finished-hook
                  sly-net-process-close-hooks slime-net-process-close-hooks))))

(defun sly-affected-tests-test--lisp-mode ()
  "Turn the buffer into a Lisp buffer without running the user's mode hooks."
  (let ((delay-mode-hooks t)) (lisp-mode)))

(defun sly-affected-tests-test--symbols (form)
  "All the symbols in FORM."
  (cond ((consp form) (append (sly-affected-tests-test--symbols (car form))
                              (sly-affected-tests-test--symbols (cdr form))))
        ((and form (symbolp form)) (list form))))

(defun sly-affected-tests-test--exec-form-p (form)
  "Non-nil if FORM calls EXECUTE."
  (string-match-p "\"EXECUTE\"" (prin1-to-string form)))

;;;; The form sent to the Lisp

(ert-deftest sly-flymake-test-affected-call-form-is-guarded-and-qualified ()
  (let* ((sly-affected-tests-packages '("DEMO"))
         (form (sly-affected-tests--call "PLAN"))
         (bare (cl-remove-if (lambda (s) (or (keywordp s) (eq s 'quote) (string-match-p ":" (symbol-name s))))
                             (sly-affected-tests-test--symbols form))))
    ;; The guard's lambda goes as text (see `sly-cl-forms-guard').
    (should (string-match-p "(serious-condition (e)" (prin1-to-string form)))
    (should (string-match-p ":sbcl" (prin1-to-string form)))
    (should (string-match-p "SLYNK-AFFECTED-TESTS" (prin1-to-string form)))
    ;; The remote form is read in the user's package: nothing may be bare.
    (should-not bare)))

(ert-deftest sly-flymake-test-affected-call-form-qualifies-arguments ()
  (let ((sly-affected-tests-packages nil))
    (should (eq (sly-affected-tests--quote nil) 'cl:nil))
    (should (equal (sly-affected-tests--quote '("A")) '(cl:quote ("A"))))
    (should-not (cl-remove-if (lambda (s) (or (keywordp s) (eq s 'quote) (string-match-p ":" (symbol-name s))))
                              (sly-affected-tests-test--symbols
                               (sly-affected-tests--call "EXECUTE" (sly-affected-tests--quote nil)))))))

(ert-deftest sly-flymake-test-affected-short-names ()
  (should (equal (sly-affected-tests--short "DEMO::ADD") "ADD"))
  (should (equal (sly-affected-tests--short "(METHOD DEMO:AREA (DEMO:CIRCLE))")
                 "(METHOD AREA (CIRCLE))"))
  (should (equal (sly-affected-tests--names '("A::B" "C" "D" "E" "F" "G"))
                 "B, C, D and 3 more")))

;;;; Running

(ert-deftest sly-flymake-test-affected-run-plans-then-executes ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (should sly-affected-tests--running)
    (should (= 1 (length sly-flymake-test--requests)))
    (should (string-match-p "\"PLAN\"" (prin1-to-string (car (car sly-flymake-test--requests)))))
    (sly-flymake-test--answer
     '(:ok (:state :ok :changed ("DEMO::ADD") :tests ("DEMO::T-ADD") :stale nil)))
    (should (= 2 (length sly-flymake-test--requests)))
    (let ((form (car (car sly-flymake-test--requests))))
      (should (sly-affected-tests-test--exec-form-p form))
      (should (string-match-p "(cl:quote (\"DEMO::T-ADD\"))" (prin1-to-string form))))
    (sly-flymake-test--answer
     '(:ok (:results ((:name "DEMO::T-ADD" :status :passed :reasons nil)) :ms 12)))
    (should-not sly-affected-tests--running)
    (should (sly-affected-tests-test--no-hooks-p))
    (should (equal (plist-get sly-affected-tests-last-result :ms) 12))
    (should (string-match-p "Changed ADD: ran 1 test, all passed" (car sly-affected-tests-test--messages)))
    ;; All passed: no pop-up buffer content beyond the summary, but it exists.
    (with-current-buffer "*sly-affected-tests*"
      (should (string-match-p "PASS T-ADD" (buffer-string))))))

(ert-deftest sly-flymake-test-affected-failures-are-listed-first ()
  (sly-affected-tests-test--env
    (let (shown)
      (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) (setq shown t))))
        (sly-affected-tests--report
         '(:results ((:name "P::OK" :status :passed)
                     (:name "P::BAD" :status :failed :reasons ("(= 1 2)"))
                     (:name "P::ERR" :status :error :reasons ("boom")))
           :ms 3)
         "Changed X" 0))
      (should shown)
      (with-current-buffer "*sly-affected-tests*"
        (goto-char (point-min))
        (should (< (search-forward "FAILED BAD") (search-forward "PASS OK")))
        (goto-char (point-min))
        (should (search-forward "boom" nil t)))
      (should (string-match-p "2 failed: BAD, ERR" (car sly-affected-tests-test--messages))))))

(ert-deftest sly-flymake-test-affected-first-run-runs-everything ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (sly-flymake-test--answer '(:ok (:state :first-run :tests 4)))
    (should (string-match-p "\"RUN-ALL\"" (prin1-to-string (car (car sly-flymake-test--requests)))))
    (sly-flymake-test--answer '(:ok (:results ((:name "A::T" :status :passed)) :ms 1)))
    (should-not sly-affected-tests--running)
    (should (string-match-p "All tests: ran 1 test" (car sly-affected-tests-test--messages)))))

(ert-deftest sly-flymake-test-affected-nothing-changed ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (sly-flymake-test--answer '(:ok (:state :ok :changed nil :tests nil :stale nil)))
    (should-not sly-affected-tests--running)
    (should (= 1 (length sly-flymake-test--requests)))
    (should (string-match-p "Nothing changed" (car sly-affected-tests-test--messages)))))

(ert-deftest sly-flymake-test-affected-no-test-reaches-change ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (sly-flymake-test--answer '(:ok (:state :ok :changed ("D::F") :tests nil :stale nil)))
    ;; Still asks the Lisp to run nothing, so the snapshot moves on.
    (should (sly-affected-tests-test--exec-form-p (car (car sly-flymake-test--requests))))
    (sly-flymake-test--answer '(:ok (:results nil :ms 0)))
    (should-not sly-affected-tests--running)
    (should (string-match-p "no test reaches it" (car sly-affected-tests-test--messages)))))

(ert-deftest sly-flymake-test-affected-unknown-state-ends-run ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (sly-flymake-test--answer '(:ok (:state :bogus)))
    (should-not sly-affected-tests--running)
    (should (string-match-p "Unexpected answer" (car sly-affected-tests-test--messages)))))

(ert-deftest sly-flymake-test-affected-failed-reply-ends-run ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (sly-flymake-test--answer '(:ok (:failed "Fiveam isn't loaded in this Lisp")))
    (should-not sly-affected-tests--running)
    (should (sly-affected-tests-test--no-hooks-p))
    (should (string-match-p "isn't loaded" (car sly-affected-tests-test--messages)))))

(ert-deftest sly-flymake-test-affected-abort-ends-run ()
  "An aborted request (debugger, stack exhaustion) must not leave the run busy."
  (sly-affected-tests-test--env
    (sly-affected-tests-run-all)
    (should sly-affected-tests--running)
    (sly-flymake-test--answer '(:abort "Control stack exhausted"))
    (should-not sly-affected-tests--running)
    (should-not sly-affected-tests--in-flight)
    (should (string-match-p "aborted.*Control stack" (car sly-affected-tests-test--messages)))
    ;; and a new run can start
    (sly-affected-tests-run-all)
    (should sly-affected-tests--running)))

(ert-deftest sly-flymake-test-affected-second-run-while-busy-is-ignored ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (sly-affected-tests-run)
    (should (= 1 (length sly-flymake-test--requests)))
    (should (string-match-p "already running" (car sly-affected-tests-test--messages)))))

(ert-deftest sly-flymake-test-affected-not-connected-is-an-error ()
  (sly-affected-tests-test--env
    (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () nil)))
      (should-error (sly-affected-tests-run) :type 'user-error)
      (should-not sly-affected-tests--running)
      (should (sly-affected-tests-test--no-hooks-p)))))

(ert-deftest sly-flymake-test-affected-watchdog-gives-up-and-ignores-late-reply ()
  (sly-affected-tests-test--env
    (let ((sly-affected-tests-timeout 5) fn)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat f &rest args) (setq fn (cons f args)) 'fake-timer))
                ((symbol-function 'cancel-timer) #'ignore))
        (sly-affected-tests-run)
        (should fn)
        (apply (car fn) (cdr fn))
        (should-not sly-affected-tests--running)
        (should (string-match-p "No reply from the Lisp after 5s" (car sly-affected-tests-test--messages)))
        ;; the Lisp answers anyway: nothing happens
        (sly-flymake-test--answer '(:ok (:state :first-run :tests 1)))
        (should (= 1 (length sly-flymake-test--requests)))
        (should-not sly-affected-tests--running)))))

(ert-deftest sly-flymake-test-affected-connection-close-ends-run ()
  (sly-affected-tests-test--env
    (sly-affected-tests-run)
    (should (memq #'sly-affected-tests--connection-closed sly-net-process-close-hooks))
    (run-hook-with-args 'sly-net-process-close-hooks nil)
    (should-not sly-affected-tests--running)
    (should (sly-affected-tests-test--no-hooks-p))
    ;; the reply of the dead connection is ignored
    (sly-flymake-test--answer '(:ok (:state :first-run :tests 1)))
    (should (= 1 (length sly-flymake-test--requests)))))

;;;; Recompiling callers

(ert-deftest sly-flymake-test-affected-goto-definition ()
  (with-temp-buffer
    (sly-affected-tests-test--lisp-mode)
    (insert "(defun a ()\n  1)\n\n(defmacro b (x)\n  `(foo ,x))\n\n(defun c () 2)\n")
    (let ((start (save-excursion (goto-char (point-min))
                                 (search-forward "(defmacro")
                                 (match-beginning 0))))
      ;; at the opening paren, inside the form, and with a stale position
      (dolist (pos (list start (+ start 12) (point-max) 1))
        (goto-char (point-min))
        (should (sly-affected-tests--goto-definition pos "DEMO::B"))
        (should (looking-at "(defmacro b")))
      (should-not (sly-affected-tests--goto-definition start "DEMO::NOPE")))))

(ert-deftest sly-flymake-test-affected-recompile-starts-compiles-and-waits ()
  (sly-affected-tests-test--env
    (let (compiled (buf (generate-new-buffer " *slyfly-rc*")))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (sly-affected-tests-test--lisp-mode)
              (insert "(defun a () 1)\n\n(defun caller (x)\n  (twice x))\n"))
            (cl-letf (((symbol-function 'sly-compile-region)
                       (lambda (s e) (push (with-current-buffer buf (buffer-substring s e)) compiled))))
              (let ((n (sly-affected-tests--recompile
                        `((:name "DEMO::CALLER" :buffer ,(buffer-name buf) :position 17)))))
                (should (= n 1))
                (should (equal compiled '("(defun caller (x)\n  (twice x))")))
                (should (memq #'sly-affected-tests--count-compile sly-compilation-finished-hook))
                ;; the wait: nothing until the compilation reports finished
                (let (tick done)
                  (cl-letf (((symbol-function 'run-with-timer)
                             (lambda (_a _b f &rest _) (setq tick f) 'fake-timer))
                            ((symbol-function 'cancel-timer) #'ignore))
                    (setq sly-affected-tests--running t)
                    (sly-affected-tests--wait-for-compiles n (lambda () (setq done t)))
                    (funcall tick)
                    (should-not done)
                    (run-hooks 'sly-compilation-finished-hook)
                    (funcall tick)
                    (should done)
                    (should (sly-affected-tests-test--no-hooks-p)))))))
        (kill-buffer buf)))))

(ert-deftest sly-flymake-test-affected-recompile-nothing-found-leaves-no-hook ()
  (sly-affected-tests-test--env
    (should (= 0 (sly-affected-tests--recompile '((:name "X::Y" :buffer "no-such-buffer-slyfly")))))
    (should (sly-affected-tests-test--no-hooks-p))
    (let (ran)
      (sly-affected-tests--wait-for-compiles 0 (lambda () (setq ran t)))
      (should ran))))

(ert-deftest sly-flymake-test-affected-stale-callers-recompiled-before-execute ()
  (sly-affected-tests-test--env
    (let ((buf (generate-new-buffer " *slyfly-rc2*")) compiled tick)
      (unwind-protect
          (progn
            (with-current-buffer buf (sly-affected-tests-test--lisp-mode) (insert "(defun caller (x)\n  (twice x))\n"))
            (cl-letf (((symbol-function 'sly-compile-region)
                       (lambda (s e) (push (cons s e) compiled)))
                      ((symbol-function 'run-with-timer)
                       (lambda (_a _b f &rest _) (setq tick f) 'fake-timer))
                      ((symbol-function 'cancel-timer) #'ignore))
              (sly-affected-tests-run)
              (sly-flymake-test--answer
               `(:ok (:state :ok :changed ("D::TWICE") :tests ("D::T-X")
                      :stale ((:name "D::CALLER" :buffer ,(buffer-name buf) :position 1)))))
              (should (= 1 (length compiled)))
              ;; not executed until the compile is done
              (should-not (sly-affected-tests-test--exec-form-p (car (car sly-flymake-test--requests))))
              (run-hooks 'sly-compilation-finished-hook)
              (funcall tick)
              (should (sly-affected-tests-test--exec-form-p (car (car sly-flymake-test--requests))))
              (sly-flymake-test--answer '(:ok (:results ((:name "D::T-X" :status :passed)) :ms 2)))
              (should (string-match-p "after recompiling 1 caller" (car sly-affected-tests-test--messages)))
              (should-not sly-affected-tests--running)
              (should (sly-affected-tests-test--no-hooks-p))))
        (kill-buffer buf)))))

;;;; Auto mode and sly-sync-marks

(ert-deftest sly-flymake-test-affected-auto-mode-off-removes-hooks-and-timer ()
  (let ((sly-compilation-finished-hook nil) (slime-compilation-finished-hook nil)
        (sly-affected-tests--auto-timer nil))
    (unwind-protect
        (progn
          (sly-affected-tests-auto-mode 1)
          (should (memq #'sly-affected-tests--after-compile sly-compilation-finished-hook))
          (let ((sly-affected-tests--running nil))
            (sly-affected-tests--after-compile))
          (should (timerp sly-affected-tests--auto-timer))
          (sly-affected-tests-auto-mode -1)
          (should-not sly-affected-tests--auto-timer)
          (should-not (memq #'sly-affected-tests--after-compile sly-compilation-finished-hook))
          (should-not (memq #'sly-affected-tests--after-compile slime-compilation-finished-hook)))
      (sly-affected-tests-auto-mode -1)
      (when (timerp sly-affected-tests--auto-timer) (cancel-timer sly-affected-tests--auto-timer)))))

(ert-deftest sly-flymake-test-affected-auto-run-needs-a-lisp ()
  (sly-affected-tests-test--env
    (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () nil)))
      (sly-affected-tests--auto-run)
      (should-not sly-affected-tests--running))))

(ert-deftest sly-flymake-test-affected-sync-marks-action ()
  (let ((entry (assoc "Run affected tests" sly-sync-marks-actions)))
    (should entry)
    (should (eq (nth 1 entry) #'sly-affected-tests-action-run))
    (should (eq (lookup-key sly-sync-marks-embark-map "T") #'sly-affected-tests-action-run))
    (should (= 1 (cl-count "Run affected tests" sly-sync-marks-actions :key #'car :test #'equal)))
    ;; Offered on any definition, and called with the overlay like the others.
    (should (funcall (nth 2 entry) nil))
    (sly-affected-tests-test--env
      (funcall (nth 1 entry) 'an-overlay)
      (should sly-affected-tests--running)
      (should (string-match-p "\"PLAN\"" (prin1-to-string (car (car sly-flymake-test--requests))))))))

;;;; Against a real SBCL

(defconst sly-affected-tests-test--fake-fiveam "
(defpackage \"IT.BESE.FIVEAM\" (:use :cl))
(in-package \"IT.BESE.FIVEAM\")
(defvar *test* (make-hash-table))
(defvar *test-dribble* nil) (defvar *on-error* nil) (defvar *on-failure* nil)
(defvar *results* nil)
(defclass test-case () ((test-lambda :initarg :test-lambda)))
(defclass test-passed () ())
(defclass test-skipped () ())
(defclass test-failure () ((reason :initarg :reason)))
(defclass unexpected-test-failure (test-failure) ())
(defun get-test (name) (gethash name *test*))
(defun test-names () (loop for k being the hash-keys of *test* collect k))
(defun run (name)
  (let ((*results* nil))
    (handler-case (funcall (slot-value (get-test name) 'test-lambda))
      (error (e) (push (make-instance 'unexpected-test-failure :reason e) *results*)))
    (or *results* (list (make-instance 'test-passed)))))
(defmacro is (form)
  `(unless ,form (push (make-instance 'test-failure :reason ',form) *results*)))
(defmacro def-test (name &body body)
  (let ((fn (intern (concatenate (quote string) \"%TEST-\" (symbol-name name)))))
    `(progn (defun ,fn () ,@body)
            (setf (gethash ',name *test*)
                  (make-instance 'test-case :test-lambda (function ,fn))))))
")

(defconst sly-affected-tests-test--demo "
(defpackage \"DEMO\" (:use :cl) (:import-from \"IT.BESE.FIVEAM\" \"DEF-TEST\" \"IS\"))
(in-package \"DEMO\")
(defun add (a b)
  @ADD@)
(defmacro twice (x) `(* 2 ,x))
(defun use-twice (n) (twice n))
(defun other () 7)
(defvar *table* (list 'add))
(def-test t-add (is (= 3 (add 1 2))))
(def-test t-twice (is (= 6 (use-twice 3))))
(def-test t-computed (is (= 3 (funcall (car *table*) 1 2))))
(def-test t-other (is (= 7 (other))))
")

(defmacro sly-affected-tests-test--with-sbcl (&rest body)
  "Run BODY with `dir' a temp directory and the Lisp side compiled there."
  (declare (indent 0))
  `(sly-flymake-test--with-sbcl
     (let ((dir (make-temp-file "slyfly-at" t)))
       (unwind-protect
           (let ((sly-affected-tests-packages nil))
             ,@body)
         (delete-directory dir t)))))

(defun sly-affected-tests-test--write (dir name text)
  "Write TEXT to NAME in DIR, return the path."
  (let ((path (expand-file-name name dir)))
    (with-temp-file path (insert text))
    path))

(defun sly-affected-tests-test--demo (dir name add)
  "Write a demo version NAME to DIR whose ADD is the expression ADD."
  (sly-affected-tests-test--write
   dir name (replace-regexp-in-string "@ADD@" add sly-affected-tests-test--demo t t)))

(defun sly-affected-tests-test--lisp (expr)
  "A form that loads the Lisp side, then evaluates the Lisp text EXPR inside it."
  `(cl:progn
     ,(sly-affected-tests--call "STATUS")
     (cl:let ((cl:*package* (cl:find-package "SLYNK-AFFECTED-TESTS")))
       (cl:eval (cl:read-from-string ,expr)))))

(ert-deftest sly-flymake-test-affected-sbcl-plan-without-fiveam-is-failed ()
  (sly-affected-tests-test--with-sbcl
    (let ((r (sly-flymake-test--run-in-sbcl (sly-affected-tests--call "PLAN"))))
      (should (string-match-p "isn't loaded" (plist-get r :failed))))
    (let ((r (sly-flymake-test--run-in-sbcl (sly-affected-tests--call "NO-SUCH-FUNCTION"))))
      (should (string-match-p "no function NO-SUCH-FUNCTION" (plist-get r :failed))))
    (let ((r (sly-flymake-test--run-in-sbcl
              (sly-affected-tests--call "PLAN")
              "(cl:let ((cl:*features* (cl:remove :sbcl cl:*features*))) ~A)")))
      (should (string-match-p "needs SBCL" (plist-get r :failed))))))

(ert-deftest sly-flymake-test-affected-sbcl-source-text-and-names ()
  (sly-affected-tests-test--with-sbcl
    (let ((r (sly-flymake-test--run-in-sbcl
              (sly-affected-tests-test--lisp
               "(list (stem \"DEMO/TESTS\") (stem \"DEMO.TESTS\") (stem \"DEMO-TEST\") (stem \"DEMO\")
                     (squeeze \"(a   b
                              c)\")
                     (subseq \"(a \\\"x)\\\" #\\\\) b) c\" 0 (form-end \"(a \\\"x)\\\" #\\\\) b) c\" 0))
                     (subseq \"; hi
 (a #| ) |# b) z\" 0 (datum-end \"; hi
 (a #| ) |# b) z\" (skip-blank \"; hi
 (a #| ) |# b) z\" 0)))
                     (sname (quote cl-user::foo)) (sname :bar)
                     (let ((s (read-name \"CL-USER::FOO\"))) (and s (symbol-name s))) (read-name \"NO-SUCH-PKG::X\") (read-name \"(1)\"))"))))
      (should (equal r '("DEMO" "DEMO" "DEMO" "DEMO" "(a b c)"
                         "(a \"x)\" #\\) b)" "; hi\n (a #| ) |# b)"
                         "COMMON-LISP-USER::FOO" ":BAR" "FOO" nil nil))))))

(ert-deftest sly-flymake-test-affected-sbcl-finds-affected-tests ()
  "Plan, run, edit, plan again: whitespace is no change, a real edit reaches its tests."
  (sly-affected-tests-test--with-sbcl
    (let* ((fake (sly-affected-tests-test--write dir "fake.lisp" sly-affected-tests-test--fake-fiveam))
           (v1 (sly-affected-tests-test--demo dir "v1.lisp" "(+ a b)"))
           (v2 (sly-affected-tests-test--demo dir "v2.lisp" "(+   a
     b)"))
           (v3 (sly-affected-tests-test--demo dir "v3.lisp" "(+ a b 0)"))
           (plan (sly-affected-tests--call "PLAN"))
           (r (sly-flymake-test--run-in-sbcl
               `(cl:list
                 (cl:progn (cl:load ,fake) (cl:load ,v1) cl:nil)
                 ,plan
                 ,(sly-affected-tests--call "RUN-ALL")
                 ,plan
                 (cl:progn (cl:load ,v2) cl:nil)
                 ,plan
                 (cl:progn (cl:load ,v3) cl:nil)
                 ,plan
                 ,(sly-affected-tests--call "EXECUTE" '(cl:quote ("DEMO::T-ADD" "DEMO::T-COMPUTED")))
                 ,plan
                 ,(sly-affected-tests--call "STATUS")))))
      (should (equal (cl-subseq (nth 1 r) 0 2) '(:state :first-run)))
      (should (= 4 (plist-get (nth 1 r) :tests)))
      (let ((all (plist-get (nth 2 r) :results)))
        (should (= 4 (length all)))
        (should (cl-every (lambda (x) (eq (plist-get x :status) :passed)) all))
        (should (plist-get (car all) :location)))
      ;; nothing changed after the full run
      (should (equal (plist-get (nth 3 r) :changed) nil))
      (should (eq (plist-get (nth 3 r) :state) :ok))
      ;; re-indented ADD: same text once whitespace is squeezed
      (should (equal (plist-get (nth 5 r) :changed) nil))
      ;; real edit: ADD changed; its direct caller's test and the funcall-by-name test
      (should (equal (plist-get (nth 7 r) :changed) '("DEMO::ADD")))
      (should (equal (plist-get (nth 7 r) :tests) '("DEMO::T-ADD" "DEMO::T-COMPUTED")))
      ;; executing took a snapshot
      (let ((done (plist-get (nth 8 r) :results)))
        (should (equal (mapcar (lambda (x) (plist-get x :name)) done)
                       '("DEMO::T-ADD" "DEMO::T-COMPUTED"))))
      (should (equal (plist-get (nth 9 r) :changed) nil))
      (should (eq (plist-get (nth 10 r) :recorded) t)))))

(ert-deftest sly-flymake-test-affected-sbcl-macro-change-reports-stale-callers ()
  (sly-affected-tests-test--with-sbcl
    (let* ((fake (sly-affected-tests-test--write dir "fake.lisp" sly-affected-tests-test--fake-fiveam))
           (v1 (sly-affected-tests-test--demo dir "v1.lisp" "(+ a b)"))
           (mac (sly-affected-tests-test--write
                 dir "mac.lisp"
                 "(in-package \"DEMO\")\n(defmacro twice (x) `(* 3 ,x))\n"))
           (plan (sly-affected-tests--call "PLAN"))
           (r (sly-flymake-test--run-in-sbcl
               `(cl:list
                 (cl:progn (cl:load ,fake) (cl:load ,v1) cl:nil)
                 ,(sly-affected-tests--call "RUN-ALL")
                 (cl:progn (cl:let ((cl:*error-output* (cl:make-broadcast-stream))) (cl:load ,mac)) cl:nil)
                 ,plan))))
      (let ((p (nth 3 r)))
        (should (equal (plist-get p :changed) '("DEMO::TWICE")))
        (should (equal (plist-get p :tests) '("DEMO::T-TWICE")))
        (should (equal (mapcar (lambda (l) (plist-get l :name)) (plist-get p :stale))
                       '("DEMO::USE-TWICE")))
        (should (equal (plist-get (car (plist-get p :stale)) :file) (file-truename v1)))))))

(ert-deftest sly-flymake-test-affected-sbcl-package-is-independent ()
  "Names from the plan read back in any package, so a different buffer package can't lose tests."
  (sly-affected-tests-test--with-sbcl
    (let* ((fake (sly-affected-tests-test--write dir "fake.lisp" sly-affected-tests-test--fake-fiveam))
           (v1 (sly-affected-tests-test--demo dir "v1.lisp" "(+ a b)"))
           (v3 (sly-affected-tests-test--demo dir "v3.lisp" "(+ a b 0)"))
           (plan (sly-affected-tests--call "PLAN"))
           (r (sly-flymake-test--run-in-sbcl
               `(cl:list
                 (cl:progn (cl:load ,fake) (cl:load ,v1) cl:nil)
                 ,(sly-affected-tests--call "RUN-ALL")
                 (cl:progn (cl:load ,v3) cl:nil)
                 ,plan
                 ;; execute in another package than the plan ran in
                 (cl:let ((cl:*package* (cl:find-package "KEYWORD")))
                   (cl:eval (cl:read-from-string
                             ,(prin1-to-string
                               (sly-affected-tests--call "EXECUTE" '(cl:quote ("DEMO::T-ADD")))))))))))
      (should (equal (plist-get (nth 3 r) :tests) '("DEMO::T-ADD" "DEMO::T-COMPUTED")))
      (should (equal (mapcar (lambda (x) (plist-get x :name)) (plist-get (nth 4 r) :results))
                     '("DEMO::T-ADD"))))))

(ert-deftest sly-flymake-test-affected-loc-file-translates-without-buffer ()
  (cl-letf (((symbol-function 'sly-flymake--emacs-filename) (lambda (f) (concat "/emacs" f))))
    (should (equal (sly-affected-tests--loc-file '(:file "/x.lisp")) "/emacs/x.lisp"))
    (should (equal (sly-affected-tests--loc-file '(:file "/x.lisp" :buffer "x.lisp")) "/x.lisp"))
    (should-not (sly-affected-tests--loc-file '(:position 1)))))

(provide 'sly-affected-tests-test)
;;; sly-affected-tests-test.el ends here
