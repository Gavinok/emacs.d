;;; sly-flymake-test.el --- Tests for sly-flymake and sly-sync-marks  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Most tests stub the connection: `sly-dispatch-event' is replaced by a
;; function that records each request, and the test answers it by calling
;; the recorded continuation with (:ok ...) or (:abort ...), as SLY would.
;;
;; The `sly-flymake-test-sbcl-*' tests run the exact form Emacs would send
;; in a real SBCL (skipped when sbcl isn't on PATH).
;;
;; Run:
;;   emacsclient --eval '(progn (load "/path/to/sly-flymake-test.el") (ert-run-tests-batch "^sly-flymake-test"))'

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (load (expand-file-name "sly-flymake" dir) nil t)
  (load (expand-file-name "sly-sync-marks" dir) nil t)
  (load (expand-file-name "sly-flymake-hints" dir) nil t))

;;;; Fake connection

(defvar sly-flymake-test--conn nil "The fake connection process.")

(defvar sly-flymake-test--requests nil
  "Requests sent, newest first: (FORM PACKAGE THREAD CONTINUATION).")

;; Before the tests that bind them: SLY and SLIME may not be loaded, and a LET
;; above its DEFVAR binds lexically.
(defvar sly-compilation-finished-hook)
(defvar slime-compilation-finished-hook)
(defvar sly-transcript-stop-hook)
(defvar slime-transcript-stop-hook)
(defvar sly-connected-hook)
(defvar slime-connected-hook)
(defvar sly-net-process-close-hooks)
(defvar slime-net-process-close-hooks)

(defmacro sly-flymake-test--no-prompts (&rest body)
  "Run BODY with every minibuffer prompt turned into an error."
  (declare (indent 0))
  `(cl-letf (,@(mapcar (lambda (f) `((symbol-function ',f)
                                     (lambda (&rest _) (error "Unexpected prompt: %s" ',f))))
                       '(completing-read yes-or-no-p y-or-n-p read-string
                         read-from-minibuffer sly-read-symbol-name)))
     ,@body))

(defmacro sly-flymake-test--with-fake-lisp (&rest body)
  "Run BODY as if connected to a Lisp that answers only when told to."
  (declare (indent 0))
  `(let ((sly-flymake-test--requests nil)
         (sly-flymake-timeout nil)
         (sly-flymake-test--conn (make-pipe-process :name "slyfly-fake" :noquery t)))
     (sly-flymake-test--no-prompts
     (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () 'sly))
               ((symbol-function 'sly-flymake--connection) (lambda () sly-flymake-test--conn))
               ((symbol-function 'sly-current-package) (lambda () nil))
               ((symbol-function 'sly-dispatch-event)
                (lambda (event &rest _)
                  (pcase event
                    (`(:emacs-rex ,form ,package ,thread ,k)
                     (push (list form package thread k) sly-flymake-test--requests))
                    (_ (error "Unexpected event %S" event))))))
       (unwind-protect (progn ,@body)
         (delete-process sly-flymake-test--conn))))))

(defun sly-flymake-test--answer (reply &optional request)
  "Answer REQUEST (default: the newest) with REPLY, e.g. (:ok VALUE)."
  (funcall (nth 3 (or request (car sly-flymake-test--requests))) reply))

(defmacro sly-flymake-test--in-lisp-buffer (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (setq-local sly-flymake-mode t)  ; for the hooks that look for the mode
     ;; A temp buffer has no file, so Emacs 30+ would call it untrusted.
     (sly-flymake-test--no-prompts
       (cl-letf (((symbol-function 'trusted-content-p) (lambda () t)))
         ,@body))))

(defun sly-flymake-test--reporter ()
  "A pair (REPORT-FN . GET-CALLS): GET-CALLS returns the calls made to REPORT-FN."
  (let ((calls nil))
    (cons (lambda (&rest args) (push args calls))
          (lambda () (reverse calls)))))

;;;; Transport

(ert-deftest sly-flymake-test-eval-async-ok ()
  (sly-flymake-test--with-fake-lisp
    (let (got)
      (sly-flymake--eval-async '(cl:+ 1 2) (lambda (r) (setq got r)))
      (should (equal (cl-subseq (car sly-flymake-test--requests) 0 3)
                     '((cl:+ 1 2) nil t)))   ; thread t: a fresh worker
      (sly-flymake-test--answer '(:ok 3))
      (should (equal got 3)))))

(ert-deftest sly-flymake-test-eval-async-abort-still-calls-back ()
  "The bug that left checks stuck: SLY doesn't call back on abort."
  (sly-flymake-test--with-fake-lisp
    (let (got)
      (sly-flymake--eval-async '(cl:error "x") (lambda (r) (setq got r)))
      (sly-flymake-test--answer '(:abort "Control stack exhausted"))
      (should (eq (car got) :failed))
      (should (string-match-p "aborted.*Control stack exhausted" (cadr got))))))

(ert-deftest sly-flymake-test-eval-async-not-connected ()
  (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () nil)))
    (let (got)
      (sly-flymake--eval-async '(cl:+ 1 2) (lambda (r) (setq got r)))
      (should (equal got '(:failed "Not connected to a Lisp"))))))

;;;; Backend

(ert-deftest sly-flymake-test-not-connected-is-visible ()
  (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () nil)))
    (sly-flymake-test--in-lisp-buffer "(defun f () (g))"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (should (equal (funcall (cdr r)) '((nil))))
        (should (eq sly-flymake--state 'disconnected))
        (should (string-match-p "off" (sly-flymake--lighter)))))))

(ert-deftest sly-flymake-test-ok-reply-becomes-diagnostics ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(defun f () (g))"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (should sly-flymake--in-flight)
        (sly-flymake-test--answer
         '(:ok (:diagnostics ((12 15 :style-warning "undefined function: G" nil))
                :stats (:forms 1 :compiled 1 :cached 0 :ms 3))))
        (should-not sly-flymake--in-flight)
        (should-not sly-flymake--state)
        (let ((diags (car (car (funcall (cdr r))))))
          (should (= (length diags) 1))
          (should (= (flymake-diagnostic-beg (car diags)) 13))
          (should (= (flymake-diagnostic-end (car diags)) 16))
          (should (string-match-p "undefined function: G" (flymake-diagnostic-text (car diags)))))
        (should (equal (plist-get sly-flymake-last-stats :forms) 1))))))

(ert-deftest sly-flymake-test-abort-does-not-leave-check-stuck ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "\n\n(defun f () (g))"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (sly-flymake-test--answer '(:abort "debugger aborted"))
        (should-not sly-flymake--in-flight)
        (should (eq sly-flymake--state 'failed))
        ;; Reported as an error on the first non-blank line, not silently dropped.
        (let* ((diags (car (car (funcall (cdr r)))))
               (d (car diags)))
          (should (= (length diags) 1))
          (should (eq (flymake-diagnostic-type d) :error))
          (should (= (flymake-diagnostic-beg d) 3))
          (should (string-match-p "aborted" (flymake-diagnostic-text d))))
        ;; And the next check goes out instead of waiting forever.
        (sly-flymake-backend (car r))
        (should (= (length sly-flymake-test--requests) 2))
        (should-not sly-flymake--pending)))))

(ert-deftest sly-flymake-test-failed-result-is-a-diagnostic-not-a-panic ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(foo)"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (sly-flymake-test--answer '(:ok (:failed "slynk-flymake needs SBCL, but this Lisp is ECL")))
        (let ((call (car (funcall (cdr r)))))
          ;; A list of diagnostics, not (:panic ...).
          (should (listp (car call)))
          (should-not (memq :panic call))
          (should (string-match-p "needs SBCL" (flymake-diagnostic-text (car (car call))))))
        (should (string-match-p "needs SBCL" sly-flymake--last-error))))))

(ert-deftest sly-flymake-test-bad-reply-is-reported ()
  "An error while turning the reply into diagnostics must still reach Flymake."
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(foo)"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (sly-flymake-test--answer '(:ok (:diagnostics "not a list")))
        (should-not sly-flymake--in-flight)
        (should (string-match-p "Bad reply"
                                (flymake-diagnostic-text (car (car (car (funcall (cdr r))))))))))))

(ert-deftest sly-flymake-test-newer-request-waits-then-goes ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(foo)"
      (let ((r1 (sly-flymake-test--reporter))
            (r2 (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r1))
        (sly-flymake-backend (car r2))
        (should (= (length sly-flymake-test--requests) 1))
        (should (eq sly-flymake--pending (car r2)))
        ;; First answer is for old text: dropped, and the waiting check is sent.
        (sly-flymake-test--answer '(:ok (:diagnostics nil)))
        (should (= (length sly-flymake-test--requests) 2))
        (should-not (funcall (cdr r1)))
        (sly-flymake-test--answer '(:ok (:diagnostics nil)))
        (should (equal (funcall (cdr r2)) '((nil))))
        (should-not sly-flymake--in-flight)))))

(ert-deftest sly-flymake-test-timeout-gives-up-and-ignores-late-reply ()
  (sly-flymake-test--with-fake-lisp
    (let ((sly-flymake-timeout 30))
      (sly-flymake-test--in-lisp-buffer "(foo)"
        (let ((r (sly-flymake-test--reporter)))
          (sly-flymake-backend (car r))
          (should (timerp sly-flymake--watchdog))
          (let ((id sly-flymake--in-flight))
            ;; What the watchdog does when it fires.
            (sly-flymake--timeout (current-buffer) id))
          (should-not sly-flymake--in-flight)
          (should-not sly-flymake--watchdog)
          (should (string-match-p "No reply"
                                  (flymake-diagnostic-text (car (car (car (funcall (cdr r))))))))
          ;; The Lisp answers at last: ignored, nothing reported twice.
          (sly-flymake-test--answer '(:ok (:diagnostics nil)))
          (should (= (length (funcall (cdr r))) 1)))))))

(ert-deftest sly-flymake-test-watchdog-cancelled-on-reply ()
  (sly-flymake-test--with-fake-lisp
    (let ((sly-flymake-timeout 30))
      (sly-flymake-test--in-lisp-buffer "(foo)"
        (let ((r (sly-flymake-test--reporter)))
          (sly-flymake-backend (car r))
          (let ((timer sly-flymake--watchdog))
            (sly-flymake-test--answer '(:ok (:diagnostics nil)))
            (should-not (memq timer timer-list))))))))

(ert-deftest sly-flymake-test-connection-closed-clears-check ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(foo)"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (sly-flymake--connection-closed 'fake-process)
        (should-not sly-flymake--in-flight)
        (should (string-match-p "connection"
                                (flymake-diagnostic-text (car (car (car (funcall (cdr r))))))))))))

(ert-deftest sly-flymake-test-untrusted-is-visible ()
  (skip-unless (fboundp 'trusted-content-p))
  (sly-flymake-test--in-lisp-buffer "(foo)"
    (cl-letf (((symbol-function 'trusted-content-p) (lambda () nil)))
      (should (string-match-p "untrusted" (sly-flymake--lighter)))
      (should (string-match-p "Trusted content: +NO"
                              (mapconcat #'identity (sly-flymake--status-lines) "\n"))))))

(ert-deftest sly-flymake-test-status-lines ()
  (sly-flymake-test--with-fake-lisp
    (cl-letf (((symbol-function 'sly-connection-name) (lambda (&rest _) "sbcl")))
      (sly-flymake-test--in-lisp-buffer "(foo)"
        (let ((lines (mapconcat #'identity (sly-flymake--status-lines) "\n")))
          (should (string-match-p "Connection: +SLY, sbcl" lines))
          (should (string-match-p "Check in flight: +no" lines)))))))

;;;; Remote forms

(ert-deftest sly-flymake-test-remote-call-catches-serious-conditions ()
  (let ((form (sly-flymake--remote-call "CHECK-BUFFER" "x" "CL-USER")))
    ;; The guard's lambda goes as text (see `sly-cl-forms-guard').
    (should (string-match-p "(serious-condition (e)" (prin1-to-string form)))
    (should (string-match-p ":sbcl" (prin1-to-string form)))))

(ert-deftest sly-flymake-test-remote-forms-intern-nothing-in-user-package ()
  "Every symbol sent is package-qualified or a keyword."
  (let ((sly-flymake-fasl-directory "/tmp/x/"))
   (cl-letf (((symbol-function 'sly-flymake--connection) (lambda () nil)))
    (dolist (form (list (sly-flymake--form "(foo)" "CL-USER" t)
                        (sly-flymake--set-notes-form)
                        (sly-cl-forms-wait-form "SLYNK-FLYMAKE")))
      (dolist (sym (flatten-tree form))
        (when (and (symbolp sym) sym)
          (should (or (keywordp sym) (eq sym 'quote)
                      (string-match-p ":" (symbol-name sym))))))))))

;;;; sly-sync-marks

(ert-deftest sly-flymake-test-sync-marks-abort-clears-in-flight ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(defun f ())"
      (setq-local sly-sync-marks-mode t)
      (sly-sync-marks-refresh)
      (should sly-sync-marks--in-flight)
      (sly-flymake-test--answer '(:abort nil))
      (should-not sly-sync-marks--in-flight)
      (should (string-match-p "aborted" sly-sync-marks--last-error))
      (should (string-match-p "!" (sly-sync-marks--lighter)))
      ;; Next refresh goes out.
      (sly-sync-marks-refresh)
      (should (= (length sly-flymake-test--requests) 2)))))

(ert-deftest sly-flymake-test-sync-marks-timeout ()
  (sly-flymake-test--with-fake-lisp
    (let ((sly-flymake-timeout 30))
      (sly-flymake-test--in-lisp-buffer "(defun f ())"
        (setq-local sly-sync-marks-mode t)
        (sly-sync-marks-refresh)
        (sly-sync-marks--timeout (current-buffer) sly-sync-marks--in-flight)
        (should-not sly-sync-marks--in-flight)
        (should (string-match-p "No reply" sly-sync-marks--last-error))))))

;;;; Against a real SBCL

(defun sly-flymake-test--run-in-sbcl (form &optional wrapper)
  "Print FORM as Emacs sends it, evaluate it in a fresh SBCL, return the value.
WRAPPER, a format string with one ~A, wraps the printed form."
  (let ((file (make-temp-file "sly-flymake-test" nil ".lisp"))
        (print-escape-newlines nil) (print-length nil) (print-level nil))
    (unwind-protect
        (progn
          (with-temp-file file
            ;; Slynk prints replies downcased, so keywords read as Emacs keywords.
            (insert "(cl:let ((cl:*print-case* :downcase)) (cl:prin1 "
                    (if wrapper
                        (replace-regexp-in-string "~A" (prin1-to-string form) wrapper t t)
                      (prin1-to-string form))
                    "))\n"))
          (with-temp-buffer
            (let ((status (call-process "sbcl" nil t nil "--noinform" "--non-interactive"
                                        "--no-userinit" "--no-sysinit" "--load" file)))
              (should (eql status 0))
              ;; The value is the last thing printed.
              (goto-char (point-max))
              (backward-sexp)
              (read (current-buffer)))))
      (delete-file file))))

(defmacro sly-flymake-test--with-sbcl (&rest body)
  (declare (indent 0))
  `(progn
     (skip-unless (executable-find "sbcl"))
     (let* ((sly-flymake-fasl-directory (make-temp-file "sly-flymake-fasl" t))
            (sly-flymake-report-notes nil))
       ;; No connection: a live SLY in this Emacs must not make the form nil.
       (unwind-protect (cl-letf (((symbol-function 'sly-flymake--connection) (lambda () nil)))
                         ,@body)
         (delete-directory sly-flymake-fasl-directory t)))))

(ert-deftest sly-flymake-test-sbcl-check-buffer ()
  "The real round trip: warnings, package fallback note, fasl cache."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun f (x) (car x 1))\n")
           (result (with-temp-buffer
                     (sly-flymake-test--run-in-sbcl
                      (sly-flymake--form text "NO-SUCH-PACKAGE" nil))))
           (diags (plist-get result :diagnostics)))
      (should-not (plist-get result :failed))
      (should (cl-find-if (lambda (d) (and (eq (nth 2 d) :note)
                                           (string-match-p "NO-SUCH-PACKAGE.*CL-USER" (nth 3 d))))
                          diags))
      (should (cl-find-if (lambda (d) (and (memq (nth 2 d) '(:warning :error))
                                           (string-match-p "CAR" (nth 3 d))))
                          diags))
      ;; The Lisp side was compiled to the cache, and a second image loads it.
      (should (directory-files sly-flymake-fasl-directory nil "\\.fasl\\'"))
      (let ((again (sly-flymake-test--run-in-sbcl (sly-flymake--form "(car)" "CL-USER" nil))))
        (should (plist-get again :diagnostics))
        (should-not (cl-find-if (lambda (d) (string-match-p "NO-SUCH" (nth 3 d)))
                                (plist-get again :diagnostics)))))))

(ert-deftest sly-flymake-test-sbcl-buffer-defines-package-no-note ()
  "SLY sends the file's IN-PACKAGE as the package; if the buffer defines it, no note."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defpackage #:slyfly-t (:use #:cl))\n(in-package #:slyfly-t)\n(defun f (x) (car x 1))\n")
           (diags (plist-get (sly-flymake-test--run-in-sbcl
                              (sly-flymake--form text "#:slyfly-t" nil))
                             :diagnostics)))
      (should-not (cl-find-if (lambda (d) (eq (nth 2 d) :note)) diags))
      (should (cl-find-if (lambda (d) (string-match-p "CAR" (nth 3 d))) diags)))))

(ert-deftest sly-flymake-test-sbcl-missing-packages ()
  "A package that isn't loaded is one warning, not one for each symbol from it."
  (sly-flymake-test--with-sbcl
    (let ((packages "(cl:list ~A (cl:count-if (cl:lambda (p) (cl:search \"SCRATCH\" (cl:package-name p))) (cl:list-all-packages)))"))
      (pcase-dolist
          (`(,text . ,expected)
           '(;; :USE: any symbol may be the package's.
             ("(defpackage #:slyfly-t (:use #:cl #:nope))
(in-package #:slyfly-t)
(defun f (x) (from-nope x *nope*))
(defun g (x) (the nope-type (car x 1)))" "Package NOPE isn't loaded" "function car is called")
             ;; A prefix.  The form is still read, so F is defined.
             ("(defun f () (nope:a (nope::b \"other: x\"))) ; third: y
(defun g () (f 1))" "Package NOPE isn't loaded" "function called with one argument")
             ;; Only what is imported is unknown.
             ("(defpackage #:slyfly-t (:use #:cl) (:import-from #:nope #:a))
(in-package #:slyfly-t)
(defun f () (a) (typo))" "Package NOPE isn't loaded" "undefined function: typo")
             ;; Nothing is missing: the buffer's own packages.
             ("(defpackage #:slyfly-a (:use #:cl) (:export #:f))
(defpackage #:slyfly-t (:use #:cl #:slyfly-a))
(in-package #:slyfly-t)
(defun h () \"slyfly-t: x\" (slyfly-t::g) (slyfly-a:f))
(defun g () (typo))" "undefined function: typo")
             ("(defun f () \"nope: x\" (typo)) ; nope:a" "undefined function: typo")
             ;; What a macro from the package gets need not be code, or it may
             ;; bind a special variable, but code elsewhere is checked.
             ("(defpackage #:slyfly-t (:use #:cl #:nope))
(in-package #:slyfly-t)
(defun f (x) (match x ((list a b) (declare (ignore b)) a) (otherwise 1)) (undefinedvar))
(defun g (x) (let ((*nope* x)) (car)) zork)
(defmethod h ((x nope-class)) x)
(defun i () (match 1 (string 1 2 3)) (string 1 2 3))" "string is called with" "Package NOPE isn't loaded" "The function car is called")))
        (pcase-let* ((`(,result ,left)
                      (sly-flymake-test--run-in-sbcl
                       (sly-flymake--form text (if (string-match-p "in-package" text) "SLYFLY-T" "CL-USER") nil)
                       packages))
                     (messages (delete-dups (mapcar (lambda (d) (nth 3 d)) (plist-get result :diagnostics)))))
          (ert-info ((format "%s\n%S" text messages))
            (should-not (plist-get result :problems))
            (should (eql left 0))
            (dolist (e expected)
              (should (cl-find-if (lambda (m) (string-match-p (regexp-quote e) m)) messages)))
            (dolist (m messages)
              (should-not (string-match-p "scratch" (downcase m)))
              (should (cl-find-if (lambda (e) (string-match-p (regexp-quote e) m)) expected)))))))))

(ert-deftest sly-flymake-test-sbcl-buffer-special-variables ()
  "A LET of a variable that the buffer has a DEFVAR for binds it dynamically."
  (sly-flymake-test--with-sbcl
    (let ((result (sly-flymake-test--run-in-sbcl
                   (sly-flymake--form "(defvar *slyfly-v* nil)
(defun f () (let ((*slyfly-v* 1)) (g)))
(defun g () (if *slyfly-v* 1 2))
(defun h (s) (and (interactive-stream-p s) (streamp s)))
(defun i () (h *standard-input*) (interactive-stream-p *standard-input*))" "CL-USER" nil))))
      (should (equal (plist-get result :diagnostics) nil)))))

(ert-deftest sly-flymake-test-sbcl-method-on-buffer-class ()
  "A method on a class that only the buffer defines is fine; a misspelt class isn't."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defclass slyfly-c () ())
(defstruct slyfly-s a)
(defgeneric f (x))
(defmethod f ((x slyfly-c)) x)
(defmethod f ((x slyfly-s)) x)
(defmethod f ((x slyfly-z)) x)")
           (diags (plist-get (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))
                             :diagnostics)))
      (should (= (length diags) 1))
      (should (string-match-p "specializer slyfly-z" (nth 3 (car diags)))))))

(ert-deftest sly-flymake-test-sbcl-package-loaded-later ()
  "Loading the missing package takes effect, though the buffer's text is the same."
  (sly-flymake-test--with-sbcl
    (let ((form (sly-flymake--form "(defun f () (slyfly-late:g 1))" "CL-USER" nil)))
      (pcase-let ((`(,before ,_ ,after)
                   (sly-flymake-test--run-in-sbcl
                    form "(cl:list ~A (cl:progn (cl:defpackage :slyfly-late (:use :cl) (:export :g))
 (cl:eval (cl:read-from-string \"(cl:defun slyfly-late:g () 1)\")) nil) ~A)")))
        (should (string-match-p "Package SLYFLY-LATE isn't loaded" (nth 3 (car (plist-get before :diagnostics)))))
        (should (= (length (plist-get after :diagnostics)) 1))
        (should (string-match-p "called with one argument" (nth 3 (car (plist-get after :diagnostics)))))))))

(ert-deftest sly-flymake-test-sbcl-error-position ()
  "A malformed form is marked itself, not the whole definition."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun f (x)\n  (print ((list x) x)))\n")
           (diags (plist-get (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))
                             :diagnostics)))
      (should (equal (mapcar (lambda (d) (list (substring text (nth 0 d) (nth 1 d)) (nth 2 d))) diags)
                     '(("((list x) x)" :error)))))))

(ert-deftest sly-flymake-test-sbcl-known-package-no-note ()
  (sly-flymake-test--with-sbcl
    (let ((result (sly-flymake-test--run-in-sbcl
                   (sly-flymake--form "(defun f () 1)" ":cl-user" nil))))
      (should (equal (plist-get result :diagnostics) nil)))))

(ert-deftest sly-flymake-test-sbcl-failures-come-back-as-failed ()
  (sly-flymake-test--with-sbcl
    ;; Unknown entry point (e.g. a stale Lisp side).
    (let ((r (sly-flymake-test--run-in-sbcl (sly-flymake--remote-call "NO-SUCH-FUNCTION"))))
      (should (string-match-p "no function NO-SUCH-FUNCTION" (plist-get r :failed))))
    ;; Not SBCL, and cl-types turned off: refuse before loading anything.
    (let ((r (sly-flymake-test--run-in-sbcl
              (let ((sly-flymake-portable-directory nil))
                (sly-flymake--remote-call "CHECK-BUFFER" "(foo)" "CL-USER"))
              "(cl:let ((cl:*features* (cl:remove :sbcl cl:*features*))) ~A)")))
      (should (string-match-p "needs SBCL" (plist-get r :failed))))
    ;; Stack exhaustion is a STORAGE-CONDITION, not an ERROR: still caught.
    (let ((r (sly-flymake-test--run-in-sbcl
              '(cl:handler-case
                   (cl:labels ((cl-user::f (cl-user::n) (cl:1+ (cl-user::f cl-user::n))))
                     (cl:funcall (cl:function cl-user::f) 0))
                 (cl:serious-condition (cl-user::e)
                   (cl:list :failed (cl:princ-to-string cl-user::e)))))))
      (should (string-match-p "stack" (downcase (plist-get r :failed)))))))

;;; Type checker (slynk-types.lisp)

(defun sly-flymake-test--type-diags (result)
  (cl-remove-if-not (lambda (d) (memq (nth 2 d) '(:type-error :type-warning :type-note)))
                    (plist-get result :diagnostics)))

(ert-deftest sly-flymake-test-sbcl-type-checker ()
  "What SBCL misses: a result type from another DEFUN, a may-fail call, REVEAL-TYPE.
Positions point at the argument, and SBCL's own type warnings aren't repeated."
  (sly-flymake-test--with-sbcl
    (let* ((text (concat "(defun label (p) (format nil \"~a\" p))\n"
                         "(defun use-label (p) (+ 1 (label p)))\n"
                         "(defun maybe (x) (declare (type (or string fixnum) x)) (+ x 1))\n"
                         "(defun shown (x) (reveal-type (length x)))\n"
                         "(defun sbcl-sees-it () (+ 1 \"a\"))\n"))
           (result (with-temp-buffer
                     (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))))
           (types (sly-flymake-test--type-diags result)))
      (should-not (plist-get result :failed))
      (let ((d (cl-find :type-error types :key #'caddr)))
        (should d)
        (should (equal (substring text (nth 0 d) (nth 1 d)) "(label p)"))
        (should (string-match-p "simple-string, which can never be number" (nth 3 d)))
        (should (equal (nth 4 d) '(:source "slynk-types"))))
      (let ((d (cl-find :type-warning types :key #'caddr)))
        (should d)
        (should (equal (substring text (nth 0 d) (nth 1 d)) "x"))
        (should (string-match-p "may not be number" (nth 3 d))))
      (should (cl-find-if (lambda (d) (and (eq (nth 2 d) :type-note)
                                           (string-match-p "(length x) is (and fixnum unsigned-byte)" (nth 3 d))))
                          types))
      ;; (+ 1 "a"): SBCL's warning only.
      (should (= 1 (cl-count-if (lambda (d) (string-match-p "\"a\"" (substring text (nth 0 d) (nth 1 d))))
                                (plist-get result :diagnostics))))
      (should (plist-get (plist-get result :stats) :type-ms)))))

(ert-deftest sly-flymake-test-sbcl-type-checker-settings ()
  "Strictness nil drops may-fail warnings; no types file, no type checking."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun maybe (x) (declare (type (or string fixnum) x)) (+ x 1))\n(defun lbl () (format nil \"x\"))\n(defun f () (+ 1 (lbl)))\n")
           (certain (with-temp-buffer
                      (let ((sly-flymake-type-strictness nil))
                        (sly-flymake-test--run-in-sbcl
                         `(cl:progn ,(sly-flymake--remote-call "CLEAR-CACHE")
                                    ,(sly-flymake--set-notes-form)
                                    ,(sly-flymake--form text "CL-USER" nil))))))
           (off (with-temp-buffer
                  (let ((sly-flymake-types-file nil))
                    (sly-flymake-test--run-in-sbcl
                     `(cl:progn ,(sly-flymake--set-notes-form)
                                ,(sly-flymake--form text "CL-USER" nil)))))))
      (should-not (cl-find :type-warning (sly-flymake-test--type-diags certain) :key #'caddr))
      (should (cl-find :type-error (sly-flymake-test--type-diags certain) :key #'caddr))
      (should-not (sly-flymake-test--type-diags off))
      (should-not (plist-get (plist-get off :stats) :type-ms)))))

(ert-deftest sly-flymake-test-sbcl-type-hints ()
  "With a hints function, the reply carries hints; without one it doesn't."
  (sly-flymake-test--with-sbcl
    (let* ((text (concat "(defun f (s) (let ((n (length s))) (if (stringp s) n 0)))\n"
                         "(declaim (ftype (function (t) fixnum) g))\n(defun g (s) (length s))\n"))
           (with (with-temp-buffer
                   (setq sly-flymake-hints-function #'ignore)
                   (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))))
           (without (with-temp-buffer
                      (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))))
           (hints (plist-get with :hints)))
      (should-not (plist-member without :hints))
      ;; The result type goes right after the lambda list (s).
      ;; Array indexes are spelled the way you'd declare them.
      (should (cl-find-if (lambda (h) (equal h '(:kind :return :at 12 :label "fixnum")))
                          hints))
      ;; The binding's type goes after N.
      (should (cl-find-if (lambda (h) (equal h '(:kind :bind :at 21 :label "fixnum")))
                          hints))
      (should (cl-find-if (lambda (h) (and (eq (plist-get h :kind) :narrow) (equal (plist-get h :label) "string")
                                           (equal (plist-get h :var) "s")))
                          hints))
      ;; The lens line is the DECLAIM you'd write; parameter names aren't sent.
      (should (cl-find-if (lambda (h) (and (eq (plist-get h :kind) :signature)
                                           (equal (plist-get h :arguments) "(t)")
                                           (equal (plist-get h :result) "fixnum")
                                           (equal (plist-get h :label) "(declaim (ftype (function (t) fixnum) f))")))
                          hints))
      (should-not (cl-find-if (lambda (h) (memq (plist-get h :kind) '(:arg :arg-cl))) hints))
      ;; G's result comes from its DECLAIM: marked so, and no lens line.
      (should (cl-find-if (lambda (h) (and (eq (plist-get h :kind) :return) (equal (plist-get h :label) "fixnum")
                                           (plist-get h :declared)))
                          hints))
      (should (= 1 (cl-count :signature hints :key (lambda (h) (plist-get h :kind)))))
      (should (cl-find-if (lambda (h) (eq (plist-get h :kind) :type)) hints)))))

(ert-deftest sly-flymake-test-sbcl-type-multiple-values ()
  "MULTIPLE-VALUE-BIND gives each variable its type, and its body is checked."
  (sly-flymake-test--with-sbcl
    (let* ((text (concat
                  ;; USE comes first: TWO's values must reach it all the same.
                  "(defun use () (multiple-value-bind (a ; b\n b c) (two 1) (list (+ a 1) (length b) c)))\n"
                  "(defun two (x) (when x (return-from two (values 1 :k))) (values 2 :l))\n"
                  "(defun quiet (s) (multiple-value-bind (q r) (floor s) (declare (ignore q)) r))\n"
                  "(defun nth-one (s) (nth-value 1 (parse-integer s)))\n"
                  "(defun up (s) (string-upcase (nth-one s)))\n"
                  "(declaim (ftype (function (t) (values list string)) says))\n"
                  "(defun says (x) (values (list x) 3))\n"
                  "(defun may (x) (multiple-value-bind (m n) (if x (values 1 2) 3) (list m (+ n 1))))\n"
                  ;; Nothing is known here, so nothing may be said.
                  "(defun unknown (f) (multiple-value-bind (u v) (funcall f) (list (+ u 1) (length v))))\n"
                  "(defun only-first (f) (multiple-value-bind (o p) (the fixnum (funcall f)) (list o (length p))))\n"))
           (result (with-temp-buffer
                     (setq sly-flymake-hints-function #'ignore)
                     (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))))
           (hints (plist-get result :hints))
           (diags (sly-flymake-test--type-diags result)))
      (should-not (plist-get result :problems))
      (cl-flet ((hint (kind before)
                  (plist-get (cl-find-if (lambda (h) (and (eq (plist-get h :kind) kind)
                                                          (= (plist-get h :at)
                                                             (+ (string-search before text) (length before)))))
                                         hints)
                             :label))
                (diag (form)
                  (cl-loop for (start end severity message) in diags
                           when (equal form (substring text start end))
                           return (list severity message))))
        ;; Each after its own variable, whatever a comment says.
        (should (equal "(integer 1 2)" (hint :bind "bind (a")))
        (should (equal "(member :k :l)" (hint :bind "; b\n b")))
        (should (equal "null" (hint :bind "; b\n b c")))
        (should-not (hint :bind "bind (q"))
        (should (hint :bind "bind (q r"))
        (should (equal "(values (integer 1 2) (member :k :l))" (hint :return "defun two (x)")))
        (should (cl-find "(declaim (ftype (function (t) (values (integer 1 2) (member :k :l))) two))"
                         hints :key (lambda (h) (plist-get h :label)) :test #'equal))
        (should (equal "(values list string)" (hint :return "defun says (x)")))
        (should (eq :type-error (car (diag "b"))))
        (should (eq :type-error (car (diag "(nth-one s)"))))
        (should (string-match-p "value 2 of the result of says is .*never be string"
                                (cadr (diag "(values (list x) 3)"))))
        (should (eq :type-warning (car (diag "n"))))
        (should (= 4 (length diags)))))))

(ert-deftest sly-flymake-test-sbcl-type-assigned-after-test ()
  "What a test proved about a variable ends where the variable is assigned."
  (sly-flymake-test--with-sbcl
    (cl-flet ((errors (text)
                ;; Ours, or SBCL's where it found the same.
                (cl-remove-if-not (lambda (d) (memq (nth 2 d) '(:type-error :warning)))
                                  (plist-get (with-temp-buffer
                                               (sly-flymake-test--run-in-sbcl
                                                (sly-flymake--form text "CL-USER" nil)))
                                             :diagnostics))))
      (should-not
       (errors (concat
                "(defun a (x) (when (null x) (setf x (random 9)) (+ x 1)))\n"
                "(defun b (x) (when (stringp x) (setf x (intern x)) (symbol-name x)))\n"
                "(defun c (x) (when (null x) (multiple-value-setq (x) (floor 3 2)) (+ x 1)))\n"
                "(defun d (x) (when (null x) (dotimes (i 3) (when (plusp i) (print (+ x 1))) (setf x i))))\n"
                "(defun e (x) (if (and x (setf x (cdr x))) (car x) 1))\n"
                "(defun f (x) (when (null x) (mapc (lambda (y) (print (+ x y))) (list (setf x 1)))))\n"
                "(defmethod g ((x string)) (setf x (intern x)) (symbol-name x))\n")))
      ;; It still holds up to there, and a later test counts again.
      (should (= 2 (length (errors (concat
                                    "(defun h (x) (when (null x) (print (+ x 1)) (setf x 1)))\n"
                                    "(defun i (x) (setf x (car x)) (when (stringp x) (+ x 1)))\n"))))))))

;;; slynk-internals.lisp, and the type checker against real runs

(defun sly-flymake-test--lisp-files ()
  "Our Lisp files, in the order they load."
  (list sly-flymake-internals-file sly-flymake-lisp-file
        sly-flymake-conditions-file sly-flymake-types-file))

(defun sly-flymake-test--sbcl-value (&rest args)
  "What the last form among ARGS, options for SBCL, prints last."
  (with-temp-buffer
    (let* ((default-directory sly-flymake--dir)
           (status (apply #'call-process "sbcl" nil t nil "--noinform" "--non-interactive"
                          "--no-userinit" "--no-sysinit" args)))
      (unless (eql status 0) (ert-fail (buffer-string)))
      (downcase-region (point-min) (point-max))
      (goto-char (point-max))
      (backward-sexp)
      (read (current-buffer)))))

(ert-deftest sly-flymake-test-sbcl-internals ()
  "Everything we use from inside SBCL still works, and has a test."
  (skip-unless (executable-find "sbcl"))
  (should-not (sly-flymake-test--sbcl-value
               "--load" "slynk-internals.lisp" "--load" "slynk-internals-test.lisp"
               "--eval" "(print (slynk-internals-test:run))")))

(ert-deftest sly-flymake-test-lisp-packages-not-slys ()
  "SLY defines no package with a name of ours: ours would then never load."
  (skip-unless (locate-library "sly"))
  (let ((names (mapcar #'file-name-base
                       (sly-flymake-test--lisp-files))))
    (dolist (file (directory-files-recursively (file-name-directory (locate-library "sly")) "\\.lisp\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (should-not (and (re-search-forward (format "(defpackage[ \t\n]+[#:]*%s\\_>" (regexp-opt names)) nil t)
                         (list file (match-string 0))))))))

(ert-deftest sly-flymake-test-lisp-files-have-systems ()
  "A Slynk loaded through ASDF finds our modules by their .asd files."
  (dolist (file (sly-flymake-test--lisp-files))
    (should (file-exists-p (concat (file-name-sans-extension file) ".asd")))))

(ert-deftest sly-flymake-test-sbcl-files-compile ()
  "Without a warning: when compiling fails, the source is loaded and nobody is told."
  (skip-unless (executable-find "sbcl"))
  (should-not
   (sly-flymake-test--sbcl-value
    "--eval"
    "(let ((failed '()))
       (dolist (name '(\"slynk-internals\" \"slynk-flymake\" \"slynk-conditions\" \"slynk-types\"))
         (let ((fasl (format nil \"/tmp/~a-~36r.fasl\" name (random (expt 36 9) (make-random-state t)))))
           (unwind-protect
                (multiple-value-bind (out warnings failure) (compile-file name :output-file fasl)
                  (declare (ignore warnings))
                  (when (or (null out) failure) (push name failed))
                  (when out (load out)))
             (when (probe-file fasl) (delete-file fasl)))))
       (print failed))")))

(ert-deftest sly-flymake-test-sbcl-internals-only-in-one-file ()
  "SBCL's internal packages are named in slynk-internals.lisp and nowhere else."
  (dolist (file (remove sly-flymake-internals-file (sly-flymake-test--lisp-files)))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((case-fold-search t))
        (should-not (and (re-search-forward "\\_<sb-\\(?:c\\|kernel\\|int\\|impl\\|vm\\|pcl\\|di\\):" nil t)
                         (list file (line-number-at-pos)
                               (buffer-substring (line-beginning-position) (line-end-position)))))))))

(ert-deftest sly-flymake-test-sbcl-types-fuzz ()
  "The checker's claims about random functions hold when those run."
  (skip-unless (executable-find "sbcl"))
  (should-not (sly-flymake-test--sbcl-value
               "--load" "slynk-types.lisp" "--load" "slynk-types-fuzz.lisp"
               "--eval" "(print (values (slynk-types-fuzz:run 1 1500)))")))

(ert-deftest sly-flymake-test-sbcl-included-structure-in-sync ()
  "The slots of an included structure aren't a difference."
  (skip-unless (executable-find "sbcl"))
  (should (equal '(nil t)
                 (sly-flymake-test--sbcl-value
                  "--load" "slynk-flymake.lisp"
                  "--eval" "(progn (defstruct base a) (defstruct (kid (:include base)) b))"
                  "--eval" "(flet ((differs (form) (and (slynk-flymake::shape-mismatch :structure 'kid form) t)))
                              (print (list (differs '(defstruct (kid (:include base)) b))
                                           (differs '(defstruct (kid (:include base)) b c)))))"))))

(ert-deftest sly-flymake-test-sbcl-type-loop-collect ()
  "LOOP's COLLECT and APPEND expand to TRULY-THE, and that to THE."
  (sly-flymake-test--with-sbcl
    (let* ((text (concat "(defun f () (loop for i from 0 to 10 collect i))\n"
                         "(defun g (l) (loop for x in l append x))\n"
                         "(defun h () (+ 1 (loop for i from 0 to 10 collect i)))\n"))
           (result (with-temp-buffer
                     (setq sly-flymake-hints-function #'ignore)
                     (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil))))
           (hints (plist-get result :hints)))
      (should-not (plist-get result :problems))
      (should (equal '("list" "list")
                     (cl-loop for h in hints
                              when (and (eq (plist-get h :kind) :return)
                                        (< (plist-get h :at) (string-search "(defun h" text)))
                              collect (plist-get h :label))))
      (should-not (cl-some (lambda (h) (string-search "truly-the" (or (plist-get h :reason) "")))
                           hints))
      ;; A list plus 1: from us or from SBCL, whose diagnostic replaces ours.
      (should (plist-get result :diagnostics)))))

(ert-deftest sly-flymake-test-sbcl-type-endless-loop ()
  "A loop with no way out never returns; one with a RETURN only returns that."
  (sly-flymake-test--with-sbcl
    (let* ((cases '(("(loop (print x))" . "nil")
                    ("(loop (when x (return 5)))" . "(integer 5 5)")
                    ("(loop (when x (return)))" . "null")
                    ("(loop for i in x do (print i))" . "null")
                    ("(loop for i in x when i return 5)" . "(or null (integer 5 5))")
                    ("(tagbody (error \"no\") b)" . "nil")
                    ("(tagbody a (when x (go b)) (go a) b)" . "null")
                    ;; A GO where the checker itself doesn't look.
                    ("(tagbody (macrolet ((m () '(go b))) (m)) (error \"no\") b)" . "null")))
           (text (mapconcat (lambda (c) (format "(defun f (x) %s)" (car c))) cases "\n"))
           (hints (plist-get (with-temp-buffer
                               (setq sly-flymake-hints-function #'ignore)
                               (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil)))
                             :hints)))
      (should (equal (mapcar #'cdr cases)
                     (mapcar (lambda (h) (plist-get h :label))
                             (sort (cl-remove-if-not (lambda (h) (eq (plist-get h :kind) :return)) hints)
                                   (lambda (a b) (< (plist-get a :at) (plist-get b :at))))))))))

(ert-deftest sly-flymake-test-sbcl-type-unknown-reasons ()
  "An unknown type comes with what to declare to make it known."
  (sly-flymake-test--with-sbcl
    (let* ((text (concat "(defun f (x) (car x))\n"
                         "(defun g (p y) (if p y 1))\n"
                         "(defun h (s) (f s))\n"
                         "(defun k () (sly-flymake-test-no-such-fn))\n"))
           (hints (plist-get (with-temp-buffer
                               (setq sly-flymake-hints-function #'ignore)
                               (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil)))
                             :hints)))
      (cl-flet ((reason (form)
                  (let ((start (cl-search form text)))
                    (plist-get (cl-find-if (lambda (h) (eql (plist-get h :start) start)) hints)
                               :reason))))
        (should (string-match-p "\\`car's result type depends on its arguments" (reason "(car x)")))
        (should (string-match-p "\\`y has no declared type: add (declare (type … y))" (reason "(if p y 1)")))
        (should (string-match-p "\\`f's result type is unknown: add (declaim (ftype" (reason "(f s)")))
        (should (string-match-p "\\`sly-flymake-test-no-such-fn isn't defined in the image yet"
                                (reason "(sly-flymake-test-no-such-fn)")))))))

(ert-deftest sly-flymake-test-sbcl-check-prints-no-warnings ()
  "Expanding macros to check types must not print their warnings at the REPL."
  (sly-flymake-test--with-sbcl
    (pcase-dolist (`(,text . ,reported)
                   ;; #. isn't evaluated, so these keys all look the same.
                   '(("(defun f (e) (case e ((#.+a+ #.+b+) 'r) (#.+c+ 's) (t 1)))" . nil)
                     ;; A real duplicate is a diagnostic, and only that.
                     ("(defun f (e) (case e ((1 1) 'r) (t 1)))" . t)))
      (pcase-let ((`(,result ,printed)
                   (with-temp-buffer
                     (sly-flymake-test--run-in-sbcl
                      (sly-flymake--form text "CL-USER" nil)
                      "(cl:let* ((r nil) (s (cl:with-output-to-string (cl:*error-output*) (cl:setf r ~A)))) (cl:list r s))"))))
        (should-not (string-match-p "Duplicate key" printed))
        (should (eq reported
                    (and (cl-find-if (lambda (d) (string-match-p "Duplicate key" (nth 3 d)))
                                     (plist-get result :diagnostics))
                         t)))))))

(ert-deftest sly-flymake-test-sbcl-checker-problems-reported ()
  "An error inside the type checker is said, not passed off as clean code."
  (sly-flymake-test--with-sbcl
    (with-temp-buffer
      (setq sly-flymake-hints-function #'ignore)
      (let* ((form (lambda (text) (sly-flymake--form text "CL-USER" nil)))
             (good "(defun l (p) (format nil \"~a\" p))\n(defun u (p) (+ 1 (l p)))")
             (replies
              (sly-flymake-test--run-in-sbcl
               `(cl:list ,(funcall form good)
                         ;; Trips the checker up too, but it's the code's fault.
                         ,(funcall form "(defun f (x) (if))")
                         (cl:progn
                          ;; As if an SBCL internal had changed.
                          (cl:setf (cl:fdefinition (cl:find-symbol "FROM-VALUES" "SLYNK-TYPES"))
                                   (cl:lambda (cl:&rest x) (cl:declare (cl:ignore x))
                                              (cl:error "changed")))
                          ,(funcall form good))))))
        (should-not (plist-get (nth 0 replies) :problems))
        (should (cl-find :type-error (plist-get (nth 0 replies) :diagnostics) :key #'caddr))
        (should-not (plist-get (nth 1 replies) :problems))
        (should (equal '("simple-error: changed (in l, u)")
                       (plist-get (nth 2 replies) :problems)))))))

(ert-deftest sly-flymake-test-checker-problems-shown ()
  "In the mode line and the status, until a check without any."
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(defun f () 1)"
      (let ((r (sly-flymake-test--reporter)))
        (sly-flymake-backend (car r))
        (sly-flymake-test--answer
         '(:ok (:diagnostics ((1 3 :warning "w" nil)) :stats nil :problems ("oops (in f)" "two"))))
        ;; What was found still counts.
        (should (= 1 (length (caar (funcall (cdr r))))))
        (should (string-match-p "types!" (sly-flymake--lighter)))
        (cl-letf (((symbol-function 'sly-connection-name) (lambda (&rest _) "sbcl")))
          (should (string-match-p "INCOMPLETE.*\n    oops (in f)\n    two"
                                  (string-join (sly-flymake--status-lines) "\n"))))
        (sly-flymake-backend (car r))
        (sly-flymake-test--answer '(:ok (:diagnostics nil :stats nil)))
        (should (equal " SlyFly" (sly-flymake--lighter)))))))

(ert-deftest sly-flymake-test-type-severities-and-hint-positions ()
  (should (eq (sly-flymake--type :type-error) 'sly-flymake-type-error))
  (let ((sly-flymake-type-warning-type :note))
    (should (eq (sly-flymake--type :type-warning) 'sly-flymake-type-warning))
    (should (eq (get 'sly-flymake-type-warning 'flymake-category) 'flymake-note)))
  (let ((sly-flymake-type-warning-type :warning))
    (sly-flymake--type :type-warning)
    (should (eq (get 'sly-flymake-type-warning 'flymake-category) 'flymake-warning)))
  (with-temp-buffer
    (insert "abcdefghij")
    (should (equal (sly-flymake--absolute-hints
                    '(:hints ((:kind :return :at 2 :label "fixnum")
                              (:kind :type :start 1 :end 4 :label "list")
                              (:kind :bind :at 99 :label "x")
                              (:kind :type :start 0 :end 2 :label "dynamic" :reason "no declared type")
                              ;; Not hints, or not any more.
                              (bad) 5 (:kind :type :at 1 :label "t") (:kind :bind :at 1)
                              (2 :return "fixnum") (1 4 :type "list")))
                    3)
                   '((:kind :return :at 5 :label "fixnum")
                     (:kind :type :start 4 :end 7 :label "list")
                     (:kind :bind :at 11 :label "x")
                     (:kind :type :start 3 :end 5 :label "dynamic" :reason "no declared type"))))))

;;; Inlay type hints (sly-flymake-hints)

(defconst sly-flymake-test--hint-text
  "(defun f (s)\n  (let ((n (length s)) (m (g s)))\n    (if (stringp s) n m)))\n")

(defconst sly-flymake-test--hint-data
  ;; As `sly-flymake--absolute-hints' gives them, for the text above.
  '((:kind :signature :at 1 :label "(declaim (ftype (function (t) fixnum) f))") (:kind :return :at 13 :label "fixnum")
    (:kind :bind :at 24 :label "fixnum") (:kind :bind :at 39 :label "dynamic") (:kind :narrow :at 67 :label "string" :var "s")
    (:kind :type :start 16 :end 72 :label "fixnum") (:kind :type :start 25 :end 35 :label "fixnum") (:kind :type :start 56 :end 67 :label "boolean")
    (:kind :type :start 40 :end 45 :label "dynamic" :reason "g isn't defined in the image yet")))

(defmacro sly-flymake-test--with-hints (style &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert sly-flymake-test--hint-text)
     (let ((sly-flymake-inlay-hints-style ,style)
           (sly-flymake-hints-ascii nil)
           (sly-flymake-hints-placement 'end-of-line))
       (sly-flymake-inlay-hints-mode 1)
       (sly-flymake-hints--receive (current-buffer) sly-flymake-test--hint-data)
       ,@body)))

(ert-deftest sly-flymake-test-hints-styles ()
  "Each style draws its own hints; → for results, ∈ for variables, no colons."
  (sly-flymake-test--with-hints 'signatures
    (should (equal (sly-flymake-hints--render-text)
                   "(defun f (s) → fixnum\n  (let ((n (length s)) (m (g s)))\n    (if (stringp s) n m)))\n")))
  (sly-flymake-test--with-hints 'bindings
    ;; M is "dynamic": too vague, so no hint.
    (should (string-match-p "((n ∈ fixnum (length s)) (m (g s)))" (sly-flymake-hints--render-text))))
  (sly-flymake-test--with-hints 'full
    (let ((text (sly-flymake-hints--render-text)))
      (should (string-match-p "(stringp s) ⇒ s ∈ string" text))
      (should-not (string-match-p "[a-z]: " text))))
  (sly-flymake-test--with-hints 'lens
    (should (string-prefix-p ";; (declaim (ftype (function (t) fixnum) f))\n(defun f (s)\n"
                             (sly-flymake-hints--render-text))))
  (sly-flymake-test--with-hints 'eldoc
    (should-not sly-flymake-hints--overlays)
    (should (equal (sly-flymake-hints--render-text) sly-flymake-test--hint-text))))

(ert-deftest sly-flymake-test-hints-placement-above ()
  "The result type can go on a line of its own above the DEFUN, indented
with it; in-body hints stay inline."
  (sly-flymake-test--with-hints 'full
    (setq sly-flymake-hints-placement 'above)
    (sly-flymake-hints--draw)
    (should (equal (sly-flymake-hints--render-text)
                   (concat "→ fixnum\n(defun f (s)\n"
                           "  (let ((n ∈ fixnum (length s)) (m (g s)))\n"
                           "    (if (stringp s) ⇒ s ∈ string n m)))\n"))))
  (with-temp-buffer
    (insert "(progn\n  (defun f (s) (length s)))\n")
    (let ((sly-flymake-inlay-hints-style 'signatures) (sly-flymake-hints-ascii nil)
          (sly-flymake-hints-placement 'above))
      (sly-flymake-inlay-hints-mode 1)
      (sly-flymake-hints--receive (current-buffer) '((:kind :return :at 22 :label "fixnum")))
      (should (equal (sly-flymake-hints--render-text)
                     "(progn\n  → fixnum\n  (defun f (s) (length s)))\n"))
      ;; A result its DECLAIM FTYPE already gives: nothing above, but still
      ;; shown at the end of the line.
      (sly-flymake-hints--receive (current-buffer) '((:kind :return :at 22 :label "fixnum" :declared t)))
      (should-not sly-flymake-hints--overlays)
      (setq sly-flymake-hints-placement 'end-of-line)
      (sly-flymake-hints--draw)
      (should (equal (sly-flymake-hints--render-text)
                     "(progn\n  (defun f (s) → fixnum (length s)))\n")))))

(ert-deftest sly-flymake-test-hints-ascii-and-vague ()
  "The ASCII fallback, and no hint that says only number or t."
  (sly-flymake-test--with-hints 'full
    (setq sly-flymake-hints-ascii t)
    (sly-flymake-hints--draw)
    (let ((text (sly-flymake-hints--render-text)))
      (should (string-match-p "(defun f (s) -> fixnum" text))
      (should (string-match-p "(n <fixnum> (length s))" text))
      (should (string-match-p "(stringp s) => s <string>" text))))
  (with-temp-buffer
    (insert sly-flymake-test--hint-text)
    (let ((sly-flymake-inlay-hints-style 'bindings) (sly-flymake-hints-ascii nil))
      (sly-flymake-inlay-hints-mode 1)
      (sly-flymake-hints--receive (current-buffer) '((:kind :return :at 13 :label "number") (:kind :bind :at 24 :label "t")))
      (should-not sly-flymake-hints--overlays))))

(ert-deftest sly-flymake-test-hints-type-at-point ()
  "The echo area gets the smallest form around point."
  (sly-flymake-test--with-hints 'eldoc
    (goto-char 30)                      ; inside (length s)
    (should (string-match-p "\\`(length s) → fixnum\\'"
                            (substring-no-properties (sly-flymake-hints--eldoc))))
    (goto-char 60)                      ; inside (stringp s)
    (should (string-match-p "→ boolean\\'" (sly-flymake-hints--eldoc)))
    (goto-char 1)
    (should-not (sly-flymake-hints--eldoc))
    ;; An unknown type says why, so you know what to declare.
    (goto-char 42)                      ; inside (g s)
    (should (string-match-p "\\`(g s) → type unknown: g isn't defined in the image yet\\'"
                            (substring-no-properties (sly-flymake-hints--eldoc))))
    (let ((sly-flymake-hints-explain-unknown nil))
      (should-not (sly-flymake-hints--eldoc))
      (should (string-match-p "→ type unknown\\'"
                              (sly-flymake-hints--describe (sly-flymake-hints--type-at 42)))))))

(ert-deftest sly-flymake-test-hints-mode-on-and-off ()
  (sly-flymake-test--with-hints 'full
    (should (eq sly-flymake-hints-function #'sly-flymake-hints--receive))
    (should (memq #'sly-flymake-hints--eldoc eldoc-documentation-functions))
    (should sly-flymake-hints--overlays)
    (sly-flymake-inlay-hints-mode -1)
    (should-not sly-flymake-hints-function)
    (should-not sly-flymake-hints--overlays)
    (should-not (cl-some (lambda (o) (overlay-get o 'sly-flymake-hint))
                         (overlays-in (point-min) (point-max))))))

;;; Image macros: cache keys, opaque macros

(defun sly-flymake-test--chk (text id &optional opaque)
  "Lisp form calling CHECK-BUFFER on TEXT with buffer-id ID; OPAQUE is a macro list."
  (let ((call (sly-flymake--remote-call "CHECK-BUFFER" text "CL-USER" :buffer-id id)))
    (if opaque
        `(cl:progv (cl:list (cl:find-symbol "*OPAQUE-MACROS*" "SLYNK-FLYMAKE"))
             (cl:list ',opaque)
           ,call)
      call)))

(ert-deftest sly-flymake-test-sbcl-cache-ttl-and-macro-redefinition ()
  "TTL is 1800; redefining an image macro recompiles forms that use it."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun f () (cl-user::mm))")
           (r (sly-flymake-test--run-in-sbcl
               `(cl:progn
                 (cl:defmacro cl-user::mm () ''1)
                 (cl:let* ((a ,(sly-flymake-test--chk text "b1"))
                           (b ,(sly-flymake-test--chk text "b1"))
                           (ttl (cl:symbol-value (cl:find-symbol "*CACHE-TTL*" "SLYNK-FLYMAKE")))
                           (c (cl:progn (cl:eval '(cl:defmacro cl-user::mm () ''2))
                                        ,(sly-flymake-test--chk text "b1"))))
                   (cl:list ttl (cl:getf a :stats) (cl:getf b :stats) (cl:getf c :stats)))))))
      (should (= (nth 0 r) 1800))
      (should (= (plist-get (nth 1 r) :compiled) 1))
      (should (= (plist-get (nth 2 r) :cached) 1))
      (should (= (plist-get (nth 2 r) :compiled) 0))
      (should (= (plist-get (nth 3 r) :compiled) 1))
      (should (= (plist-get (nth 3 r) :cached) 0)))))

(ert-deftest sly-flymake-test-sbcl-opaque-macros-not-expanded ()
  "Macros in *OPAQUE-MACROS* are not expanded while checking."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun f () (cl-user::bad))")
           (r (sly-flymake-test--run-in-sbcl
               `(cl:progn
                 (cl:defvar cl-user::*n* 0)
                 (cl:defmacro cl-user::bad () (cl:incf cl-user::*n*) '(cl:car))
                 (cl:let* ((a ,(sly-flymake-test--chk text "o1"))
                           (na cl-user::*n*)
                           (b ,(sly-flymake-test--chk text "o2" '(cl-user::bad)))
                           (nb cl-user::*n*))
                   (cl:list (cl:getf a :diagnostics) na (cl:getf b :diagnostics) nb))))))
      (should (nth 0 r))
      (should (> (nth 1 r) 0))
      (should-not (nth 2 r))
      (should (= (nth 3 r) (nth 1 r))))))

;;;; Inlay hints (sly-sync-marks display)

(defun sly-flymake-test--hints ()
  "All sync hint overlays in the current buffer."
  (cl-remove-if-not (lambda (o) (overlay-get o 'sly-hint-kind))
                    (overlays-in (point-min) (point-max))))

(defun sly-flymake-test--form-ov ()
  (car sly-sync-marks--overlays))

(defun sly-flymake-test--header (text)
  "Text of the header of the definition at the start of TEXT."
  (sly-flymake-test--in-lisp-buffer text
    (lisp-mode)
    (buffer-substring 1 (sly-sync-marks--header-end 1))))

(ert-deftest sly-flymake-test-sync-hint-header-end ()
  (should (equal (sly-flymake-test--header "(defun foo (a b) body)") "(defun foo (a b)"))
  (should (equal (sly-flymake-test--header "(defmethod foo :around ((x c) y) body)")
                 "(defmethod foo :around ((x c) y)"))
  (should (equal (sly-flymake-test--header "(defmethod foo ((x c)) body)")
                 "(defmethod foo ((x c))"))
  (should (equal (sly-flymake-test--header "(defun foo\n    (a\n     b)\n  body)")
                 "(defun foo\n    (a\n     b)"))
  (should (equal (sly-flymake-test--header "(defclass c (base) ((s :initarg :s)))")
                 "(defclass c (base)"))
  (should (equal (sly-flymake-test--header "(defvar *x* 1 \"doc\")") "(defvar *x*"))
  (should (equal (sly-flymake-test--header "(cl:defun foo (a) a)") "(cl:defun foo (a)"))
  (should (equal (sly-flymake-test--header "(defun\n)") "(defun")))

(ert-deftest sly-flymake-test-sync-hint-inline ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a b) body)"
    (lisp-mode)
    (let ((sly-sync-marks-style 'inline) (sly-sync-marks-show-synced nil))
      (sly-sync-marks--draw '((0 22 :edited "args changed" "edited · args")))
      (let* ((ov (sly-flymake-test--form-ov))
             (hint (overlay-get ov 'sly-sync-hint))
             (str (overlay-get hint 'after-string)))
        (should hint)
        (should (eq (overlay-get hint 'sly-hint-kind) 'sync))
        (should (string-match-p "◦ edited · args" str))
        (should (eq (get-text-property (1- (length str)) 'face str) 'sly-sync-marks-hint))
        (should (= (overlay-end hint) (sly-sync-marks--header-end 1)))
        (should (equal (overlay-get ov 'sly-sync-label) "edited · args"))
        (should (equal (overlay-get ov 'help-echo) "args changed")))
      ;; synced: no hint
      (sly-sync-marks--draw '((0 22 :synced "in sync" "synced")))
      (should-not (sly-flymake-test--hints))
      (should-not (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint))
      ;; show-synced
      (let ((sly-sync-marks-show-synced t))
        (sly-sync-marks--draw '((0 22 :synced "in sync" "synced")))
        (should (string-match-p
                 "◦ synced"
                 (overlay-get (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint)
                              'after-string)))))))

(ert-deftest sly-flymake-test-sync-hint-fallback-label ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a b) body)"
    (lisp-mode)
    (let ((sly-sync-marks-style 'inline))
      (sly-sync-marks--draw '((0 22 :missing "not there")))
      (should (string-match-p
               "◦ not loaded"
               (overlay-get (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint)
                            'after-string))))))

(ert-deftest sly-flymake-test-sync-hint-above ()
  (sly-flymake-test--in-lisp-buffer "(progn)\n  (defun foo (a) body)"
    (lisp-mode)
    (let ((sly-sync-marks-style 'above))
      (sly-sync-marks--draw '((10 28 :edited "m" "edited")))
      (let* ((hint (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint))
             (str (overlay-get hint 'before-string)))
        (should hint)
        (should (= (overlay-start hint) (overlay-end hint)))
        (should (= (overlay-start hint) 9)) ; bol of line 2
        (should (string-prefix-p "  " str))
        (should (string-suffix-p "\n" str))
        (should (string-match-p "◦ edited" str))))))

(ert-deftest sly-flymake-test-sync-hint-fringe ()
  (dolist (side '(left-fringe right-fringe))
    (sly-flymake-test--in-lisp-buffer "(defun foo (a) body)"
      (lisp-mode)
      (let ((sly-sync-marks-style side))
        (sly-sync-marks--draw '((0 20 :edited "m" "edited")))
        (let* ((ov (sly-flymake-test--form-ov))
               (bs (overlay-get ov 'before-string)))
          (should-not (overlay-get ov 'sly-sync-hint))
          (should-not (sly-flymake-test--hints))
          (should (eq (car (get-text-property 0 'display bs)) side))
          (should (eq (nth 2 (get-text-property 0 'display bs)) 'sly-sync-marks-stale)))
        ;; synced forms are marked green too
        (sly-sync-marks--draw '((0 20 :synced "m" "synced")))
        (let ((bs (overlay-get (sly-flymake-test--form-ov) 'before-string)))
          (should (eq (car (get-text-property 0 'display bs)) side))
          (should (eq (nth 2 (get-text-property 0 'display bs)) 'sly-sync-marks-synced)))))))

(ert-deftest sly-flymake-test-sync-hint-inline-column ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a) body)\n(defun a-very-long-name-indeed (a b c d) body)"
    (lisp-mode)
    (let ((sly-sync-marks-style 'inline) (sly-sync-marks-inline-column 40))
      (sly-sync-marks--draw '((0 20 :edited "m" "edited")))
      (let ((s (overlay-get (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint)
                            'after-string)))
        (should (equal (get-text-property 0 'display s) '(space :align-to 40))))
      (let ((sly-sync-marks-inline-column 10))
        (sly-sync-marks--draw '((0 20 :edited "m" "edited")))
        (let ((s (overlay-get (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint)
                              'after-string)))
          (should (equal (substring-no-properties s 0 1) " "))
          (should-not (get-text-property 0 'display s)))))))

(ert-deftest sly-flymake-test-sync-hint-edit-synced-form ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a) body)"
    (lisp-mode)
    (let ((sly-sync-marks-style 'inline) (sly-sync-marks-show-synced nil))
      (sly-sync-marks--draw '((0 20 :synced "m" "synced")))
      (should-not (sly-flymake-test--hints))
      (goto-char 18)
      (insert "x")
      (let ((ov (sly-flymake-test--form-ov)))
        (should (eq (overlay-get ov 'sly-sync-status) :edited))
        (should (equal (overlay-get ov 'sly-sync-label) "edited"))
        (should (overlay-get ov 'sly-sync-hint))
        (should (= (length (sly-flymake-test--hints)) 1))))))

(ert-deftest sly-flymake-test-sync-hint-clear ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a) body)\n(defun bar (b) body)"
    (lisp-mode)
    (let ((sly-sync-marks-style 'inline))
      (sly-sync-marks--draw '((0 20 :edited "m" "edited") (21 41 :missing "m" "not loaded")))
      (should (= (length (sly-flymake-test--hints)) 2))
      (sly-sync-marks--clear)
      (should-not (sly-flymake-test--hints))
      (should-not (cl-remove-if-not (lambda (o) (overlay-get o 'sly-sync-marks))
                                    (overlays-in (point-min) (point-max)))))))

(ert-deftest sly-flymake-test-hints-do-not-stack-on-revert ()
  "Reverting reruns the major mode; the old labels must not stay behind."
  (require 'sly-flymake-hints)
  (let ((file (make-temp-file "slyfly-revert" nil ".lisp" "(defun f (x) x)\n"))
        (sly-sync-marks-style 'inline)
        (lisp-mode-hook (list (lambda ()
                                (sly-sync-marks-mode 1)
                                (sly-flymake-inlay-hints-mode 1)))))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (unwind-protect
              (cl-flet ((labels-of (kind)
                          (cl-count-if (lambda (o) (eq (overlay-get o 'sly-hint-kind) kind))
                                       (overlays-in (point-min) (point-max)))))
                (dotimes (_ 3)
                  (sly-sync-marks--draw '((0 15 :edited "m" "edited")))
                  (sly-flymake-hints--receive (current-buffer) '((:kind :return :at 14 :label "fixnum")))
                  (should (= 1 (labels-of 'sync)))
                  (should (= 1 (labels-of 'type)))
                  (revert-buffer t t)
                  (should (= 0 (labels-of 'sync)))
                  (should (= 0 (labels-of 'type)))))
            (sly-sync-marks-mode -1)
            (set-buffer-modified-p nil)
            (kill-buffer)))
      (delete-file file))))

;;; Hints and edits

(ert-deftest sly-flymake-test-sbcl-bind-hint-after-its-own-variable ()
  "Not after the same name further on, as in (s (string-trim \" \" s))."
  (sly-flymake-test--with-sbcl
    (let* ((text (concat "(defun a (s n) (let ((s (string-trim \" \" s))\n"
                         "  ( ; s\n   n (length n)) (cl-user::k(length s))) (list s n k)))"))
           (hints (plist-get (with-temp-buffer
                               (setq sly-flymake-hints-function #'ignore)
                               (sly-flymake-test--run-in-sbcl (sly-flymake--form text "CL-USER" nil)))
                             :hints))
           (ends (sort (cl-loop for h in hints when (eq (plist-get h :kind) :bind)
                                collect (plist-get h :at)) #'<)))
      (should (equal ends (mapcar (lambda (s) (+ (string-search s text) (length s)))
                                  '("(let ((s" "   n" "cl-user::k"))))
      ;; Lengths read as FIXNUM, however this SBCL spells an array index.
      (should (= 2 (cl-count-if (lambda (h) (and (eq (plist-get h :kind) :bind) (equal (plist-get h :label) "fixnum")))
                                hints))))))

(ert-deftest sly-flymake-test-hints-late-reply-dropped ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(defun f (x) 1)"
      (let ((sly-flymake-inlay-hints-style 'signatures) (sly-flymake-hints-ascii nil)
            (reply '(:ok (:diagnostics nil :hints ((:kind :return :at 12 :label "fixnum")) :stats nil))))
        (sly-flymake-inlay-hints-mode 1)
        (sly-flymake-backend #'ignore)
        (goto-char 1)
        (insert ";; hey\n")
        (sly-flymake-test--answer reply)
        (should (equal (sly-flymake-hints--render-text) ";; hey\n(defun f (x) 1)"))
        ;; An unchanged buffer still gets them.
        (delete-region 1 8)
        (sly-flymake-backend #'ignore)
        (sly-flymake-test--answer reply)
        (should (equal (sly-flymake-hints--render-text) "(defun f (x) → fixnum 1)"))))))

(ert-deftest sly-flymake-test-hints-emptied-buffer ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(defun f (x) 1)"
      (let ((sly-flymake-inlay-hints-style 'signatures))
        (sly-flymake-inlay-hints-mode 1)
        (sly-flymake-hints--receive (current-buffer) '((:kind :return :at 13 :label "fixnum")))
        ;; Even when the edit itself went unnoticed.
        (let ((inhibit-modification-hooks t)) (erase-buffer))
        (should sly-flymake-hints--overlays)
        (sly-flymake-backend #'ignore)
        (should-not sly-flymake-hints--overlays)
        (should-not sly-flymake-hints--last)))))

(ert-deftest sly-flymake-test-hints-go-with-deleted-form ()
  (dolist (placement '(end-of-line above))
    (dolist (backspace '(nil t))
      (sly-flymake-test--in-lisp-buffer "(defun f (x) 1)\n(defun g (y) 2)"
        (let ((sly-flymake-inlay-hints-style 'signatures) (sly-flymake-hints-ascii nil)
              (sly-flymake-hints-placement placement))
          (sly-flymake-inlay-hints-mode 1)
          (sly-flymake-hints--receive (current-buffer) '((:kind :return :at 13 :label "fixnum") (:kind :return :at 29 :label "bit")))
          ;; An edit elsewhere in the form keeps its hint.
          (goto-char 15) (delete-char -1) (insert "3")
          (should (= 2 (length sly-flymake-hints--overlays)))
          (if backspace
              (progn (goto-char 16) (dotimes (_ 15) (delete-char -1)) (delete-char 1))
            (delete-region 1 17))
          (should (= 1 (length sly-flymake-hints--overlays)))
          (should (equal (sly-flymake-hints--render-text)
                         (if (eq placement 'above) "→ bit\n(defun g (y) 2)"
                           "(defun g (y) → bit 2)"))))))))

(ert-deftest sly-flymake-test-hints-old-positions-unused-after-edit ()
  (sly-flymake-test--in-lisp-buffer "(defun f (x) 1)\n(defun g (y) 2)"
    (let ((sly-flymake-inlay-hints-style 'signatures) (sly-flymake-hints-ascii nil)
          (sly-flymake-hints-placement 'end-of-line)
          (hints '((:kind :return :at 13 :label "fixnum") (:kind :return :at 29 :label "bit") (:kind :type :start 17 :end 32 :label "bit"))))
      (sly-flymake-inlay-hints-mode 1)
      (sly-flymake-hints--receive (current-buffer) hints)
      (goto-char 20)
      (should (sly-flymake-hints--eldoc))
      (delete-region 1 17)
      (goto-char (point-max)) (insert "\n(defun h (z) (list z z z))")
      (goto-char 20)
      (should-not (sly-flymake-hints--eldoc))
      ;; An option changed: G must not get F's type, and a new check is due.
      (let ((flymake-mode t) (asked nil))
        (cl-letf (((symbol-function 'flymake-start) (lambda (&rest _) (setq asked t))))
          (sly-flymake-hints--redraw-all))
        (should asked))
      (should (string-prefix-p "(defun g (y) → bit 2)" (sly-flymake-hints--render-text)))
      (sly-flymake-hints--receive (current-buffer) '((:kind :type :start 1 :end 16 :label "bit")))
      (goto-char 3)
      (should (sly-flymake-hints--eldoc)))))

(ert-deftest sly-flymake-test-hints-eldoc-narrowed ()
  (sly-flymake-test--in-lisp-buffer "(defun f (x)\n  (length x))"
    (let ((sly-flymake-hints-ascii nil))
      (sly-flymake-inlay-hints-mode 1)
      (sly-flymake-hints--receive (current-buffer) '((:kind :type :start 1 :end 27 :label "fixnum")))
      (narrow-to-region 16 26)
      (goto-char 18)
      (should (equal (substring-no-properties (sly-flymake-hints--eldoc))
                     "(defun f (x)… → fixnum"))
      (should (= (point-min) 16)))))

;; No Lisp answers here: the label must go with the text, not with the next reply.
(ert-deftest sly-flymake-test-sync-mark-goes-with-deleted-form ()
  (dolist (style '(inline above left-fringe))
    (dolist (how '(all backspace header))
      (sly-flymake-test--in-lisp-buffer "(defun foo (a)\n  a)\n(defun bar () 1)\n"
        (lisp-mode)
        (setq-local sly-sync-marks-mode t)
        (let ((sly-sync-marks-style style))
          (sly-sync-marks--draw '((0 19 :missing "m" "not loaded")
                                  (20 36 :missing "m" "not loaded")))
          (pcase how
            ('all (delete-region 1 21))
            ('backspace (goto-char 20) (dotimes (_ 19) (delete-char -1)))
            ('header (delete-region 1 15)))
          ;; Only an inline label can tell that just the header went.
          (let ((left (if (and (eq how 'header) (not (eq style 'inline))) 2 1)))
            (should (= left (length sly-sync-marks--overlays)))
            (should (= left (cl-count-if (lambda (o) (overlay-get o 'sly-sync-marks))
                                         (overlays-in (point-min) (point-max)))))
            (should (= (if (eq style 'left-fringe) 0 left)
                       (length (sly-flymake-test--hints))))))))))

(ert-deftest sly-flymake-test-sync-mark-stays-on-partial-edit ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a) a)"
    (lisp-mode)
    (setq-local sly-sync-marks-mode t)
    (let ((sly-sync-marks-style 'inline))
      (sly-sync-marks--draw '((0 17 :missing "m" "not loaded")))
      (delete-region 8 11)
      (should (= 1 (length sly-sync-marks--overlays)))
      (should (= 1 (length (sly-flymake-test--hints)))))))

(ert-deftest sly-flymake-test-sync-hint-redraw-all-switches-style ()
  (sly-flymake-test--in-lisp-buffer "(defun foo (a) body)"
    (lisp-mode)
    (setq-local sly-sync-marks-mode t)
    (let ((sly-sync-marks-style 'inline))
      (sly-sync-marks--draw '((0 20 :edited "m" "edited")))
      (should (= (length (sly-flymake-test--hints)) 1))
      (setq sly-sync-marks-style 'left-fringe)
      (sly-sync-marks--redraw-all)
      (let ((ov (sly-flymake-test--form-ov)))
        (should-not (sly-flymake-test--hints))
        (should-not (overlay-get ov 'sly-sync-hint))
        (should (eq (car (get-text-property 0 'display (overlay-get ov 'before-string)))
                    'left-fringe)))
      (setq sly-sync-marks-style 'above)
      (sly-sync-marks--redraw-all)
      (let ((ov (sly-flymake-test--form-ov)))
        (should (= (length (sly-flymake-test--hints)) 1))
        (should-not (overlay-get ov 'before-string))
        (should (overlay-get (overlay-get ov 'sly-sync-hint) 'before-string)))
      (setq sly-sync-marks-style 'inline)
      (sly-sync-marks--redraw-all)
      (should (overlay-get (overlay-get (sly-flymake-test--form-ov) 'sly-sync-hint)
                           'after-string)))))

(ert-deftest sly-flymake-test-sync-hint-sbcl-label ()
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun slyfly-never-defined-xyz (x) x)")
           (r (sly-flymake-test--run-in-sbcl
               (sly-flymake--remote-call "SYNC-STATUS" text "CL-USER" :file nil :buffer "x")))
           (e (car (plist-get r :marks))))
      (should-not (plist-get r :problems))
      (should (= (length e) 5))
      (should (equal (nth 4 e) "not loaded")))))

(defun sly-flymake-test--sync-status (users macros &rest steps)
  "Load the text MACROS, then USERS, each from a file, and check USERS.
Then check it again after each of STEPS: Lisp source to evaluate, or :macros or
:users to compile that file again.  The value has, for each check, an alist
NAME -> label of the definitions that aren't in sync; what the first has is what
is wrong with it from the start."
  (let* ((dir (make-temp-file "slyfly-stale" t))
         (macros-file (expand-file-name "macros.lisp" dir))
         (users-file (expand-file-name "users.lisp" dir))
         (check (sly-flymake--remote-call "SYNC-STATUS" users "CL-USER" :file users-file :buffer "users.lisp"))
         (load-form (lambda (file)
                      `(cl:handler-bind ((cl:warning (cl:function cl:muffle-warning)))
                         (cl:let ((cl:*standard-output* (cl:make-broadcast-stream))
                                  (cl:*error-output* (cl:make-broadcast-stream)))
                           (cl:load (cl:compile-file ,file)))))))
    (unwind-protect
        (progn
          (with-temp-file macros-file (insert macros))
          (with-temp-file users-file (insert users))
          (mapcar
           (lambda (result)
             (should (plist-member result :marks))
             (should-not (plist-get result :problems))
             (cl-loop for (start end status _ label) in (plist-get result :marks)
                      unless (eq status :synced)
                      collect (cons (nth 1 (split-string (substring users start end) "[ ()]+" t)) label)))
           (sly-flymake-test--run-in-sbcl
            `(cl:progn
              ,(funcall load-form macros-file) ,(funcall load-form users-file)
              (cl:list ,check
                       ,@(mapcar (lambda (step)
                                   `(cl:progn
                                     ,(pcase step
                                        (:macros (funcall load-form macros-file))
                                        (:users (funcall load-form users-file))
                                        (_ `(cl:handler-bind ((cl:warning (cl:function cl:muffle-warning)))
                                              (cl:eval (cl:read-from-string ,step)))))
                                     ,check))
                                 steps))))))
      (delete-directory dir t))))

(defconst sly-flymake-test--stale-macros "\
(eval-when (:compile-toplevel :load-toplevel :execute) (defun helper (x) (list '+ x 1)))
(defmacro mac (x) (helper x))
(declaim (inline inl inl2))
(defun inl (x) (* x 2))
(defun inl2 (x) (list (mac x)))
")

(defconst sly-flymake-test--stale-users "\
(defun u-mac (y) (mac y))
(defun u-inl (y) (inl y))
(defun u-inl2 (y) (inl2 y))
(defun u-lambda (l) (mapcar (lambda (z) (mac z)) l))
(defgeneric gf (y))
(defmethod gf ((y integer)) (mac y))
(defmacro mac2 (x) `(mac ,x))
(defun u-mac2 (y) (mac2 y))
(defun calls-u-mac (y) (u-mac y))
(defun unrelated (y) (list y))
")

(ert-deftest sly-flymake-test-sync-sbcl-stale ()
  "Code compiled with an older macro or inline function is stale, until it is
compiled again; code that only calls such code isn't."
  (sly-flymake-test--with-sbcl
    (cl-flet ((all (label) (mapcar (lambda (name) (cons name label))
                                   '("u-mac" "u-inl2" "u-lambda" "gf" "u-mac2"))))
      (should (equal (list nil
                           ;; Compiled again, but not changed.
                           nil
                           (all "stale · mac changed") nil
                           '(("u-inl" . "stale · inl changed")) nil
                           ;; Only called by the macro.
                           (all "stale · helper changed") nil)
                     (sly-flymake-test--sync-status
                      sly-flymake-test--stale-users sly-flymake-test--stale-macros
                      :macros
                      "(defmacro mac (x) (list 'list (helper x)))" :users
                      "(defun inl (x) (* x 3))" :users
                      "(defun helper (x) (list '- x 1))" :users))))))

(ert-deftest sly-flymake-test-sync-sbcl-stale-evaluated-again ()
  "Evaluating the same definition again changes nothing, nor does a helper that
is defined after the code that uses its macro."
  (sly-flymake-test--with-sbcl
    (should (equal '(nil nil nil)
                   (sly-flymake-test--sync-status
                    (concat "(defun u (y) (when (eql y 0) (mac y)))\n(defun complain (x) x)\n")
                    "(defmacro mac (x) (if (eql x 'never) (complain x) `(list ,x 1.5 \"s\")))\n"
                    "(defmacro mac (x) (if (eql x 'never) (complain x) `(list ,x 1.5 \"s\")))"
                    :macros)))))

(ert-deftest sly-flymake-test-sync-sbcl-problems ()
  "An error of our own for a form gives no mark and is reported; the others keep
theirs.  A definition that is only half typed isn't an error of ours."
  (sly-flymake-test--with-sbcl
    (let* ((text "(defun never-1 (x) x)\n(defun broken (x) x)\n(defun never-2 (x) x)")
           (check (lambda (text) (sly-flymake--remote-call "SYNC-STATUS" text "CL-USER" :file nil :buffer "x")))
           (half '("(defun" "(defun)" "(defun 3 ())" "(defun (setf) (x))" "(defun car (a . b) 1)"
                   "(defclass stream () (a . b))" "(defclass stream 3)" "(defmethod print-object)"
                   "(defmethod print-object (x) 1)" "(defmethod print-object . 3)"
                   "(defmethod print-object ((x (eql 3)) s) 1)" "(defstruct)" "(defstruct (3 4) 5)"
                   "(defstruct foo 3 . 4)" "(defpackage 4)" "(in-package 4)" "(defvar (a b))"
                   "(deftype \"x\" ())" "(defgeneric print-object)" "(defun #:foo ())" "(defstruct #:q a)"
                   "(defmacro when (x &body))" "(define-condition error (a) 3)" "(defconstant)"))
           (r (sly-flymake-test--run-in-sbcl
               `(cl:list
                 (cl:list ,@(mapcar check half))
                 (cl:let* ((name (cl:find-symbol "PRESENT-IN-IMAGE" "SLYNK-FLYMAKE")) (old (cl:fdefinition name)))
                   (cl:handler-bind ((cl:warning (cl:function cl:muffle-warning)))
                     (cl:setf (cl:fdefinition name)
                              (cl:lambda (kind name form)
                                (cl:if (cl:string= name "BROKEN") (cl:error "no such internal")
                                       (cl:funcall old kind name form)))))
                   ,(funcall check text))))))
      (cl-loop for text in half for reply in (car r)
               unless (and (plist-member reply :marks) (null (plist-get reply :problems)))
               do (ert-fail (list text reply)))
      (should (equal '(0 43) (mapcar #'car (plist-get (cadr r) :marks))))
      (should (= 1 (length (plist-get (cadr r) :problems))))
      (should (string-match-p "no such internal (in broken)" (downcase (car (plist-get (cadr r) :problems))))))))

(ert-deftest sly-flymake-test-sync-marks-problems-shown ()
  "The marks there are get drawn, and the mode line says some are missing."
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--in-lisp-buffer "(defun f ())\n(defun g ())"
      (setq-local sly-sync-marks-mode t)
      (let ((said 0))
        (cl-letf (((symbol-function 'message) (lambda (&rest _) (cl-incf said))))
          (dotimes (_ 2)
            (sly-sync-marks-refresh)
            (sly-flymake-test--answer
             '(:ok (:marks ((0 12 :stale "why" "stale · m changed")) :problems ("boom (in g)")))))
          (should (= said 1))
          (should (= 1 (length sly-sync-marks--overlays)))
          (should (string-match-p "Sync:1\\[\\?\\]" (sly-sync-marks--lighter)))
          (should (string-match-p "boom" (get-text-property 1 'help-echo (sly-sync-marks--lighter))))
          ;; All well again.
          (sly-sync-marks-refresh)
          (sly-flymake-test--answer '(:ok (:marks nil)))
          (should-not sly-sync-marks--problems)
          ;; Not what we asked for: a failure, not "nothing to mark".
          (sly-sync-marks-refresh)
          (sly-flymake-test--answer '(:ok ((0 12 :synced "m" "synced"))))
          (should (string-match-p "Bad reply" sly-sync-marks--last-error)))))))

;;;; Actions on a definition (sly-sync-marks-act and friends)

(defmacro sly-flymake-test--with-marks (text entries &rest body)
  "Run BODY in a Lisp buffer with TEXT, sync mode flag on and ENTRIES drawn.
Hidden marks are reset."
  (declare (indent 2))
  `(sly-flymake-test--in-lisp-buffer ,text
     (lisp-mode)
     (setq-local sly-sync-marks-mode t)
     (setq-local sly-sync-marks--hidden nil)
     (let ((sly-sync-marks-style 'inline) (sly-sync-marks-show-synced nil))
       (sly-sync-marks--draw ,entries)
       ;; Mode setup may have asked the (fake) Lisp for something; forget it.
       (setq sly-flymake-test--requests nil)
       ,@body)))

(defun sly-flymake-test--labels (ov)
  (mapcar #'car (sly-sync-marks--actions-for ov)))

(ert-deftest sly-flymake-test-sync-act-form-head ()
  (sly-flymake-test--in-lisp-buffer
      "(defun f (x) x)\n(defmethod g :around ((a c) b) 1)\n(defclass c (base) ((s)))\n(defvar *v* 1)\n(defstruct (point (:conc-name p-)) x y)"
    (lisp-mode)
    (let ((starts (progn (goto-char (point-min))
                         (cl-loop while (re-search-forward "^(" nil t)
                                  collect (match-beginning 0)))))
      (cl-flet ((head (i) (sly-sync-marks--form-head (nth i starts)))
                (txt (h n) (buffer-substring-no-properties (nth n h) (nth (1+ n) h))))
        (let ((h (head 0)))
          (should (equal (car h) "defun"))
          (should (equal (buffer-substring-no-properties (nth 1 h) (nth 2 h)) "f"))
          (should (equal (buffer-substring-no-properties 1 (nth 3 h)) "(defun f (x)")))
        (let ((h (head 1)))
          (should (equal (car h) "defmethod"))
          (should (equal (buffer-substring-no-properties (nth 1 h) (nth 2 h)) "g"))
          (should (string-suffix-p ":around ((a c) b)"
                                   (buffer-substring-no-properties (nth 1 h) (nth 3 h)))))
        (let ((h (head 2)))
          (should (equal (car h) "defclass"))
          (should (equal (buffer-substring-no-properties (nth 1 h) (nth 2 h)) "c")))
        (let ((h (head 3)))
          (should (equal (car h) "defvar"))
          (should (equal (buffer-substring-no-properties (nth 1 h) (nth 3 h)) "*v*")))
        (let ((h (head 4)))
          (should (equal (car h) "defstruct"))
          (should (equal (buffer-substring-no-properties (nth 1 h) (nth 2 h))
                         "(point (:conc-name p-))")))
        (should-not (sly-sync-marks--form-head (point-max)))))))

(ert-deftest sly-flymake-test-sync-act-ov-name-and-key ()
  (sly-flymake-test--with-marks "(defstruct (point (:conc-name p-)) x y)\n(cl:defun foo (a) a)"
      '((0 39 :edited "m" "edited") (40 59 :edited "m" "edited"))
    (let ((ovs (sort (copy-sequence sly-sync-marks--overlays)
                     (lambda (a b) (< (overlay-start a) (overlay-start b))))))
      (should (equal (sly-sync-marks--ov-name (car ovs)) "point"))
      (should (equal (sly-sync-marks--ov-op (car ovs)) "defstruct"))
      (should (equal (sly-sync-marks--ov-key (car ovs)) '("defstruct" . "point")))
      (should (equal (sly-sync-marks--ov-key (cadr ovs)) '("defun" . "foo"))))))

(ert-deftest sly-flymake-test-sync-act-actions-for ()
  (sly-flymake-test--with-marks "(defun f (x) x)\n(defun g (x) x)\n(defvar *v* 1)\n(defmacro m (a) a)"
      '((0 15 :missing "m" "not loaded") (16 31 :synced "m" "synced")
        (32 46 :edited "m" "edited") (47 65 :edited "m" "edited"))
    (let* ((ovs (sort (copy-sequence sly-sync-marks--overlays)
                      (lambda (a b) (< (overlay-start a) (overlay-start b)))))
           (missing (nth 0 ovs)) (synced (nth 1 ovs)) (var (nth 2 ovs)) (mac (nth 3 ovs))
           (l (sly-flymake-test--labels missing)))
      ;; missing defun
      (dolist (x '("Compile" "Step next call" "Hide this mark" "Trace (dialog)" "Who calls"))
        (should (member x l)))
      (dolist (x '("Diff with loaded version" "Describe" "Undefine" "Toggle break on next call"
                   "Disassemble"))
        (should-not (member x l)))
      ;; synced defun: no Compile, but loaded actions
      (let ((l (sly-flymake-test--labels synced)))
        (should-not (member "Compile" l))
        (dolist (x '("Describe" "Undefine" "Toggle break on next call" "Disassemble"))
          (should (member x l)))
        (should-not (member "Diff with loaded version" l)))
      ;; elsewhere
      (overlay-put synced 'sly-sync-status :elsewhere)
      (let ((l (sly-flymake-test--labels synced)))
        (should (member "Go to loaded definition" l))
        (should (member "Diff with loaded version" l))
        (should (member "Compile" l)))
      ;; defvar
      (let ((l (sly-flymake-test--labels var)))
        (should-not (member "Trace (dialog)" l))
        (should-not (member "Who calls" l))
        (should-not (member "Step next call" l))
        (should (member "Describe" l)))
      ;; defmacro
      (let ((l (sly-flymake-test--labels mac)))
        (should (member "Who calls" l))
        (should (member "Trace (dialog)" l))
        (should-not (member "Step next call" l))))))

(ert-deftest sly-flymake-test-sync-act-stale ()
  "A stale form can be compiled; its text is what is loaded, so no diff.
An edit makes it an edited one."
  (sly-flymake-test--with-marks "(defun f (x) x)" '((0 15 :stale "m" "stale · mac changed"))
    (let* ((ov (car sly-sync-marks--overlays)) (labels (sly-flymake-test--labels ov)))
      (should (member "Compile" labels))
      (should (member "Disassemble" labels))
      (should-not (member "Diff with loaded version" labels))
      (goto-char 14) (insert "y")
      (should (eq :edited (overlay-get ov 'sly-sync-status))))))

(ert-deftest sly-flymake-test-sync-act-hide ()
  (sly-flymake-test--with-marks "(defun f (x) x)" '((0 15 :edited "m" "edited"))
    (should (= (length (sly-flymake-test--hints)) 1))
    (sly-sync-marks-action-hide (sly-flymake-test--form-ov))
    (should-not (sly-flymake-test--hints))
    (should (equal sly-sync-marks--hidden '(("defun" . "f"))))
    ;; survives a redraw
    (sly-sync-marks--draw '((0 15 :edited "m" "edited")))
    (should-not (sly-flymake-test--hints))
    ;; also in the fringe styles
    (let ((sly-sync-marks-style 'left-fringe))
      (sly-sync-marks--draw '((0 15 :edited "m" "edited")))
      (should-not (overlay-get (sly-flymake-test--form-ov) 'before-string)))
    (sly-sync-marks--draw '((0 15 :edited "m" "edited")))
    (sly-sync-marks-unhide-all)
    (should-not sly-sync-marks--hidden)
    (should (= (length (sly-flymake-test--hints)) 1))
    ;; C-u M-RET
    (sly-sync-marks-action-hide (sly-flymake-test--form-ov))
    (should-not (sly-flymake-test--hints))
    (sly-sync-marks-act '(4))
    (should (= (length (sly-flymake-test--hints)) 1))))

(defun sly-flymake-test--bound-p (map key)
  "Non-nil if KEY (a key description) is bound to a command in MAP."
  (let ((b (lookup-key map (kbd key))))
    (and b (not (numberp b)))))

(ert-deftest sly-flymake-test-sync-act-keymap ()
  (should (eq (lookup-key sly-sync-marks-mode-map (kbd "M-RET")) #'sly-sync-marks-act))
  (should-not (sly-flymake-test--bound-p sly-sync-marks-mode-map "C-c C-s"))
  (should-not (sly-flymake-test--bound-p sly-sync-marks-mode-map "C-c M-k"))
  (should-not (sly-flymake-test--bound-p sly-sync-marks-mode-map "C-c C-]"))
  (should-not (sly-flymake-test--bound-p sly-flymake-mode-map "C-c C-h"))
  (should-not (sly-flymake-test--bound-p sly-flymake-mode-map "C-c C-n")))

(ert-deftest sly-flymake-test-sync-act-hint-props ()
  (sly-flymake-test--with-marks "(defun f (x) x)" '((0 15 :edited "m" "edited"))
    (let* ((ov (sly-flymake-test--form-ov))
           (str (overlay-get (overlay-get ov 'sly-sync-hint) 'after-string))
           (i (string-match "◦" str)))
      (should (eq (get-text-property i 'keymap str) sly-sync-marks-hint-map))
      (should (eq (get-text-property i 'sly-sync-ov str) ov))
      (should (get-text-property i 'mouse-face str))
      (should (eq (lookup-key sly-sync-marks-hint-map [mouse-1]) #'sly-sync-marks-act-at-click)))))

(defun sly-flymake-test--click (pos)
  (list 'down-mouse-3 (list (selected-window) pos '(0 . 0) 0)))

(ert-deftest sly-flymake-test-sync-act-context-menu ()
  (sly-flymake-test--with-marks "(defun f (x) x)\n;; outside\n" '((0 15 :edited "m" "edited"))
    (let ((menu (sly-sync-marks-context-menu (make-sparse-keymap) (sly-flymake-test--click 5))))
      (should (lookup-key menu [sly-sync-marks]))
      (should (lookup-key menu [sly-sync-marks sly-sync-Compile])))
    (let ((menu (sly-sync-marks-context-menu (make-sparse-keymap) (sly-flymake-test--click 20))))
      (should-not (lookup-key menu [sly-sync-marks]))
      (should (equal menu (make-sparse-keymap))))
    (should (memq #'sly-sync-marks-context-menu
                  (let ((context-menu-functions nil))
                    (add-hook 'context-menu-functions #'sly-sync-marks-context-menu 20 t)
                    context-menu-functions)))))

(ert-deftest sly-flymake-test-sync-act-embark-target ()
  (sly-flymake-test--with-marks "(defun f (x)\n  (body 1))" '((0 24 :edited "m" "edited"))
    (goto-char 8)                       ; on the name
    (let ((tg (sly-sync-marks-embark-target)))
      (should (eq (car tg) 'sly-sync-form))
      (should (equal (nth 1 tg) "f"))
      (should (= (nth 2 tg) 1))
      (should (= (cdr (cdr (cdr tg))) 25)))
    (goto-char 13)                      ; end of header
    (should (sly-sync-marks-embark-target))
    (goto-char 18)                      ; in body
    (should-not (sly-sync-marks-embark-target))
    (let ((sly-sync-marks-mode nil))
      (goto-char 8)
      (should-not (sly-sync-marks-embark-target))))
  (should (eq (lookup-key sly-sync-marks-embark-map "c") #'sly-sync-marks-action-compile))
  (when (featurep 'embark)
    (should (memq #'sly-sync-marks-embark-target embark-target-finders))
    (should (eq (cdr (assq 'sly-sync-form embark-keymap-alist)) 'sly-sync-marks-embark-map))))

(ert-deftest sly-flymake-test-undefine-symbol ()
  ;; Embark target: any symbol, only in SLY buffers.
  (with-temp-buffer                     ; fundamental-mode: not a SLY buffer
    (insert "(mapcar f xs)")
    (goto-char 3)
    (should-not (sly-sync-marks-embark-symbol-target))
    (lisp-mode)
    (setq-local sly-editing-mode t)
    (should (equal (sly-sync-marks-embark-symbol-target) '(sly-symbol "mapcar" 2 . 8))))
  (should (eq (lookup-key sly-sync-marks-symbol-embark-map "U") #'sly-sync-marks-undefine))
  ;; Kind picks the operation; both kinds asks which.
  (let (evals undefined)
    (cl-letf (((symbol-function 'sly-eval)
               (lambda (form) (push form evals) (if (cdr evals) nil '("function" "variable"))))
              ((symbol-function 'completing-read) (lambda (&rest _) "variable"))
              ((symbol-function 'yes-or-no-p) (lambda (_) t))
              ((symbol-function 'sly-undefine-function) (lambda (n) (setq undefined n))))
      (sly-sync-marks-undefine "foo")
      (should-not undefined)
      (should (string-match-p "makunbound" (prin1-to-string (car evals)))))
    (setq evals nil)
    (cl-letf (((symbol-function 'sly-eval) (lambda (_) '("macro")))
              ((symbol-function 'yes-or-no-p) (lambda (_) t))
              ((symbol-function 'sly-undefine-function) (lambda (n) (setq undefined n))))
      (sly-sync-marks-undefine "bar")
      (should (equal undefined "bar")))
    (cl-letf (((symbol-function 'sly-eval) (lambda (_) nil)))
      (should-error (sly-sync-marks-undefine "baz") :type 'user-error))))

(ert-deftest sly-flymake-test-sync-act-choose ()
  (sly-flymake-test--with-marks "(defun f (x) x)" '((0 15 :edited "m" "edited"))
    (let (prompt coll)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (p c &rest _) (setq prompt p coll c) "Hide this mark")))
        (sly-sync-marks--choose (sly-flymake-test--form-ov)))
      (should (string-match-p "f (edited)" prompt))
      (should (member "Compile" coll))
      (should-not (sly-flymake-test--hints)))
    ;; M-RET path goes through form-at-point
    (sly-sync-marks-unhide-all)
    (goto-char 10)
    (let (chosen)
      (cl-letf (((symbol-function 'sly-sync-marks--choose) (lambda (ov) (setq chosen ov))))
        (sly-sync-marks-act))
      (should (eq chosen (sly-flymake-test--form-ov))))
    (goto-char (point-max))
    (insert "\n;; x")
    ;; Point after the form still finds it (beginning-of-defun); never prompt in a test.
    (cl-letf (((symbol-function 'sly-sync-marks--choose) #'ignore))
      (sly-sync-marks-act))
    (erase-buffer)
    (insert ";; no form")
    (should-error (sly-sync-marks-act) :type 'user-error)))

(ert-deftest sly-flymake-test-sync-act-diff ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--with-marks "(defun f (x) (car x))" '((0 21 :edited "m" "edited"))
      (let (args)
        (cl-letf (((symbol-function 'diff-buffers) (lambda (&rest a) (setq args a))))
          (sly-sync-marks-action-diff (sly-flymake-test--form-ov))
          (should (= (length sly-flymake-test--requests) 1))
          (let ((printed (prin1-to-string (car (car sly-flymake-test--requests)))))
            (should (string-match-p "LOADED-SOURCE" printed)))
          (sly-flymake-test--answer '(:ok (:text "(defun f (x) x)" :origin "compiled from b")))
          (should args)
          (let ((old (car args)) (new (cadr args)))
            (unwind-protect
                (progn
                  (should (equal (with-current-buffer old (buffer-string)) "(defun f (x) x)\n"))
                  (should (equal (with-current-buffer new (buffer-string)) "(defun f (x) (car x))\n"))
                  (should (string-match-p "compiled from b" (buffer-name old))))
              (kill-buffer old) (kill-buffer new))))))))

(ert-deftest sly-flymake-test-sync-act-diff-none-and-failed ()
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--with-marks "(defun f (x) x)" '((0 15 :edited "m" "edited"))
      (let ((called nil) (msgs nil))
        (cl-letf (((symbol-function 'diff-buffers) (lambda (&rest _) (setq called t)))
                  ((symbol-function 'message)
                   (lambda (f &rest a) (push (apply #'format f a) msgs))))
          (sly-sync-marks-action-diff (sly-flymake-test--form-ov))
          (sly-flymake-test--answer '(:ok (:none "Not loaded, so there is nothing to compare with")))
          (should-not called)
          (should (cl-some (lambda (m) (string-match-p "Nothing to diff with: Not loaded" m)) msgs))
          (setq msgs nil)
          (sly-sync-marks-action-diff (sly-flymake-test--form-ov))
          (sly-flymake-test--answer '(:ok (:failed "boom")))
          (should-not called)
          (should (cl-some (lambda (m) (string-match-p "Diff: boom" m)) msgs)))))))

(ert-deftest sly-flymake-test-sync-act-set-break ()
  (sly-flymake-test--with-fake-lisp
    (dolist (how '(:on :off :toggle))
      (setq sly-flymake-test--requests nil)
      (sly-sync-marks--set-break "sq" how)
      (should (= (length sly-flymake-test--requests) 1))
      (let ((printed (prin1-to-string (car (car sly-flymake-test--requests)))))
        (should (string-match-p "trace" (downcase printed)))
        (should (string-match-p ":break" printed))
        (should (string-match-p "untrace" (downcase printed)))))
    ;; reply is echoed
    (let (msg)
      (cl-letf (((symbol-function 'message) (lambda (f &rest a) (setq msg (apply #'format f a)))))
        (sly-flymake-test--answer '(:ok "Will break on the next call to SQ")))
      (should (equal msg "Will break on the next call to SQ")))))

(ert-deftest sly-flymake-test-sync-act-step ()
  "Compile with the debug policy, then break once compilation finishes."
  (sly-flymake-test--with-fake-lisp
    (sly-flymake-test--with-marks "(defun sq (x) x)" '((0 16 :missing "m" "not loaded"))
      (let ((sly-compilation-finished-hook nil) compiled)
        (defvar sly-compilation-policy)
        (cl-letf (((symbol-function 'sly-compute-policy) (lambda (x) (list :pol x)))
                  ((symbol-function 'sly-sync-marks--compile-region)
                   (lambda (s e) (setq compiled (list s e sly-compilation-policy)))))
          (let ((sly-compilation-policy nil))
            (sly-sync-marks-action-step (sly-flymake-test--form-ov))))
        (should (equal (nth 2 compiled) '(:pol (4))))
        (should (= (length sly-compilation-finished-hook) 1))
        (should-not sly-flymake-test--requests)
        (run-hook-with-args 'sly-compilation-finished-hook nil)
        (should (= (length sly-flymake-test--requests) 1))
        ;; one-shot
        (should-not sly-compilation-finished-hook)
        (run-hook-with-args 'sly-compilation-finished-hook nil)
        (should (= (length sly-flymake-test--requests) 1))))))

(ert-deftest sly-flymake-test-sync-act-typed-completion-remote-forms ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "typed-completion.el"
                                            (file-name-directory (locate-library "sly-flymake-test"))))
    (should-not (search-forward "cl-user::" nil t))
    (goto-char (point-min))
    (should (search-forward "(sly-cl-forms-call" nil t))))

(ert-deftest sly-flymake-test-cl-forms-sbcl-interns-nothing-in-cl-user ()
  "Lambdas sent with `sly-cl-forms-call' leave no symbols in CL-USER."
  (sly-flymake-test--with-sbcl
    (let ((r (sly-flymake-test--run-in-sbcl
              `(cl:let ((cl-user::before (cl:let ((n 0)) (cl:do-symbols (s "CL-USER") (cl:incf n)) n)))
                 (cl:list ,(sly-cl-forms-call '(lambda (x) (let ((slyfly-tmp-var (* 2 x))) slyfly-tmp-var)) 21)
                          ,(sly-cl-forms-guard '(cl:error "boom"))
                          (cl:find-symbol "SLYFLY-TMP-VAR" "CL-USER")
                          (cl:= cl-user::before
                                (cl:let ((n 0)) (cl:do-symbols (s "CL-USER") (cl:incf n)) n)))))))
      (should (equal (nth 0 r) 42))
      (should (equal (nth 1 r) '(:failed "boom")))
      (should-not (nth 2 r))
      (should (eq (nth 3 r) t)))))

(ert-deftest sly-flymake-test-sync-act-sbcl-loaded-source-not-loaded ()
  (sly-flymake-test--with-sbcl
    (let ((r (sly-flymake-test--run-in-sbcl
              (sly-flymake--remote-call "LOADED-SOURCE" "(defun slyfly-never-defined-q (x) x)"
                                        "CL-USER" 0))))
      (should (eq (car r) :none))
      (should (string-match-p "not loaded" (downcase (cadr r)))))))

(ert-deftest sly-flymake-test-sync-act-sbcl-loaded-source-from-file ()
  (sly-flymake-test--with-sbcl
    (let* ((dir (make-temp-file "slyfly-ls" t))
           (path (expand-file-name "ls.lisp" dir))
           (text "(defun slyfly-ls-f (x) (* x 2))\n"))
      (unwind-protect
          (progn
            (with-temp-file path (insert text))
            (let ((r (sly-flymake-test--run-in-sbcl
                      (sly-flymake--remote-call "LOADED-SOURCE" text "CL-USER" 0 :file path)
                      (format "(cl:progn (cl:load %S) ~~A)" path))))
              (should (equal (plist-get r :text) "(defun slyfly-ls-f (x) (* x 2))"))
              (should (equal (plist-get r :origin) "ls.lisp"))))
        (delete-directory dir t)))))

;;;; Remote Lisp (can't see Emacs files)

(defun sly-flymake-test--copy-lisp-file ()
  "A temp copy of the Lisp side; the caller deletes it."
  (let ((f (make-temp-file "slynk-flymake" nil ".lisp")))
    (copy-file sly-flymake-lisp-file f t)
    f))

(ert-deftest sly-flymake-test-load-form-sends-text-once-per-connection ()
  (sly-flymake-test--with-fake-lisp
    (let* ((sly-flymake-fasl-directory t)
           (text (with-temp-buffer (insert-file-contents sly-flymake-lisp-file) (buffer-string)))
           (form (sly-flymake--load-form sly-flymake-lisp-file "SLYNK-FLYMAKE")))
      (should (member text (flatten-tree form)))
      (should-not (member sly-flymake-lisp-file (flatten-tree form)))
      ;; The second time only waits for a load still running in another request.
      (let ((again (sly-flymake--load-form sly-flymake-lisp-file "SLYNK-FLYMAKE")))
        (should-not (member text (flatten-tree again)))
        (should (equal again (sly-cl-forms-wait-form "SLYNK-FLYMAKE"))))
      ;; Another package is tracked separately.
      (should (sly-flymake--load-form sly-flymake-lisp-file "OTHER"))
      ;; A failed request means the Lisp may not have it: send again.
      (sly-flymake--eval-async '(cl:+ 1 2) #'ignore)
      (sly-flymake-test--answer '(:abort nil))
      (should (sly-flymake--load-form sly-flymake-lisp-file "SLYNK-FLYMAKE")))))

(ert-deftest sly-flymake-test-fasl-name-depends-on-files-before ()
  "The type checker's fasl has code from the conditions file's macros in it."
  (let ((conditions (sly-flymake-test--copy-lisp-file)))
    (cl-flet ((form () (sly-cl-forms-load-form sly-flymake-types-file "SLYNK-TYPES" nil t (list conditions))))
      (unwind-protect
          (let ((before (form)))
            (should (equal before (form)))
            (write-region "\n;; changed\n" nil conditions t 'quiet)
            (should-not (equal before (form))))
        (delete-file conditions)))))

(ert-deftest sly-flymake-test-sbcl-load-form-without-emacs-file ()
  "The Lisp can't see the file: the text in the form is enough."
  (sly-flymake-test--with-sbcl
    (let* ((copy (sly-flymake-test--copy-lisp-file))
           (form `(cl:progn ,(sly-flymake--load-form sly-flymake-internals-file "SLYNK-INTERNALS")
                            ,(sly-flymake--load-form copy "SLYNK-FLYMAKE")))
           ;; Not found by accident next to the test.
           (default-directory temporary-file-directory)
           (probe "(cl:progn ~A (cl:and (cl:find-package \"SLYNK-FLYMAKE\") t))"))
      (delete-file copy)
      (should-not (file-exists-p copy))
      (should (eq t (sly-flymake-test--run-in-sbcl form probe)))
      (should (string-match-p (format "\\`%s-[0-9a-f]\\{12\\}-.+\\.fasl\\'"
                                      (file-name-base copy))
                              (car (directory-files sly-flymake-fasl-directory nil "\\.fasl\\'")))))))

(ert-deftest sly-flymake-test-sbcl-wait-form-waits-for-load ()
  "A request told not to send the file waits until another has loaded it."
  (sly-flymake-test--with-sbcl
    (let ((file (make-temp-file "slyfly-slow" nil ".lisp"
                                "(defpackage #:slyfly-slow (:use #:cl))
(in-package #:slyfly-slow)
(sleep 1)
(defun ready () 42)
")))
      (unwind-protect
          (let ((load-form (sly-cl-forms-load-form file "SLYFLY-SLOW" nil nil)))
            (dolist (second (list (sly-cl-forms-wait-form "SLYFLY-SLOW") load-form))
              (should (eql 42
                           (sly-flymake-test--run-in-sbcl
                           `(cl:progn
                             (sb-thread:make-thread (cl:lambda cl:nil ,load-form))
                             (cl:sleep 0.3)
                             ,second
                             (cl:funcall (cl:find-symbol "READY" "SLYFLY-SLOW"))))))))
        (delete-file file)))))

(ert-deftest sly-flymake-test-sbcl-load-form-nil-directory-loads-text ()
  (sly-flymake-test--with-sbcl
    (let* ((sly-flymake-fasl-directory nil)
           (form (sly-flymake--load-form sly-flymake-lisp-file "SLYNK-FLYMAKE"))
           (probe "(cl:progn ~A (cl:and (cl:find-package \"SLYNK-FLYMAKE\") t))"))
      (should (eq t (sly-flymake-test--run-in-sbcl form probe))))))

(ert-deftest sly-flymake-test-filenames-use-sly-translation ()
  (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () 'sly))
            ((symbol-function 'sly-to-lisp-filename) (lambda (f) (concat "/docker" f)))
            ((symbol-function 'sly-from-lisp-filename)
             (lambda (f) (string-remove-prefix "/docker" f))))
    (should (equal (sly-flymake--lisp-filename "/home/u/x.lisp") "/docker/home/u/x.lisp"))
    (should (equal (sly-flymake--emacs-filename "/docker/home/u/x.lisp") "/home/u/x.lisp")))
  (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () nil)))
    (should (equal (sly-flymake--lisp-filename "/a/b") "/a/b"))
    (should (equal (sly-flymake--emacs-filename "/a/b") "/a/b"))))

(ert-deftest sly-flymake-test-sync-marks-sends-translated-file ()
  (sly-flymake-test--with-fake-lisp
    (cl-letf (((symbol-function 'sly-flymake--lisp-filename) (lambda (f) (concat "/docker" f))))
      (sly-flymake-test--in-lisp-buffer "(defun f ())"
        (setq-local sly-sync-marks-mode t)
        (setq buffer-file-name "/home/u/x.lisp")
        (unwind-protect (sly-sync-marks-refresh)
          (setq buffer-file-name nil))
        (should (member "/docker/home/u/x.lisp"
                        (flatten-tree (car (car sly-flymake-test--requests)))))))))

;;;; Global cleanup

(defmacro sly-flymake-test--with-clean-hooks (&rest body)
  "Run BODY with the global hooks and the timers empty, and no Lisp."
  (declare (indent 0))
  `(let ((sly-transcript-stop-hook nil)
         (slime-transcript-stop-hook nil)
         (sly-flymake--recheck-timer nil)
         (sly-compilation-finished-hook nil)
         (slime-compilation-finished-hook nil)
         (sly-connected-hook nil)
         (slime-connected-hook nil)
         (sly-net-process-close-hooks nil)
         (slime-net-process-close-hooks nil)
         (sly-sync-marks--timer nil))
     (unwind-protect
         (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () nil)))
           ,@body)
       (sly-flymake--cancel-recheck)
       (when (timerp sly-sync-marks--timer) (cancel-timer sly-sync-marks--timer)))))

(defun sly-flymake-test--all-hooks ()
  "All the global hook values, as a list."
  (list sly-transcript-stop-hook slime-transcript-stop-hook
        sly-compilation-finished-hook slime-compilation-finished-hook
        sly-connected-hook slime-connected-hook
        sly-net-process-close-hooks slime-net-process-close-hooks))

(ert-deftest sly-flymake-test-mode-off-removes-global-hooks ()
  (sly-flymake-test--with-clean-hooks
    (with-temp-buffer
      (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list (current-buffer))))
                ((symbol-function 'trusted-content-p) (lambda () t)))
        (sly-flymake-mode 1)
        (should (memq #'sly-flymake--restart-all sly-connected-hook))
        (should (sly-flymake--mode-in-use-p))
        (sly-flymake-mode -1)
        (should-not (sly-flymake--mode-in-use-p))
        (should-not (cl-some #'identity (sly-flymake-test--all-hooks)))))))

(ert-deftest sly-flymake-test-mode-off-keeps-hooks-while-in-use ()
  (sly-flymake-test--with-clean-hooks
    (let ((a (generate-new-buffer " *slyfly-a*"))
          (b (generate-new-buffer " *slyfly-b*")))
      (unwind-protect
          (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list a b)))
                    ((symbol-function 'trusted-content-p) (lambda () t)))
            (with-current-buffer a (sly-flymake-mode 1))
            (with-current-buffer b (sly-flymake-mode 1))
            (with-current-buffer a (sly-flymake-mode -1))
            (should (memq #'sly-flymake--restart-all sly-connected-hook))
            (with-current-buffer b (sly-flymake-mode -1))
            (should-not (cl-some #'identity (sly-flymake-test--all-hooks))))
        (kill-buffer a)
        (kill-buffer b)))))

(ert-deftest sly-flymake-test-sync-marks-mode-off-cancels-timer-and-hooks ()
  (sly-flymake-test--with-clean-hooks
    (with-temp-buffer
      (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list (current-buffer)))))
        (sly-sync-marks-mode 1)
        (should (timerp sly-sync-marks--timer))
        (should (memq #'sly-sync-marks--refresh-all sly-connected-hook))
        (should (sly-sync-marks--mode-in-use-p))
        (sly-sync-marks-mode -1)
        (should-not (sly-sync-marks--mode-in-use-p))
        (should-not sly-sync-marks--timer)
        (should-not (cl-some #'identity (sly-flymake-test--all-hooks)))))))

;;;; Rechecking when the image changes

(defmacro sly-flymake-test--counting-checks (&rest body)
  "Run BODY in a buffer on screen with `sly-flymake-mode' on.
In BODY, `checked' lists the buffers that Flymake was started in since."
  (declare (indent 0))
  `(sly-flymake-test--with-clean-hooks
     (let ((buffer (generate-new-buffer " *slyfly-shown*")) (checked nil))
       (unwind-protect
           (save-window-excursion
             (switch-to-buffer buffer)
             (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list buffer)))
                       ((symbol-function 'trusted-content-p) (lambda () t))
                       ((symbol-function 'flymake-start)
                        (lambda (&rest _) (push (current-buffer) checked))))
               (sly-flymake-mode 1)
               (setq checked nil)
               ,@body))
         (with-current-buffer buffer (sly-flymake-mode -1))
         (advice-remove 'sly-mrepl--insert-prompt #'sly-flymake--after-eval)
         (kill-buffer buffer)))))

(defun sly-flymake-test--fire-recheck ()
  "Run the recheck timer's function now, if there is a timer."
  (when (timerp sly-flymake--recheck-timer)
    (cancel-timer sly-flymake--recheck-timer)
    (sly-flymake--recheck-visible)))

(ert-deftest sly-flymake-test-recheck-after-compile-and-load ()
  (sly-flymake-test--counting-checks
    (run-hook-with-args 'sly-compilation-finished-hook t nil nil nil)
    (should-not checked)                ; not until the timer
    (sly-flymake-test--fire-recheck)
    (should (equal checked (list buffer)))
    ;; What C-c C-l runs when the load is done.
    (run-hooks 'sly-transcript-stop-hook)
    (sly-flymake-test--fire-recheck)
    (should (equal checked (list buffer buffer)))))

(ert-deftest sly-flymake-test-recheck-timer-runs ()
  "By itself, although Emacs is idle all along."
  (sly-flymake-test--counting-checks
    (run-hooks 'sly-transcript-stop-hook)
    (with-timeout (5) (while (not checked) (accept-process-output nil 0.05)))
    (should (equal checked (list buffer)))
    (should-not sly-flymake--recheck-timer)))

(ert-deftest sly-flymake-test-recheck-once-after-many-prompts ()
  (cl-letf (((symbol-function 'sly-mrepl--insert-prompt) (lambda (&rest _) 'prompt)))
    (sly-flymake-test--counting-checks
      (let ((timers (length timer-list)))
        (dotimes (_ 3) (should (eq (sly-mrepl--insert-prompt "CL-USER" "CL-USER" 0) 'prompt)))
        (should (= (length timer-list) (1+ timers))))
      (sly-flymake-test--fire-recheck)
      (should (equal checked (list buffer)))
      (sly-flymake-mode -1)
      (should-not (advice-member-p #'sly-flymake--after-eval 'sly-mrepl--insert-prompt)))))

(ert-deftest sly-flymake-test-recheck-skips-hidden-buffers ()
  (sly-flymake-test--counting-checks
    (switch-to-buffer (get-buffer-create "*scratch*"))
    (run-hooks 'sly-transcript-stop-hook)
    (sly-flymake-test--fire-recheck)
    (should-not checked)))

(ert-deftest sly-flymake-test-recheck-after-eval-off ()
  (sly-flymake-test--counting-checks
    (let ((sly-flymake-recheck-after-eval nil) (tick sly-flymake--image-tick))
      (run-hooks 'sly-transcript-stop-hook)
      (should-not sly-flymake--recheck-timer)
      ;; But the next check knows.
      (should (> sly-flymake--image-tick tick)))))

(ert-deftest sly-flymake-test-mode-off-cancels-recheck ()
  (sly-flymake-test--counting-checks
    (run-hooks 'sly-transcript-stop-hook)
    (should (timerp sly-flymake--recheck-timer))
    (sly-flymake-mode -1)
    (should-not sly-flymake--recheck-timer)))

(ert-deftest sly-flymake-test-image-change-clears-every-buffers-cache ()
  "Not only that of the first buffer checked after it."
  (sly-flymake-test--with-fake-lisp
    (let ((sly-flymake--image-tick (1+ sly-flymake--image-tick)))
      (cl-flet ((sent () (prin1-to-string (caar sly-flymake-test--requests))))
        (dotimes (_ 2)
          (sly-flymake-test--in-lisp-buffer "(foo)"
            (sly-flymake-backend #'ignore)
            (should (string-match-p ":clear-cache cl:t" (sent)))
            (sly-flymake-test--answer '(:ok (:diagnostics nil)))
            (sly-flymake-backend #'ignore)
            (should (string-match-p ":clear-cache cl:nil" (sent)))))))))

(provide 'sly-flymake-test)
;;; sly-flymake-test.el ends here
