;;; sly-flymake-test.el --- Tests for sly-flymake and sly-sync-marks  -*- lexical-binding: t; -*-

;; Most tests stub the connection: `sly-dispatch-event' is replaced by a
;; function that records each request, and the test answers it by calling
;; the recorded continuation with (:ok ...) or (:abort ...), as SLY would.
;;
;; The `sly-flymake-test-sbcl-*' tests run the exact form Emacs would send
;; in a real SBCL (skipped when sbcl isn't on PATH).
;;
;; Run:
;;   emacsclient --eval '(progn (load "/path/to/sly-flymake-test.el") (ert-run-tests-batch "^sly-flymake-test"))'

(require 'ert)
(require 'cl-lib)
(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (load (expand-file-name "sly-flymake" dir) nil t)
  (load (expand-file-name "sly-sync-marks" dir) nil t))

;;;; Fake connection

(defvar sly-flymake-test--requests nil
  "Requests sent, newest first: (FORM PACKAGE THREAD CONTINUATION).")

(defmacro sly-flymake-test--with-fake-lisp (&rest body)
  "Run BODY as if connected to a Lisp that answers only when told to."
  (declare (indent 0))
  `(let ((sly-flymake-test--requests nil)
         (sly-flymake-timeout nil))
     (cl-letf (((symbol-function 'sly-flymake--backend) (lambda () 'sly))
               ((symbol-function 'sly-current-package) (lambda () nil))
               ((symbol-function 'sly-dispatch-event)
                (lambda (event &rest _)
                  (pcase event
                    (`(:emacs-rex ,form ,package ,thread ,k)
                     (push (list form package thread k) sly-flymake-test--requests))
                    (_ (error "Unexpected event %S" event))))))
       ,@body)))

(defun sly-flymake-test--answer (reply &optional request)
  "Answer REQUEST (default: the newest) with REPLY, e.g. (:ok VALUE)."
  (funcall (nth 3 (or request (car sly-flymake-test--requests))) reply))

(defmacro sly-flymake-test--in-lisp-buffer (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (setq-local sly-flymake-mode t)  ; for the hooks that look for the mode
     ;; A temp buffer has no file, so Emacs 30+ would call it untrusted.
     (cl-letf (((symbol-function 'trusted-content-p) (lambda () t)))
       ,@body)))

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
    (should (eq (car form) 'cl:handler-case))
    (should (assq 'cl:serious-condition (cddr form)))
    (should (string-match-p ":sbcl" (prin1-to-string form)))))

(ert-deftest sly-flymake-test-remote-forms-intern-nothing-in-user-package ()
  "Every symbol sent is package-qualified or a keyword."
  (let ((sly-flymake-fasl-directory "/tmp/x/"))
    (dolist (form (list (sly-flymake--form "(foo)" "CL-USER" t)
                        (sly-flymake--set-notes-form)))
      (dolist (sym (flatten-tree form))
        (when (and (symbolp sym) sym)
          (should (or (keywordp sym) (eq sym 'quote)
                      (string-match-p ":" (symbol-name sym)))))))))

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
       (unwind-protect (progn ,@body)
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
    ;; Not SBCL: refuse before loading anything.
    (let ((r (sly-flymake-test--run-in-sbcl
              (sly-flymake--remote-call "CHECK-BUFFER" "(foo)" "CL-USER")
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

(provide 'sly-flymake-test)
;;; sly-flymake-test.el ends here
