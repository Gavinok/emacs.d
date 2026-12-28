;;; sly-affected-tests.el --- Rerun only the tests your changes reach  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Works with SLY (and SLIME) on SBCL, for FiveAM test suites.  The Lisp
;; side is slynk-affected-tests.lisp; the transport is shared with
;; sly-flymake.  As a SLY contrib:
;;   (add-to-list 'load-path "/path/to/this/directory")
;;   (add-to-list 'sly-contribs 'sly-affected-tests 'append)
;;
;; Nothing is bound.  Commands worth a key, with suggestions that are free
;; in SLY:
;;   `sly-affected-tests-run'      run the tests that reach what changed
;;   `sly-affected-tests-run-all'  run every test and relearn
;; for example:
;;   (with-eval-after-load 'sly
;;     (define-key sly-mode-map (kbd "C-c C-a") #'sly-affected-tests-run)
;;     (define-key sly-mode-map (kbd "C-c M-a") #'sly-affected-tests-run-all))
;; In the *sly-affected-tests* buffer, g reruns and G runs every test.
;;
;; With `sly-sync-marks' loaded, "Run affected tests" is also one of the
;; actions on a definition (M-RET, right-click), and T in its Embark map.
;;
;; "Changed" means compiled since the last run with different source text,
;; however it was compiled: C-c C-c, C-c C-k, the REPL or ASDF.  The first
;; run is a full run, which records what every test calls.  After that a
;; run picks tests from SBCL's cross-reference data plus that recording, so
;; it finds tests that reach a definition through a macro, an inline
;; function, a special variable, a struct, FUNCALL of a computed name or a
;; table of functions.
;;
;; When a macro or inline function changed, the functions that expanded it
;; still hold the old code, so the run recompiles them first
;; (`sly-affected-tests-recompile-callers').
;;
;; `sly-affected-tests-auto-mode' runs the affected tests after each compile.
;;
;; Only FiveAM is supported.  Other frameworks plug in on the Lisp side by
;; adding methods to the generic functions in slynk-affected-tests.lisp.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'sly-flymake)

(declare-function sly-compile-region "sly")
(declare-function slime-compile-region "slime")
(declare-function sly-edit-definition "sly")
(defvar sly-compilation-finished-hook)
(defvar slime-compilation-finished-hook)
(defvar sly-net-process-close-hooks)
(defvar slime-net-process-close-hooks)

(defgroup sly-affected-tests nil
  "Rerun the tests that recent changes reach."
  :group 'sly :prefix "sly-affected-tests-")

(defvar sly-affected-tests--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defcustom sly-affected-tests-lisp-file
  (expand-file-name "slynk-affected-tests.lisp" sly-affected-tests--dir)
  "The Lisp side, loaded into the image on first use.
It is compiled to `sly-flymake-fasl-directory' like the other Lisp sides."
  :type 'file)

(defcustom sly-affected-tests-recompile-callers t
  "Recompile functions that still hold old code.
Those are callers of a changed macro or inline function."
  :type 'boolean)

(defcustom sly-affected-tests-packages nil
  "Extra packages to watch, as strings.
The packages that define tests, the packages they use, and packages whose
names share their stem (DEMO for DEMO/TESTS) are watched already."
  :type '(repeat string))

(defcustom sly-affected-tests-show-passes nil
  "Pop up the results buffer even when every test passed."
  :type 'boolean)

(defcustom sly-affected-tests-timeout 300
  "Seconds to wait for the Lisp to answer before giving up on a run.
Unlike `sly-flymake-timeout' this has to cover running the tests, so it is
longer.  A run that times out is forgotten, and its late reply ignored.
nil waits forever."
  :type '(choice (const :tag "Wait forever" nil) number))

(defvar sly-affected-tests--running nil
  "Non-nil while a run is under way, from the plan to the report.")
(defvar sly-affected-tests--request 0 "Counter that gives each request an id.")
(defvar sly-affected-tests--in-flight nil "Id of the request awaiting a reply.")
(defvar sly-affected-tests--watchdog nil)
(defvar sly-affected-tests--wait-timer nil)
(defvar sly-affected-tests--compiles 0 "Compilations finished since the recompile began.")
(defvar sly-affected-tests-last-result nil
  "The last result plist, for inspection and tests.")

;;;; Talking to Lisp

(defun sly-affected-tests--quote (list)
  "A form that evaluates to LIST, a list of strings."
  (if list (list 'cl:quote list) 'cl:nil))

(defun sly-affected-tests--call (function &rest args)
  "Return a form that loads the Lisp side if needed, then calls FUNCTION.
FUNCTION (a string) names a function in slynk-affected-tests; ARGS are its
arguments.  Failures come back as (:failed MESSAGE), so a failed call never
opens the debugger, and a Lisp other than SBCL is refused."
  (sly-cl-forms-guard
   `(cl:if (cl:not (cl:member :sbcl cl:*features*))
              (cl:list :failed (cl:format cl:nil "slynk-affected-tests needs SBCL, but this Lisp is ~A"
                                          (cl:lisp-implementation-type)))
              (cl:progn
                ,(sly-flymake--load-form sly-affected-tests-lisp-file "SLYNK-AFFECTED-TESTS")
                (cl:setf (cl:symbol-value
                          (cl:find-symbol "*EXTRA-PACKAGES*" "SLYNK-AFFECTED-TESTS"))
                         ,(sly-affected-tests--quote sly-affected-tests-packages))
                (cl:funcall (cl:or (cl:find-symbol ,function "SLYNK-AFFECTED-TESTS")
                                   (cl:error "SLYNK-AFFECTED-TESTS has no function ~A; is ~A out of date?"
                                             ,function
                                             ,(file-name-nondirectory sly-affected-tests-lisp-file)))
                            ,@args)))))

(defun sly-affected-tests--finish ()
  "Forget the run in progress: timers, hooks and the busy mark."
  (when (timerp sly-affected-tests--watchdog) (cancel-timer sly-affected-tests--watchdog))
  (when (timerp sly-affected-tests--wait-timer) (cancel-timer sly-affected-tests--wait-timer))
  (remove-hook 'sly-compilation-finished-hook #'sly-affected-tests--count-compile)
  (remove-hook 'slime-compilation-finished-hook #'sly-affected-tests--count-compile)
  (remove-hook 'sly-net-process-close-hooks #'sly-affected-tests--connection-closed)
  (remove-hook 'slime-net-process-close-hooks #'sly-affected-tests--connection-closed)
  (setq sly-affected-tests--watchdog nil
        sly-affected-tests--wait-timer nil
        sly-affected-tests--in-flight nil
        sly-affected-tests--running nil))

(defun sly-affected-tests--fail (message)
  "End the run and say MESSAGE."
  (sly-affected-tests--finish)
  (message "Affected tests: %s" message))

(defun sly-affected-tests--timeout (id)
  "Give up on request ID if it is still the one awaited."
  (when (eql id sly-affected-tests--in-flight)
    (sly-affected-tests--fail
     (format "No reply from the Lisp after %ss (see `sly-affected-tests-timeout')"
             sly-affected-tests-timeout))))

(defun sly-affected-tests--connection-closed (&rest _)
  "End the run when the connection to the Lisp goes away."
  (when sly-affected-tests--running
    (sly-affected-tests--fail "The connection to the Lisp closed")))

(defun sly-affected-tests--ask (form cont)
  "Evaluate FORM in the Lisp, then call CONT with the reply.
A failed or aborted call, a timeout or a closed connection end the run
instead.  A reply to a request that was given up on is ignored."
  (let ((id (cl-incf sly-affected-tests--request)))
    (when (timerp sly-affected-tests--watchdog) (cancel-timer sly-affected-tests--watchdog))
    (setq sly-affected-tests--in-flight id
          sly-affected-tests--watchdog
          (and sly-affected-tests-timeout
               (run-at-time sly-affected-tests-timeout nil #'sly-affected-tests--timeout id)))
    (sly-flymake--eval-async
     form
     (lambda (reply)
       (when (eql id sly-affected-tests--in-flight)
         (when (timerp sly-affected-tests--watchdog) (cancel-timer sly-affected-tests--watchdog))
         (setq sly-affected-tests--watchdog nil
               sly-affected-tests--in-flight nil)
         (if (and (consp reply) (plist-get reply :failed))
             (sly-affected-tests--fail (plist-get reply :failed))
           (condition-case err (funcall cont reply)
             (error (sly-affected-tests--fail (error-message-string err))))))))))

(defun sly-affected-tests--start (thunk)
  "Call THUNK to begin a run, unless one is already going."
  (cond (sly-affected-tests--running (message "Affected tests are already running"))
        ((not (sly-flymake--backend)) (user-error "Not connected to a Lisp"))
        (t (setq sly-affected-tests--running t)
           (add-hook 'sly-net-process-close-hooks #'sly-affected-tests--connection-closed)
           (add-hook 'slime-net-process-close-hooks #'sly-affected-tests--connection-closed)
           (condition-case err (funcall thunk)
             (error (sly-affected-tests--finish) (signal (car err) (cdr err)))))))

;;;; Commands

;;;###autoload
(defun sly-affected-tests-run ()
  "Run the tests that the definitions changed since the last run can reach."
  (interactive)
  (sly-affected-tests--start
   (lambda ()
     (sly-affected-tests--ask (sly-affected-tests--call "PLAN") #'sly-affected-tests--planned))))

;;;###autoload
(defun sly-affected-tests-run-all ()
  "Run every test and record what each one reaches."
  (interactive)
  (sly-affected-tests--start
   (lambda ()
     (message "Running every test and recording what each reaches...")
     (sly-affected-tests--run-all))))

(defun sly-affected-tests-action-run (&optional _ov)
  "Run the affected tests; the `sly-sync-marks-actions' entry for it.
_OV, the form's overlay, is not needed."
  (interactive)
  (sly-affected-tests-run))

(defun sly-affected-tests--run-all ()
  "Ask the Lisp to run every test, then report."
  (sly-affected-tests--ask (sly-affected-tests--call "RUN-ALL")
                           (lambda (r) (sly-affected-tests--report r "All tests" nil))))

(defun sly-affected-tests--planned (plan)
  "Act on PLAN, the Lisp's answer to what changed."
  (pcase (plist-get plan :state)
    (:no-tests (sly-affected-tests--finish)
               (message "No FiveAM tests are loaded in this Lisp"))
    (:first-run
     (message "First run: running all %d tests to learn what each one reaches"
              (plist-get plan :tests))
     (sly-affected-tests--run-all))
    (:ok
     (let ((changed (plist-get plan :changed))
           (tests (plist-get plan :tests))
           (stale (plist-get plan :stale)))
       (if (null changed)
           (progn (sly-affected-tests--finish)
                  (message "Nothing changed since the last run"))
         (let ((recompiled (if (and sly-affected-tests-recompile-callers stale)
                               (sly-affected-tests--recompile stale)
                             0)))
           (sly-affected-tests--wait-for-compiles
            recompiled
            (lambda ()
              (sly-affected-tests--ask
               (sly-affected-tests--call "EXECUTE" (sly-affected-tests--quote tests))
               (lambda (r)
                 (if tests
                     (sly-affected-tests--report
                      r (format "Changed %s" (sly-affected-tests--names changed)) recompiled)
                   (sly-affected-tests--finish)
                   (message "Changed %s; no test reaches it"
                            (sly-affected-tests--names changed)))))))))))
    (_ (sly-affected-tests--fail (format "Unexpected answer from the Lisp: %S" plan)))))

(defun sly-affected-tests--names (strings)
  "STRINGS, shortened and joined, for a message."
  (let ((short (mapcar #'sly-affected-tests--short strings)))
    (if (> (length short) 4)
        (format "%s and %d more" (string-join (cl-subseq short 0 3) ", ") (- (length short) 3))
      (string-join short ", "))))

(defun sly-affected-tests--short (s)
  "Drop package prefixes from S.
DEMO::ADD becomes ADD, (METHOD DEMO:AREA (DEMO:CIRCLE)) (METHOD AREA (CIRCLE))."
  (replace-regexp-in-string "[^ ():]+::?" "" s))

;;;; Recompiling stale callers

(defun sly-affected-tests--count-compile (&rest _)
  "Count a finished compilation."
  (cl-incf sly-affected-tests--compiles))

(defun sly-affected-tests--loc-file (loc)
  "The file of LOC, as Emacs sees it.
Paths of C-c C-c'd code (with :buffer) are Emacs's already;
others are the Lisp's."
  (let ((f (plist-get loc :file)))
    (if (and f (not (plist-get loc :buffer))) (sly-flymake--emacs-filename f) f)))

(defun sly-affected-tests--recompile (stale)
  "Recompile each location in STALE where it is now.
Return how many compilations were started."
  (setq sly-affected-tests--compiles 0)
  (add-hook 'sly-compilation-finished-hook #'sly-affected-tests--count-compile)
  (add-hook 'slime-compilation-finished-hook #'sly-affected-tests--count-compile)
  (let ((n 0)
        ;; Visiting a file must not run its local variables or ask about them.
        (enable-local-variables :safe)
        (enable-local-eval nil))
    (dolist (loc stale)
      (let ((buf (or (and (plist-get loc :buffer) (get-buffer (plist-get loc :buffer)))
                     (let ((f (sly-affected-tests--loc-file loc)))
                       (and f (file-exists-p f) (find-file-noselect f))))))
        (when buf
          (with-current-buffer buf
            (save-excursion
              (save-restriction
                (widen)
                (when (sly-affected-tests--goto-definition (plist-get loc :position)
                                                           (plist-get loc :name))
                  (let ((start (point)) (end (progn (forward-sexp) (point))))
                    (goto-char start)
                    (cl-incf n)
                    (pcase (sly-flymake--backend)
                      ('sly (sly-compile-region start end))
                      ('slime (slime-compile-region start end))
                      (_ (cl-decf n)))))))))))
    (if (> n 0)
        (message "Recompiling %s, which still had the old macro or inline code"
                 (sly-affected-tests--names (mapcar (lambda (l) (plist-get l :name)) stale)))
      (remove-hook 'sly-compilation-finished-hook #'sly-affected-tests--count-compile)
      (remove-hook 'slime-compilation-finished-hook #'sly-affected-tests--count-compile))
    n))

(defun sly-affected-tests--goto-definition (pos name)
  "Move to the top-level form defining NAME, starting from POS.
Return non-nil if it was found."
  (let* ((sym (car (last (split-string (or name "") ":" t))))
         (re (and sym (format "(def[^ \t\n]*[ \t\n]+%s[ \t\n()]" (regexp-quote (downcase sym))))))
    (goto-char (min (max (or pos 1) (point-min)) (point-max)))
    ;; From inside the form, so that point at its opening paren still finds it.
    (when (< (point) (point-max)) (forward-char 1))
    (beginning-of-defun)
    (or (and re (looking-at re))
        ;; the buffer moved since it was compiled: search for the definition
        (and re (progn (goto-char (point-min))
                       (re-search-forward (concat "^" re) nil t))
             (progn (beginning-of-line) t)))))

(defun sly-affected-tests--wait-for-compiles (n cont)
  "Call CONT once N compilations have finished, or straight away when N is 0."
  (if (or (null n) (zerop n))
      (funcall cont)
    (let ((deadline (+ (float-time) 30)))
      (setq sly-affected-tests--wait-timer
            (run-with-timer
             0.05 0.05
             (lambda ()
               (when (or (not sly-affected-tests--running)
                         (>= sly-affected-tests--compiles n)
                         (> (float-time) deadline))
                 (when (timerp sly-affected-tests--wait-timer)
                   (cancel-timer sly-affected-tests--wait-timer))
                 (setq sly-affected-tests--wait-timer nil)
                 (remove-hook 'sly-compilation-finished-hook #'sly-affected-tests--count-compile)
                 (remove-hook 'slime-compilation-finished-hook #'sly-affected-tests--count-compile)
                 (when sly-affected-tests--running
                   (condition-case err (funcall cont)
                     (error (sly-affected-tests--fail (error-message-string err))))))))))))

;;;; Results

(defface sly-affected-tests-pass '((t :inherit success)) "Face for a passing test.")
(defface sly-affected-tests-fail '((t :inherit error)) "Face for a failing test.")

(define-derived-mode sly-affected-tests-mode special-mode "Affected-Tests"
  "Results of the last affected-tests run."
  (setq truncate-lines nil))

(define-key sly-affected-tests-mode-map (kbd "g") #'sly-affected-tests-run)
(define-key sly-affected-tests-mode-map (kbd "G") #'sly-affected-tests-run-all)

(defun sly-affected-tests--report (r label recompiled)
  "Show the result plist R of a run described by LABEL.
RECOMPILED is how many callers were recompiled first."
  (sly-affected-tests--finish)
  (setq sly-affected-tests-last-result r)
  (let* ((results (plist-get r :results))
         (bad (cl-remove :passed results :key (lambda (x) (plist-get x :status))))
         (good (cl-remove-if-not (lambda (x) (eq (plist-get x :status) :passed)) results))
         (summary
          (format "%s: ran %d test%s, %s%s (%d ms)"
                  label (length results) (if (= 1 (length results)) "" "s")
                  (if bad (format "%d failed: %s" (length bad)
                                  (sly-affected-tests--names
                                   (mapcar (lambda (x) (plist-get x :name)) bad)))
                    "all passed")
                  (if (and recompiled (> recompiled 0))
                      (format " after recompiling %d caller%s" recompiled
                              (if (= recompiled 1) "" "s"))
                    "")
                  (or (plist-get r :ms) 0))))
    (with-current-buffer (get-buffer-create "*sly-affected-tests*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (sly-affected-tests-mode)
        (insert summary "\n\n")
        (dolist (x (append bad good))
          (let ((pass (eq (plist-get x :status) :passed))
                (name (plist-get x :name))
                (loc (plist-get x :location)))
            (insert (propertize (if pass "PASS" (upcase (substring (symbol-name (plist-get x :status)) 1)))
                                'face (if pass 'sly-affected-tests-pass 'sly-affected-tests-fail))
                    " ")
            (insert-text-button (sly-affected-tests--short name)
                                'action (lambda (_) (sly-affected-tests--visit name loc))
                                'follow-link t)
            (insert "\n")
            (dolist (why (plist-get x :reasons))
              (insert "     " (string-trim why) "\n"))))
        (goto-char (point-min))))
    (when (or bad sly-affected-tests-show-passes)
      (display-buffer "*sly-affected-tests*"))
    (message "%s" summary)))

(defun sly-affected-tests--visit (name loc)
  "Visit the test NAME at LOC, or look up its definition."
  (cond ((and loc (sly-affected-tests--loc-file loc)
              (file-exists-p (sly-affected-tests--loc-file loc)))
         (find-file-other-window (sly-affected-tests--loc-file loc))
         (goto-char (plist-get loc :position)))
        ((fboundp 'sly-edit-definition) (sly-edit-definition (sly-affected-tests--short name)))))

;;;; Running after every compile

(defvar sly-affected-tests--auto-timer nil)

(defun sly-affected-tests--auto-run ()
  "Run the affected tests from the auto timer, if there is a Lisp and no run."
  (setq sly-affected-tests--auto-timer nil)
  (when (and (not sly-affected-tests--running) (sly-flymake--backend))
    (sly-affected-tests-run)))

(defun sly-affected-tests--after-compile (&rest _)
  "Schedule a run soon, for after the compilation that just finished."
  (when (timerp sly-affected-tests--auto-timer) (cancel-timer sly-affected-tests--auto-timer))
  (unless sly-affected-tests--running
    (setq sly-affected-tests--auto-timer
          (run-with-timer 0.3 nil #'sly-affected-tests--auto-run))))

;;;###autoload
(define-minor-mode sly-affected-tests-auto-mode
  "Run the affected tests after each compile."
  :global t :lighter " AutoTest"
  (if sly-affected-tests-auto-mode
      (progn (add-hook 'sly-compilation-finished-hook #'sly-affected-tests--after-compile 90)
             (add-hook 'slime-compilation-finished-hook #'sly-affected-tests--after-compile 90))
    (when (timerp sly-affected-tests--auto-timer) (cancel-timer sly-affected-tests--auto-timer))
    (setq sly-affected-tests--auto-timer nil)
    (remove-hook 'sly-compilation-finished-hook #'sly-affected-tests--after-compile)
    (remove-hook 'slime-compilation-finished-hook #'sly-affected-tests--after-compile)))

;;;; With sly-sync-marks

(defvar sly-sync-marks-actions)
(defvar sly-sync-marks-embark-map)

(with-eval-after-load 'sly-sync-marks
  (add-to-list 'sly-sync-marks-actions
               '("Run affected tests" sly-affected-tests-action-run always) t)
  (define-key sly-sync-marks-embark-map "T" #'sly-affected-tests-action-run))

(defvar embark-target-injection-hooks)
(with-eval-after-load 'embark
  (add-to-list 'embark-target-injection-hooks
               '(sly-affected-tests-action-run embark--ignore-target)))

;;;; As a SLY contrib
;;
;; Add `sly-affected-tests' to `sly-contribs' (with this directory on
;; `load-path'): each connection then loads slynk-affected-tests.lisp as a
;; Slynk module.  No keys are bound; see the Commentary.

(defun sly-affected-tests--require-module ()
  "Load the Lisp side into this connection as a Slynk module, if it can."
  (sly-cl-forms-require (list sly-affected-tests-lisp-file)))

(defvar sly-affected-tests--path)

(defun sly-affected-tests--define-contrib ()
  ;; Through `eval' so this file compiles and loads without SLY.
  (eval '(define-sly-contrib sly-affected-tests
           "Rerun only the tests your changes reach."
           (:on-load
            (sly-cl-forms-contrib-hook #'sly-affected-tests--require-module))
           (:on-unload
            (remove-hook 'sly-connected-hook #'sly-affected-tests--require-module)))
        t)
  (setq sly-affected-tests--path sly-affected-tests--dir))

(with-eval-after-load 'sly (sly-affected-tests--define-contrib))

(provide 'sly-affected-tests)
;;; sly-affected-tests.el ends here
