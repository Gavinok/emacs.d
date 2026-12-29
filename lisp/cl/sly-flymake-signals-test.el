;;; sly-flymake-signals-test.el --- Tests for sly-flymake-signals  -*- lexical-binding: t; -*-

;;; Commentary:

;; Each test sends the form Emacs would send to a real SBCL (skipped when
;; sbcl isn't on PATH), with the helpers of sly-flymake-test.el.
;;   emacs -Q --batch -L . -l sly-flymake-signals-test.el \
;;     --eval '(ert-run-tests-batch-and-exit "^sly-flymake-signals-test")'
;; The refactor.el test is skipped unless that library is on `load-path'.

;;; Code:

(require 'ert)
(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (load (expand-file-name "sly-flymake-test" dir) nil t)
  (load (expand-file-name "sly-flymake-signals" dir) nil t))

(defconst sly-flymake-signals-test--defs "\
(defun port (x) (or (parse-integer x :junk-allowed t) (error 'program-error)))
(defun b (x) (port x))
(defun load-config (path) (with-open-file (s path) (read s)))
")

(defmacro sly-flymake-signals-test--checked (text &rest body)
  "Check TEXT in SBCL as `lisp-mode' would, then run BODY with `result' bound."
  (declare (indent 1))
  ;; `skip-unless' exists only right inside a test; this is used in functions too.
  `(cl-macrolet ((skip-unless (form) `(unless ,form (ert-skip "No sbcl"))))
    (sly-flymake-test--with-sbcl
     (with-temp-buffer
       (lisp-mode)
       (insert ,text)
       (setq sly-flymake-hints-function #'ignore)
       (let* ((sly-flymake-boundaries '("main"))
              (result (sly-flymake-test--run-in-sbcl
                       (sly-flymake--form (buffer-string) "CL-USER" nil))))
         ;; Through the real receiver, as a reply from the connection.
         (setq sly-flymake--in-flight 1 sly-flymake--report-fn #'ignore)
         (sly-flymake--receive (current-buffer) 1 result 1 (float-time) (buffer-string))
         ,@body)))))

(defmacro sly-flymake-signals-test--answering (answer &rest body)
  "Run BODY, a command that asks about the conditions, in a live-like way.
The hierarchy comes from a real SBCL; ANSWER, a function of the completion
table, stands in for the user."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'sly-flymake--eval-async)
              (lambda (form k) (funcall k (sly-flymake-test--run-in-sbcl form))))
             ((symbol-function 'run-at-time) (lambda (_ _ f &rest args) (apply f args)))
             ((symbol-function 'completing-read-multiple)
              (lambda (_ table &rest _) (funcall ,answer table)))
             ((symbol-function 'completing-read)
              (lambda (_ table &rest _) (funcall ,answer table))))
     ,@body))

(defun sly-flymake-signals-test--all (table)
  (all-completions "" table))

(defun sly-flymake-signals-test--signals (result)
  "Alist of the DEFUN's name -> its :signals hint, in the current buffer."
  (cl-loop for h in (plist-get result :hints)
           when (eq (plist-get h :kind) :signals)
           collect (cons (save-excursion (goto-char (1+ (plist-get h :at))) (beginning-of-line)
                                         (search-forward "defun ") (thing-at-point 'symbol t))
                         (plist-get h :label))))

(defun sly-flymake-signals-test--of (name body)
  "What the function NAME, last in BODY, is said to signal, given the test's defs."
  (sly-flymake-signals-test--checked (concat sly-flymake-signals-test--defs body)
    (cdr (assoc name (sly-flymake-signals-test--signals result)))))

(ert-deftest sly-flymake-signals-test-handlers ()
  (pcase-dolist
      (`(,want ,body)
       '(("program-error" "(b x)")                                  ; through a chain
         (nil "(ignore-errors (b x))")
         (nil "(handler-case (b x) (error () 1))")                  ; by supertype
         ("program-error" "(handler-case (b x) (file-error () 1))") ; not that one
         ("program-error" "(handler-case (b x) (error (e) (error e)))")
         ("program-error" "(handler-bind ((error (lambda (e) (print e)))) (b x))") ; declines
         (nil "(handler-bind ((error (lambda (e) (print e) (return-from f nil)))) (b x))")
         ("program-error" "(restart-case (error 'program-error) (skip () nil))")
         ("program-error" "(with-slots (a) x (b a))")
         ("program-error" "(macrolet ((m (y) `(b ,y))) (m x))")
         ("program-error" "(loop for y in x collect (b y))")
         ("program-error" "(mapcar #'b x)")
         ("program-error" "(mapcar (lambda (y) (b y)) x)")
         (nil "(let ((g (lambda (y) (b y)))) (list g x))")          ; never called here
         (nil "(sb-thread:make-thread (lambda () (b x)))")          ; not in this thread
         (nil "(flet ((g (y) (b y))) (handler-case (g x) (error () 1)))")
         (nil "(read-line x nil)")
         ("end-of-file" "(read-line x)")))
    (ert-info (body)
      (should (equal want (sly-flymake-signals-test--of "f" (format "(defun f (x) %s)" body)))))))

(ert-deftest sly-flymake-signals-test-buffer-conditions ()
  "Conditions the image doesn't have yet, by their place in the buffer's hierarchy."
  (let ((defs "(define-condition app (error) ())\n(define-condition bad (app) ())\n"))
    (should-not (sly-flymake-signals-test--of
                 "f" (concat defs "(defun f () (handler-case (error 'bad) (app () 1)))")))
    (should (equal "app" (sly-flymake-signals-test--of
                          "f" (concat defs "(defun f () (handler-case (error 'app) (bad () 1)))"))))))

(ert-deftest sly-flymake-signals-test-boundary-diagnostics ()
  (let ((text (concat sly-flymake-signals-test--defs
                      "(defun main (p)\n  (handler-case (load-config p)\n    (file-error () nil)))")))
    (sly-flymake-signals-test--checked text
      (let* ((find (lambda ()
                     (cl-remove-if-not
                      (lambda (d) (memq (flymake-diagnostic-type d)
                                        '(sly-flymake-signal-warning sly-flymake-signal-note)))
                      (sly-flymake--make-diagnostics (current-buffer) result 1))))
             (diags (funcall find)))
        (should (= 1 (length diags)))
        (should (equal "main doesn't handle end-of-file (from read), reader-error (from read)"
                       ;; Emacs 32 pads it for the origin and code it lacks.
                       (string-trim (flymake-diagnostic-text (car diags)))))
        (should (equal "(load-config p)"
                       (buffer-substring (flymake-diagnostic-beg (car diags))
                                         (flymake-diagnostic-end (car diags)))))
        (let ((sly-flymake-signals 'calls)) (should (< 1 (length (funcall find)))))
        (let ((sly-flymake-signals nil)) (should-not (funcall find)))))))

(ert-deftest sly-flymake-signals-test-wrap ()
  (sly-flymake-signals-test--checked
      (concat sly-flymake-signals-test--defs "(defun main (p)\n  (list (load-config\n         p)))")
    (search-backward "p)))")
    (sly-flymake-signals-test--answering #'sly-flymake-signals-test--all
      (sly-flymake-wrap-handler-case))
    (should (looking-at-p "_)"))
    (should (string-suffix-p "\
  (list (handler-case
            (load-config
             p)
          (reader-error (e)
            _)
          (end-of-file (e)
            _)
          (file-error (e)
            _))))" (buffer-string)))
    (should-error (sly-flymake-wrap-handler-case) :type 'user-error) ; edited since
    ;; The holes are typed holes, and nothing gets out any more.
    (let ((again (sly-flymake-test--run-in-sbcl (sly-flymake--form (buffer-string) "CL-USER" nil))))
      (should (= 3 (cl-count :hole (plist-get again :diagnostics) :key (lambda (d) (nth 2 d)))))
      (should-not (assoc "main" (sly-flymake-signals-test--signals again))))))

(ert-deftest sly-flymake-signals-test-wrap-definition ()
  "On a DEFUN the body is wrapped, never the DEFUN."
  (let ((text "\
(defun f (p &key (n 1))
  \"Doc.\"
  (declare (ignorable n))
  ;; note
  (print p)
  (open p))")
        (want "\
(defun f (p &key (n 1))
  \"Doc.\"
  (declare (ignorable n))
  ;; note
  (handler-case
      (progn
        (print p)
        (open p))
    (file-error (e)
      _)))"))
    ;; Selected as a whole, or with point at its start or on its name.
    (dolist (how '(region start name))
      (sly-flymake-signals-test--checked text
        (goto-char (if (eq how 'name) 8 1))
        (when (eq how 'region)
          (transient-mark-mode 1)
          (push-mark (point-max) t t))
        (sly-flymake-signals-test--answering #'error (sly-flymake-wrap-handler-case))
        (ert-info ((symbol-name how)) (should (equal want (buffer-string))))))))

(ert-deftest sly-flymake-signals-test-body ()
  (pcase-dolist
      (`(,text ,body)
       '(("(defun f (x) (g x))" "(g x)")
         ("(defun (setf f) (v x) (g x) v)" "(g x) v")
         ("(cl:defmethod f :around ((x t)) \"Doc\" (g x))" "(g x)")
         ("(defun f () \"value\")" "\"value\"")
         ("(defun f () (declare) (g) ; end\n)" "(g)")
         ("(defun f ())" nil)
         ("(defun f" nil)
         ("(defmacro f (x) (g x))" nil)
         ("(defstruct f a)" nil)))
    (with-temp-buffer
      (lisp-mode)
      (insert text)
      (ert-info (text)
        (should (sly-flymake-signals--definition-p 1))
        (should (equal body (when-let* ((b (sly-flymake-signals--body 1)))
                              (apply #'buffer-substring b)))))))
  (with-temp-buffer
    (lisp-mode)
    (insert "(deftest a (default x))")
    (should (sly-flymake-signals--definition-p 1))
    (should-not (sly-flymake-signals--definition-p 12))
    ;; Nothing to wrap in it, so it says so rather than wrap it.
    (setq sly-flymake--signals-tick (buffer-chars-modified-tick)
          sly-flymake--signal-sites '((:start 12 :end 23 :kind :call :message "m"
                                       :conditions ((:name "error" :rank 5)))))
    (should-error (sly-flymake-signals--wrap-site 1 (point-max)) :type 'user-error)
    (should (equal 12 (car (sly-flymake-signals--wrap-site 14 14))))))

(ert-deftest sly-flymake-signals-test-wrap-order ()
  "A supertype's clause goes after its subtypes', or they'd never run."
  (sly-flymake-signals-test--checked
      "(defun f (s x) (progn (error x) (read s)) (parse-integer x))"
    (goto-char (1+ (string-search "(progn" (buffer-string))))
    (transient-mark-mode 1)
    (push-mark (scan-sexps (point) 1) t t)
    (sly-flymake-signals-test--answering #'sly-flymake-signals-test--all
      (sly-flymake-wrap-handler-case))
    (goto-char (point-min))
    (let ((at (lambda (name) (string-search (format "(%s (e)" name) (buffer-string)))))
      (should (< (funcall at "reader-error") (funcall at "error")))
      (should (< (funcall at "end-of-file") (funcall at "error"))))))

(ert-deftest sly-flymake-signals-test-wrap-keeps-strings ()
  (sly-flymake-signals-test--checked "(defun f ()\n  (error \"one\ntwo\"))"
    (goto-char 15)
    (sly-flymake-signals-test--answering #'error ; only one: doesn't ask
      (sly-flymake-wrap-handler-case))
    (should (string-search "\"one\ntwo\"" (buffer-string)))))

(ert-deftest sly-flymake-signals-test-hint-drawn ()
  (sly-flymake-signals-test--checked "(defun f (p) (open p) 1)"
    (cl-letf (((symbol-function 'flymake-start) #'ignore)
              (sly-flymake-hints-ascii t))
      (sly-flymake-inlay-hints-mode 1)
      (sly-flymake-hints--receive (current-buffer) (sly-flymake--absolute-hints result 1))
      (should (string-search " signals file-error" (sly-flymake-hints--render-text)))
      (let ((sly-flymake-signals nil))
        (sly-flymake-hints--draw)
        (should-not (string-search "signals" (sly-flymake-hints--render-text)))))))

(ert-deftest sly-flymake-signals-test-hint-separated ()
  "A dot between the result type and the conditions, when both are inline."
  (sly-flymake-test--in-lisp-buffer "(defun f (p) 1)"
    (let ((sly-flymake-hints-ascii nil) (sly-flymake-signals 'boundaries)
          (sly-flymake-inlay-hints-style 'signatures)
          (sly-flymake-hints-placement 'end-of-line)
          ;; In the order that needs care: :signals first.
          (hints '((:kind :signals :at 13 :label "file-error +2") (:kind :return :at 13 :label "list"))))
      (sly-flymake-inlay-hints-mode 1)
      (sly-flymake-hints--receive (current-buffer) hints)
      (should (equal "(defun f (p) → list · signals file-error +2 1)"
                     (sly-flymake-hints--render-text)))
      ;; T is too vague to show, so there is nothing to separate.
      (sly-flymake-hints--receive (current-buffer) '((:kind :signals :at 13 :label "file-error") (:kind :return :at 13 :label "t")))
      (should (equal "(defun f (p) signals file-error 1)" (sly-flymake-hints--render-text)))
      (let ((sly-flymake-hints-placement 'above))
        (sly-flymake-hints--receive (current-buffer) hints)
        (should-not (string-search "·" (sly-flymake-hints--render-text)))))))

(ert-deftest sly-flymake-signals-test-hints-above ()
  "Above a DEFUN: the conditions, then all its types right over it."
  (sly-flymake-signals-test--checked
      (concat "(progn\n  (defun f (p\n            &key (n 1))\n"
              "    (declare (type string p) (ignorable n))\n    (open p) 1))\n"
              "(defun g (x) x)\n(defun h (x) (length x))\n"
              "(declaim (ftype (function (t) t) k))\n(defun k (p) (open p))\n")
    (let ((sly-flymake-hints-ascii nil) (sly-flymake-signals 'boundaries)
          (sly-flymake-inlay-hints-style 'signatures)
          (sly-flymake-hints-placement 'above))
      (cl-letf (((symbol-function 'flymake-start) #'ignore))
        (sly-flymake-inlay-hints-mode 1))
      (sly-flymake-hints--receive (current-buffer) (sly-flymake--absolute-hints result 1))
      (let ((text (sly-flymake-hints--render-text)))
        ;; Over the DEFUN's first line, though the lambda list ends on the next.
        (should (string-match-p
                 "(progn\n  signals file-error\n  (string &key (:n [^\n]*)) → [^\n]+\n  (defun f (p\n" text))
        ;; Nothing known about G: no line.
        (should (string-match-p "1))\n(defun g" text))
        (should (string-search "\n(t) → fixnum\n(defun h" text))
        ;; Its DECLAIM gives K's types already.
        (should (string-search "k))\nsignals file-error\n(defun k (p) (open p))\n" text)))
      ;; `lens' still writes the DECLAIM, and only that.
      (let ((sly-flymake-inlay-hints-style 'lens))
        (sly-flymake-hints--draw)
        (should (string-search "\n;; (declaim (ftype (function (t) fixnum) h))\n(defun h"
                               (sly-flymake-hints--render-text)))
        (should-not (string-search "→" (sly-flymake-hints--render-text)))))))

(ert-deftest sly-flymake-signals-test-hint-short ()
  "One condition and how many more."
  (should (string-match-p "\\`[a-z-]+ \\+2\\'"
                          (sly-flymake-signals-test--of "load-config" ""))))

(ert-deftest sly-flymake-signals-test-refactor-backend ()
  (skip-unless (require 'refactor nil t))
  ;; Not in 0.1.1, which comes with Emacs 32.
  (skip-unless (fboundp 'refactor-execute))
  (sly-flymake-signals-test--checked "(defun f (p) (open p))"
    (setq-local sly-flymake-mode t)
    (goto-char 16)
    (let ((actions (refactor (point) (point) 'quickfix)))
      (should (equal '("Handle file-error") (mapcar (lambda (a) (slot-value a 'title)) actions)))
      (should-not (refactor (point) (point) 'extract))
      (sly-flymake-signals-test--answering #'error (refactor-execute (car actions)))
      (should (string-search "(handler-case\n" (buffer-string)))
      (should (string-search "(file-error (e)" (buffer-string))))))

(ert-deftest sly-flymake-signals-test-choose ()
  "Only what was chosen gets a clause, a child before its parent."
  (sly-flymake-signals-test--checked "(defun f (s) (read s))"
    (goto-char 16)
    (sly-flymake-signals-test--answering (lambda (_) (list "end-of-file"))
      (sly-flymake-wrap-handler-case))
    (should (string-search "(end-of-file (e)" (buffer-string)))
    (should-not (string-search "reader-error" (buffer-string)))))

(defconst sly-flymake-signals-test--tree
  '((:name "lib:bad" :depth 0 :lastp t :library "lib" :parent nil :documentation "Any trouble." :specificity 6)
    (:name "lib:gone" :depth 1 :lastp nil :library "lib" :parent "lib:bad" :documentation nil :specificity 7)
    (:name "lib:lost" :depth 2 :lastp t :library "lib" :parent "lib:gone" :documentation nil :specificity 8)
    (:name "lib:late" :depth 1 :lastp t :library "lib" :parent "lib:bad" :documentation nil :specificity 7)
    (:name "error" :depth 0 :lastp t :library "Common Lisp" :parent nil :documentation nil :specificity 5)))

(ert-deftest sly-flymake-signals-test-table ()
  (let* ((table (sly-flymake-signals--table sly-flymake-signals-test--tree))
         (metadata (completion-metadata "" table nil))
         (get (lambda (key) (completion-metadata-get metadata key)))
         (names (all-completions "" table)))
    (should (equal names (funcall (funcall get 'display-sort-function) names)))
    (should (equal '("lib" "lib" "lib" "lib" "Common Lisp")
                   (mapcar (lambda (n) (funcall (funcall get 'group-function) n nil)) names)))
    (pcase-let ((rows (funcall (funcall get 'affixation-function) names)))
      (should (equal '("" "├─ " "│  └─ " "└─ " "")
                     (mapcar (lambda (r) (substring-no-properties (nth 1 r))) rows)))
      (should (equal "  < lib:gone" (substring-no-properties (nth 2 (nth 2 rows))))))))

(ert-deftest sly-flymake-signals-test-read-order ()
  (cl-letf (((symbol-function 'completing-read-multiple)
             (lambda (&rest _) (list "error" "lib:bad" "lib:lost" "error"))))
    (should (equal '("lib:lost" "lib:bad" "error")
                   (sly-flymake-signals--read sly-flymake-signals-test--tree)))))

(ert-deftest sly-flymake-signals-test-restart ()
  "Conditions carry the restarts they pass; recovering uses them."
  (sly-flymake-signals-test--checked "\
(defun g (x) (restart-case (error 'program-error) (retry-it () (g x)) (use-value (v) v)))
(defun h (x) (handler-case (g x) (program-error (e) (error e))))
(defun f (x) (list (g x)))"
    (goto-char (point-max))
    (search-backward "(g x)")
    ;; Unwound and signalled again: H's callers can't use G's restarts.
    (save-excursion
      (search-backward "(error e)")
      (let ((site (sly-flymake-signals--site (point) (point))))
        (should (equal '("program-error") (nth 2 site)))
        (should-not (sly-flymake-signals--restarts site))))
    (sly-flymake-signals-test--answering (lambda (_) "retry-it")
      (sly-flymake-wrap-restart))
    (should (string-suffix-p "\
(list (let ((retries 3))
                     (handler-bind ((program-error
                                     (lambda (e)
                                       (let ((restart (find-restart 'retry-it e)))
                                         (when (and restart (plusp retries))
                                           (decf retries)
                                           (invoke-restart restart))))))
                       (g x)))))" (buffer-string)))))

(ert-deftest sly-flymake-signals-test-restart-argument ()
  (sly-flymake-signals-test--checked
      "(defun f (x) (restart-case (error 'program-error) (use-value (v) v)))"
    (search-backward "(error")
    (sly-flymake-signals-test--answering #'error (sly-flymake-wrap-restart))
    (should (string-search "(when restart (invoke-restart restart _))" (buffer-string)))
    (let ((edit (sly-flymake-signals--restart-edit
                 (list (point-min) (point-max) '("a" "b")) '("use-value" 1))))
      (should (string-prefix-p "(handler-bind (((or a b)\n" (nth 2 edit)))
      (should (string-search "(when restart (invoke-restart restart _))))))\n  (defun" (nth 2 edit)))
      (should-not (string-search "retries" (nth 2 edit))))))

(ert-deftest sly-flymake-signals-test-computed-conditions ()
  ;; All of them, from the call: the hint names only one.
  (sly-flymake-signals-test--checked
      "(defun f (x) (error (case x (1 'file-error) (t 'program-error))))"
    (should (equal '("file-error" "program-error")
                   (sort (copy-sequence (sly-flymake--names
                                         (plist-get (car (plist-get result :signals)) :conditions))) #'string<))))
  (should (equal "program-error"
                 (sly-flymake-signals-test--of
                  "f" "(defun f (x) (multiple-value-bind (a) (list x) (b a)))"))))

(ert-deftest sly-flymake-signals-test-sync-actions ()
  "The sync marks' menu wraps the form at point, else the whole body."
  (require 'sly-sync-marks)
  (dolist (case '(("(read s)" "(length p)\n  (handler-case\n      (read s)")
                  ;; Nothing comes out of this one.
                  ("(length p)" "(handler-case\n      (progn\n        (length p)")
                  ("(defun f" "(handler-case\n      (progn\n        (length p)")))
    (sly-flymake-signals-test--checked "(defun f (p s)\n  (length p)\n  (read s))\n(defun g (x) x)"
      (cl-letf (((symbol-function 'sly-sync-marks-refresh) #'ignore))
        (setq-local sly-sync-marks-mode t))
      (sly-sync-marks--draw `((0 ,(string-search "\n(defun g" (buffer-string)) :synced "m" "synced")
                              (,(1+ (string-search "\n(defun g" (buffer-string))) ,(buffer-size) :synced "m" "synced")))
      (pcase-let* ((`(,f ,g) (sort (copy-sequence sly-sync-marks--overlays)
                                   (lambda (a b) (< (overlay-start a) (overlay-start b)))))
                   (labels (lambda (ov) (mapcar #'car (sly-sync-marks--actions-for ov)))))
        (should (member "Handle conditions" (funcall labels f)))
        (should-not (member "Recover with a restart" (funcall labels f)))
        (should-not (member "Handle conditions" (funcall labels g)))
        (goto-char (1+ (string-search (car case) (buffer-string))))
        (sly-flymake-signals-test--answering #'sly-flymake-signals-test--all
          (sly-sync-marks-action-handler-case f))
        (should (string-search (cadr case) (buffer-string)))
        ;; Edited: what is known may no longer fit.
        (should-not (sly-sync-marks--signals-p f))))))

(ert-deftest sly-flymake-signals-test-sync-restart ()
  (require 'sly-sync-marks)
  (sly-flymake-signals-test--checked
      "(defun a (x) (restart-case (error x) (skip () 1)))\n(defun b (x) (list x) (a x))"
    (setq-local sly-sync-marks-mode t)
    (sly-sync-marks--draw `((51 ,(buffer-size) :synced "m" "synced")))
    (let ((ov (car sly-sync-marks--overlays)))
      (should (sly-sync-marks--restarts-p ov))
      ;; As from a click on the label: point is in another definition.
      (goto-char 3)
      (sly-flymake-signals-test--answering #'sly-flymake-signals-test--all
        (sly-sync-marks-action-restart ov))
      (should (string-search "(defun a (x) (restart-case (error x) (skip () 1)))\n(defun b (x) (handler-bind"
                             (buffer-string)))
      (should (string-search "find-restart 'skip" (buffer-string))))))

(defconst sly-flymake-signals-test--library "\
(defpackage :tlib (:use :cl) (:export #:http-failed #:fetch #:safe))
(in-package :tlib)
(define-condition http-failed (error) ())
(define-condition not-found (http-failed) ())
(define-condition hidden (error) ())
(defmacro defun-careful (name ll &body body) `(progn (defun ,name ,ll ,@body)))
(defun fetch (x) (apply (function uiop:symbol-call) '#:tlib '#:backend (list x)))
(defun safe (x) (ignore-errors (fetch x)))
(defun-careful backend (x) (if x (error 'not-found) (error 'hidden)))
")

(ert-deftest sly-flymake-signals-test-library ()
  "A check names the library it knows nothing about; a scan fills it in."
  (let ((dir (file-name-as-directory (make-temp-file "tlib" t))))
    (unwind-protect
        (progn
          (with-temp-file (concat dir "tlib.asd")
            (insert "(defsystem \"tlib\" :components ((:file \"tlib\")))"))
          (with-temp-file (concat dir "tlib.lisp") (insert sly-flymake-signals-test--library))
          (sly-flymake-test--with-sbcl
            (with-temp-buffer
              (let* ((sly-flymake-boundaries '("main"))
                     (check (sly-flymake--form
                             "(defun main (x) (list (tlib:fetch x) (tlib:safe x)))" "CL-USER" nil))
                     (replies
                      (sly-flymake-test--run-in-sbcl
                       `(cl:list ,check ,(sly-flymake--remote-call "SCAN-SYSTEM" "tlib") ,check)
                       (format "(cl:progn (cl:require :asdf)
                                  (cl:funcall (cl:intern \"LOAD-ASD\" :asdf) \"%stlib.asd\")
                                  (cl:let ((cl:*standard-output* (cl:make-broadcast-stream)))
                                    (cl:funcall (cl:intern \"LOAD-SYSTEM\" :asdf) \"tlib\"))
                                  (cl:eval (cl:quote ~A)))" dir))))
                (pcase-let ((`(,before ,scan ,after) replies))
                  (should (equal '("tlib") (plist-get before :unscanned)))
                  (should-not (plist-get before :signals))
                  (should (= 3 (plist-get scan :functions)))
                  (should-not (plist-get after :unscanned))
                  ;; NOT-FOUND as its exported parent, HIDDEN as just an error,
                  ;; and nothing for the function that handles them.
                  (should (= 1 (length (plist-get after :signals))))
                  (should (equal '("tlib:http-failed" "error")
                                 (sly-flymake--names
                                  (plist-get (car (plist-get after :signals)) :conditions)))))))))
      (delete-directory dir t))))

(provide 'sly-flymake-signals-test)
;;; sly-flymake-signals-test.el ends here
