;;; sly-sync-marks.el --- Mark forms that differ from what the Lisp is running  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Prototype, in the spirit of CIDER's load-state indicators.  Says, for each
;; top-level definition, whether the connected Lisp is running this text.
;;
;; By default (`sly-sync-marks-style' = inline) a small dim label follows the
;; header of each definition that is out of sync:
;;
;;   (defun parse (stream &key strict) ◦ edited · args
;;
;; Labels: edited, new since load, not loaded, from REPL, from other.lisp,
;; file newer; "· args" / "· slots" when the lambda list or slots changed.
;; "stale · foo changed": the text is loaded, but it was compiled with an older
;; version of foo, a macro, an inline function or a function some macro calls.
;; `above' puts the label on a line above instead; `left-fringe' and
;; `right-fringe' show green/amber bars on every definition.
;;
;; Usage, as a SLY contrib (Lisp buffers then get `sly-sync-marks-mode'):
;;   (add-to-list 'load-path "/path/to/this/directory")
;;   (add-to-list 'sly-contribs 'sly-sync-marks 'append)
;; or by hand: (require 'sly-sync-marks), then M-x sly-sync-marks-mode.
;; Hover a mark to see why.  `sly-sync-marks-next' (jump to the next
;; out-of-sync form) is unbound; bind it yourself, e.g.
;;   (keymap-set sly-editing-mode-map "C-c C-]" #'sly-sync-marks-next)
;; M-RET (or a click on the label, right-click, or Embark on the definition's
;; header) offers actions: compile, diff with the loaded version, break on or
;; step the next call, handle the conditions it can signal, trace, who calls,
;; describe, undefine, hide the mark.
;; `sly-sync-marks-describe' (say why) and `sly-sync-marks-compile-stale'
;; (compile just the out-of-sync forms) have no keys either, to stay clear of
;; SLY's own; bind them yourself, e.g.
;;   (keymap-set sly-sync-marks-mode-map "C-c C-d C-s" #'sly-sync-marks-describe)
;; It shares its Lisp side with sly-flymake.

;;; Code:

(require 'cl-lib)
(eval-and-compile
  (unless (require 'sly-flymake nil t)
    (load (expand-file-name "sly-flymake"
                            (file-name-directory (or load-file-name
                                                     (bound-and-true-p byte-compile-current-file)
                                                     default-directory))))))
(declare-function sly-compile-region "sly")
(declare-function slime-compile-region "slime")

(defgroup sly-sync-marks nil
  "Show which definitions the connected Lisp is running."
  :group 'sly-flymake)

(defface sly-sync-marks-synced
  '((t :inherit success))
  "Mark for a form the Lisp is running as written.")

(defface sly-sync-marks-stale
  '((t :inherit warning))
  "Mark for a form that differs from what the Lisp is running.")

(defface sly-sync-marks-hint
  '((t :inherit shadow :height 0.8))
  "Inlay text saying how a definition differs from what the Lisp is running.")

(defcustom sly-sync-marks-idle-delay 1.5
  "Seconds of idle time before the marks are refreshed."
  :type 'number)

(defun sly-sync-marks--set-and-redraw (symbol value)
  "Setter for display options: set SYMBOL to VALUE and redraw every buffer."
  (set-default symbol value)
  (when (fboundp 'sly-sync-marks--redraw-all)
    (sly-sync-marks--redraw-all)))

(defcustom sly-sync-marks-style 'inline
  "How a definition's sync state is shown.
`inline'        small dim text right after the definition's header
                (its name and lambda list), only for forms out of sync
`above'         the same text on a line of its own above the definition
`left-fringe'   a green or amber bar in the left fringe on every definition
`right-fringe'  the same bar in the right fringe, away from diff-hl"
  :type '(choice (const inline) (const above) (const left-fringe) (const right-fringe))
  :initialize #'custom-initialize-default
  :set #'sly-sync-marks--set-and-redraw)

(defcustom sly-sync-marks-show-synced nil
  "With the `inline' and `above' styles, also label definitions that are in sync.
The fringe styles always mark them green."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'sly-sync-marks--set-and-redraw)

(defcustom sly-sync-marks-hint-prefix "◦ "
  "Text put before each inlay label."
  :type 'string
  :initialize #'custom-initialize-default
  :set #'sly-sync-marks--set-and-redraw)

(defcustom sly-sync-marks-inline-column nil
  "With the `inline' style: nil puts the label one space after the header;
a number lines labels up at that column, like comments (one space after the
header when it already reaches that far)."
  :type '(choice (const :tag "Right after the header" nil) integer)
  :initialize #'custom-initialize-default
  :set #'sly-sync-marks--set-and-redraw)

(when (fboundp 'define-fringe-bitmap)
  (define-fringe-bitmap 'sly-sync-marks-bar
    [#b00111000] nil nil '(top t)))

(defvar sly-sync-marks-mode)
(defvar-local sly-sync-marks--overlays nil)
(defvar-local sly-sync-marks--in-flight nil
  "Id of the refresh running in the Lisp, or nil.")
(defvar-local sly-sync-marks--watchdog nil)
(defvar-local sly-sync-marks--last-error nil
  "Why the last refresh failed, or nil.")
(defvar-local sly-sync-marks--problems nil
  "Errors inside the Lisp side during the last refresh, as a string, or nil.")
(defvar sly-sync-marks--request 0)
(defvar sly-sync-marks--timer nil)
(defvar sly-sync-marks-last-ms nil "Round trip of the last refresh, in ms.")

;;;; Drawing

(defun sly-sync-marks--indicator (stale side)
  (propertize " " 'display
              `(,side sly-sync-marks-bar
                      ,(if stale 'sly-sync-marks-stale 'sly-sync-marks-synced))))

(defun sly-sync-marks--fallback-label (status)
  "A label for STATUS when the Lisp side sent none (an older slynk-flymake)."
  (pcase status
    (:synced "synced") (:edited "edited") (:missing "not loaded")
    (:elsewhere "loaded elsewhere") (:file-saved "file newer") (:stale "stale")
    (_ (format "%s" status))))

(defconst sly-sync-marks--lambda-list-definers
  '("defun" "defmacro" "defgeneric" "define-compiler-macro" "deftype"
    "define-modify-macro" "define-method-combination")
  "Definers whose header is the name followed by a lambda list.")

(defconst sly-sync-marks--superclass-definers '("defclass" "define-condition")
  "Definers whose header is the name followed by a list of superclasses.")

(defun sly-sync-marks--form-head (start)
  "Parse the head of the definition starting at START.
Returns (OP NAME-BEG NAME-END HEADER-END), OP downcased without any package
prefix, or nil if the form can't be parsed.  The header is the operator and
name, plus the lambda list for function-like definers (after any `defmethod'
qualifiers) or the superclass list for classes."
  (save-excursion
    (with-syntax-table lisp-mode-syntax-table
      (condition-case nil
          (progn
            (goto-char start)
            (down-list 1)
            (let* ((op-start (point))
                   (op (progn (forward-sexp 1)
                              (replace-regexp-in-string
                               "\\`.*:" "" (downcase (buffer-substring-no-properties op-start (point))))))
                   (name-end (progn (forward-sexp 1) (point)))
                   (name-beg (save-excursion (backward-sexp 1) (point))))
              (cond ((member op sly-sync-marks--lambda-list-definers) (forward-sexp 1))
                    ((member op sly-sync-marks--superclass-definers) (forward-sexp 1))
                    ((equal op "defmethod")
                     ;; Qualifiers (:around, ...) come before the lambda list.
                     (while (progn (forward-comment (buffer-size))
                                   (not (eq (char-after) ?\()))
                       (forward-sexp 1))
                     (forward-sexp 1)))
              (list op name-beg name-end (point))))
        (error nil)))))

(defun sly-sync-marks--header-end (start)
  "Return where the header of the definition starting at START ends.
See `sly-sync-marks--form-head'.  If it can't be parsed, this is the end of
the first line."
  (or (nth 3 (sly-sync-marks--form-head start))
      (save-excursion (goto-char start) (line-end-position))))

(defvar sly-sync-marks-hint-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mouse-1] #'sly-sync-marks-act-at-click)
    m)
  "Keymap on inlay labels.")

(defun sly-sync-marks--hint-string (ov)
  (propertize (concat sly-sync-marks-hint-prefix
                      (or (overlay-get ov 'sly-sync-label)
                          (sly-sync-marks--fallback-label (overlay-get ov 'sly-sync-status))))
              'face 'sly-sync-marks-hint
              'mouse-face 'highlight
              'keymap sly-sync-marks-hint-map
              'sly-sync-ov ov
              'help-echo (concat (overlay-get ov 'help-echo) "\nmouse-1: actions")))

(defun sly-sync-marks--make-hint (ov style)
  "A new overlay showing OV's state as inlay text, in STYLE (`inline' or `above')."
  (let* ((start (overlay-start ov))
         (text (sly-sync-marks--hint-string ov))
         hint)
    (pcase style
      ('above
       (save-excursion
         (goto-char start)
         (let ((col (current-column)) (bol (line-beginning-position)))
           ;; Zero-width at the line's start: typing there goes after it, so
           ;; the label stays on its own line above the code.
           (setq hint (make-overlay bol bol))
           (overlay-put hint 'before-string (concat (make-string col ?\s) text "\n")))))
      (_
       (let* ((end (sly-sync-marks--header-end start))
              (col (save-excursion (goto-char end) (current-column)))
              (gap (if (and sly-sync-marks-inline-column (< (1+ col) sly-sync-marks-inline-column))
                       (propertize " " 'display `(space :align-to ,sly-sync-marks-inline-column))
                     " ")))
         ;; Rear-advance: text typed right after the header pushes the label along.
         (setq hint (make-overlay start end nil nil t))
         (overlay-put hint 'after-string (concat gap text)))))
    (overlay-put hint 'sly-hint-kind 'sync)
    hint))

(defun sly-sync-marks--render (ov)
  "Show OV's state in the current `sly-sync-marks-style'."
  (let ((stale (not (eq (overlay-get ov 'sly-sync-status) :synced)))
        (old (overlay-get ov 'sly-sync-hint)))
    (when old (delete-overlay old))
    (overlay-put ov 'sly-sync-hint nil)
    (overlay-put ov 'before-string nil)
    (pcase (and (not (sly-sync-marks--hidden-p ov)) sly-sync-marks-style)
      ('nil nil)                        ; hidden with "Hide this mark"
      ((and (or 'left-fringe 'right-fringe) side)
       (overlay-put ov 'before-string (sly-sync-marks--indicator stale side)))
      (style
       (when (or stale sly-sync-marks-show-synced)
         (overlay-put ov 'sly-sync-hint (sly-sync-marks--make-hint ov style)))))))

(defun sly-sync-marks--set (ov status message &optional label)
  (overlay-put ov 'sly-sync-status status)
  (overlay-put ov 'sly-sync-label label)
  (overlay-put ov 'help-echo message)
  (sly-sync-marks--render ov))

(defun sly-sync-marks--gone-p (ov)
  "Non-nil when the definition OV marked, or its whole header, was deleted."
  (let ((hint (overlay-get ov 'sly-sync-hint)))
    (or (save-excursion
          (goto-char (overlay-start ov))
          (skip-chars-forward " \t\n\r\f" (overlay-end ov))
          (= (point) (overlay-end ov)))
        ;; An inline label's overlay covers the header; an `above' one is
        ;; always empty, so it says nothing.
        (and hint (overlay-get hint 'after-string)
             (= (overlay-start hint) (overlay-end hint))))))

(defun sly-sync-marks--delete (ov)
  "Delete mark OV and its label."
  (let ((hint (overlay-get ov 'sly-sync-hint)))
    (when hint (delete-overlay hint)))
  (delete-overlay ov)
  (setq sly-sync-marks--overlays (delq ov sly-sync-marks--overlays)))

(defun sly-sync-marks--edited (ov after &rest _)
  "Update overlay OV when its form changes, without waiting for the Lisp.
A deleted form loses its mark; a synced one becomes edited, like CIDER.
AFTER is non-nil when called after the change."
  (when (and after (overlay-buffer ov))
    (cond ((save-restriction (widen) (sly-sync-marks--gone-p ov))
           (sly-sync-marks--delete ov)
           (force-mode-line-update))
          ((memq (overlay-get ov 'sly-sync-status) '(:synced :stale))
           (sly-sync-marks--set ov :edited "Edited since the last check" "edited")
           (force-mode-line-update)))))

(defun sly-sync-marks--clear ()
  "Delete every mark and label in the buffer.
Found by property, not from `sly-sync-marks--overlays': a major mode change
\(as in `revert-buffer') resets that list but keeps the overlays."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'sly-sync-marks t)
    (remove-overlays (point-min) (point-max) 'sly-hint-kind 'sync))
  (setq sly-sync-marks--overlays nil))

(defun sly-sync-marks--redraw-all ()
  "Show every buffer's marks again, after a display option changed."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-sync-marks-mode)
        (mapc #'sly-sync-marks--render sly-sync-marks--overlays)))))

(defun sly-sync-marks--draw (entries)
  "ENTRIES: (start end status message [label]), 0-based offsets into the buffer."
  (sly-sync-marks--clear)
  (save-restriction
    (widen)
    (let ((max (point-max)))
      (dolist (e entries)
        (cl-destructuring-bind (start end status message &optional label) e
          (let ((ov (make-overlay (min max (1+ start)) (min max (1+ end)))))
            (overlay-put ov 'sly-sync-marks t)
            (overlay-put ov 'modification-hooks (list #'sly-sync-marks--edited))
            (overlay-put ov 'insert-in-front-hooks (list #'sly-sync-marks--edited))
            (push ov sly-sync-marks--overlays)
            (sly-sync-marks--set ov status message label))))))
  (force-mode-line-update))

;;;; Asking the Lisp

(defun sly-sync-marks--finish ()
  (when (timerp sly-sync-marks--watchdog) (cancel-timer sly-sync-marks--watchdog))
  (setq sly-sync-marks--watchdog nil
        sly-sync-marks--in-flight nil))

(defun sly-sync-marks--fail (message)
  (unless (equal message sly-sync-marks--last-error)
    ;; Say it once, not on every idle refresh.
    (message "sly-sync-marks: %s" message))
  (setq sly-sync-marks--last-error message)
  (force-mode-line-update))

(defun sly-sync-marks--note-problems (problems)
  "Say that the Lisp side got PROBLEMS, a list of strings, of its own.
The forms they name have no mark, which must not look like being in sync."
  (let ((text (and problems (string-join problems "\n"))))
    (when (and text (not (equal text sly-sync-marks--problems)))
      ;; Once, not on every idle refresh.
      (message "sly-sync-marks had a problem, so some marks are missing: %s" text))
    (setq sly-sync-marks--problems text)
    (force-mode-line-update)))

;;;###autoload
(defun sly-sync-marks-refresh (&optional buffer)
  "Ask the connected Lisp which definitions in BUFFER it is running."
  (interactive)
  (with-current-buffer (or buffer (current-buffer))
    (when (and sly-sync-marks-mode (sly-flymake--backend) (not sly-sync-marks--in-flight))
      (let* ((buf (current-buffer))
             (id (cl-incf sly-sync-marks--request))
             (tick (buffer-chars-modified-tick))
             (text (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
             (sent (float-time)))
        (setq sly-sync-marks--in-flight id)
        (when sly-flymake-timeout
          (setq sly-sync-marks--watchdog
                (run-at-time sly-flymake-timeout nil #'sly-sync-marks--timeout buf id)))
        (sly-flymake--eval-async
         (sly-flymake--remote-call "SYNC-STATUS" text (sly-flymake--initial-package)
                                   :file (if buffer-file-name (sly-flymake--lisp-filename buffer-file-name) 'cl:nil)
                                   :buffer (buffer-name))
         (lambda (result)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (when (eql id sly-sync-marks--in-flight) ; else timed out or reset
                 (sly-sync-marks--finish)
                 (setq sly-sync-marks-last-ms (round (* 1000 (- (float-time) sent))))
                 (condition-case err
                     (cond ((and (consp result) (eq (car result) :failed))
                            (sly-sync-marks--fail (cadr result)))
                           ;; Text changed while we asked: the idle timer will ask again.
                           ((= tick (buffer-chars-modified-tick))
                            (unless (plist-member result :marks) (error "No :marks"))
                            (setq sly-sync-marks--last-error nil)
                            (sly-sync-marks--draw (plist-get result :marks))
                            (sly-sync-marks--note-problems (plist-get result :problems))))
                   (error (sly-sync-marks--fail
                           (format "Bad reply from the Lisp (%s)" (error-message-string err))))))))))))))

(defun sly-sync-marks--timeout (buffer id)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eql id sly-sync-marks--in-flight)
        (sly-sync-marks--finish)
        (sly-sync-marks--fail (format "No reply from the Lisp after %ss" sly-flymake-timeout))))))

(defun sly-sync-marks--connection-closed (&rest _)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-sync-marks-mode)
        (sly-sync-marks--finish)))))

(defun sly-sync-marks--refresh-all (&rest _)
  (dolist (b (buffer-list))
    (when (buffer-local-value 'sly-sync-marks-mode b)
      (sly-sync-marks-refresh b))))

(defun sly-sync-marks--idle ()
  "Refresh visible buffers.  Edits, compiles and REPL definitions all show up here."
  (dolist (w (window-list))
    (let ((b (window-buffer w)))
      (when (buffer-local-value 'sly-sync-marks-mode b)
        (sly-sync-marks-refresh b)))))

;;;; Compiling only what's out of sync

(defun sly-sync-marks--compile-region (start end)
  "Compile START..END, with point there so the right package is used."
  (save-excursion
    (goto-char start)
    (pcase (sly-flymake--backend)
      ('sly (sly-compile-region start end))
      ('slime (slime-compile-region start end)))))

(defun sly-sync-marks--struct-reshape-p (ov)
  "Return non-nil if overlay OV is a DEFSTRUCT whose slots changed.
SBCL can't redefine that in place and asks in the debugger, so leave it for
a deliberate \\[sly-compile-defun]."
  (and (string-match-p "slots" (or (overlay-get ov 'help-echo) ""))
       (save-excursion
         (goto-char (overlay-start ov))
         (looking-at-p "(\\(cl:\\)?defstruct\\_>"))))

(defun sly-sync-marks-compile-stale (&optional include-elsewhere)
  "Compile, top to bottom, each form marked amber.
Forms whose loaded version came from the REPL or another file are left alone
unless INCLUDE-ELSEWHERE (the prefix argument), since compiling them replaces
that definition.  Structs whose slots changed are skipped with a message."
  (interactive "P")
  (unless (sly-flymake--backend) (user-error "Not connected to a Lisp"))
  (let ((todo '()) (skipped-structs '()) (skipped-elsewhere 0))
    (dolist (ov (sort (copy-sequence sly-sync-marks--overlays)
                      (lambda (a b) (< (overlay-start a) (overlay-start b)))))
      (let ((status (overlay-get ov 'sly-sync-status)))
        (cond ((eq status :synced))
              ((and (eq status :elsewhere) (not include-elsewhere))
               (cl-incf skipped-elsewhere))
              ((sly-sync-marks--struct-reshape-p ov)
               (push (save-excursion (goto-char (overlay-start ov)) (forward-char 1) (forward-sexp 2)
                                     (buffer-substring-no-properties
                                      (save-excursion (backward-sexp) (point)) (point)))
                     skipped-structs))
              (t (push (cons (overlay-start ov) (overlay-end ov)) todo)))))
    (setq todo (nreverse todo))
    (dolist (r todo) (sly-sync-marks--compile-region (car r) (cdr r)))
    (message "%s%s%s"
             (if todo (format "Compiling %d out-of-sync form%s" (length todo) (if (cdr todo) "s" ""))
               "Nothing to compile")
             (if (> skipped-elsewhere 0)
                 (format "; left %d defined elsewhere (C-u to include)" skipped-elsewhere) "")
             (if skipped-structs
                 (format "; skipped struct %s, whose slots changed (C-c C-c it yourself)"
                         (mapconcat #'identity (nreverse skipped-structs) ", "))
               ""))
    (length todo)))

;;;; Actions on a definition
;;
;; One table, offered by M-RET (`sly-sync-marks-act'), a click on the label,
;; the right-click menu (`context-menu-mode') and Embark.  Each action is a
;; command: called with a form overlay, or interactively on the form at point.

(defvar sly-compilation-policy)
(declare-function sly-compute-policy "sly")
(declare-function sly-edit-definition "sly")
(declare-function sly-describe-symbol "sly")
(declare-function sly-disassemble-symbol "sly")
(declare-function sly-who-calls "sly")
(declare-function sly-who-macroexpands "sly")
(declare-function sly-undefine-function "sly")
(declare-function sly-eval "sly")
(declare-function sly-read-symbol-name "sly")
(declare-function sly-trace-dialog-toggle-trace "sly-trace-dialog")

(defcustom sly-sync-marks-actions
  '(("Compile"                   sly-sync-marks-action-compile        sly-sync-marks--stale-p)
    ("Compile all out of sync"   sly-sync-marks-compile-stale         sly-sync-marks--any-stale-p)
    ("Diff with loaded version"  sly-sync-marks-action-diff           sly-sync-marks--diffable-p)
    ("Go to loaded definition"   sly-sync-marks-action-jump           sly-sync-marks--elsewhere-p)
    ("Toggle break on next call" sly-sync-marks-action-break          sly-sync-marks--loaded-function-p)
    ("Step next call"            sly-sync-marks-action-step           sly-sync-marks--function-p)
    ("Handle conditions"         sly-sync-marks-action-handler-case   sly-sync-marks--signals-p)
    ("Recover with a restart"    sly-sync-marks-action-restart        sly-sync-marks--restarts-p)
    ("Trace (dialog)"            sly-sync-marks-action-trace          sly-sync-marks--callable-p)
    ("Who calls"                 sly-sync-marks-action-who-calls      sly-sync-marks--callable-p)
    ("Describe"                  sly-sync-marks-action-describe       sly-sync-marks--loaded-p)
    ("Disassemble"               sly-sync-marks-action-disassemble    sly-sync-marks--loaded-function-p)
    ("Undefine"                  sly-sync-marks-action-undefine       sly-sync-marks--undefinable-p)
    ("Hide this mark"            sly-sync-marks-action-hide           always))
  "Actions offered for a definition: (LABEL COMMAND PREDICATE).
PREDICATE is called with the form's overlay and decides whether the action is
offered.  COMMAND is called with the overlay as its only argument."
  :type '(repeat (list string function function)))

;;;;; What the form is

(defun sly-sync-marks--ov-status (ov) (overlay-get ov 'sly-sync-status))

(defun sly-sync-marks--ov-head (ov)
  (sly-sync-marks--form-head (overlay-start ov)))

(defun sly-sync-marks--ov-op (ov) (car (sly-sync-marks--ov-head ov)))

(defun sly-sync-marks--ov-name (ov)
  "Return the name of the definition of overlay OV as a string.
That is the symbol, or the first one of a list name like DEFSTRUCT's
\(point (:conc-name p-))."
  (pcase (sly-sync-marks--ov-head ov)
    (`(,_ ,beg ,end ,_)
     (let ((text (buffer-substring-no-properties beg end)))
       (if (string-prefix-p "(" text)
           (save-excursion
             (with-syntax-table lisp-mode-syntax-table
               (goto-char beg) (down-list 1)
               (let ((s (point))) (forward-sexp 1) (buffer-substring-no-properties s (point)))))
         text)))))

(defun sly-sync-marks--ov-key (ov)
  (cons (sly-sync-marks--ov-op ov) (sly-sync-marks--ov-name ov)))

(defun sly-sync-marks--stale-p (ov) (not (eq (sly-sync-marks--ov-status ov) :synced)))
(defun sly-sync-marks--any-stale-p (_ov)
  (cl-some #'sly-sync-marks--stale-p sly-sync-marks--overlays))
(defun sly-sync-marks--loaded-p (ov) (not (eq (sly-sync-marks--ov-status ov) :missing)))
(defun sly-sync-marks--diffable-p (ov)
  (memq (sly-sync-marks--ov-status ov) '(:edited :file-saved :elsewhere)))
(defun sly-sync-marks--elsewhere-p (ov) (eq (sly-sync-marks--ov-status ov) :elsewhere))
(defun sly-sync-marks--function-p (ov)
  (member (sly-sync-marks--ov-op ov) '("defun" "defgeneric" "defmethod")))
(defun sly-sync-marks--callable-p (ov)
  (or (sly-sync-marks--function-p ov) (equal (sly-sync-marks--ov-op ov) "defmacro")))
(defun sly-sync-marks--loaded-function-p (ov)
  (and (sly-sync-marks--function-p ov) (sly-sync-marks--loaded-p ov)))
(defun sly-sync-marks--loaded-callable-p (ov)
  (and (sly-sync-marks--callable-p ov) (sly-sync-marks--loaded-p ov)))
(defun sly-sync-marks--undefinable-p (ov)
  (and (member (sly-sync-marks--ov-op ov)
               '("defun" "defgeneric" "defmacro" "defvar" "defparameter"))
       (sly-sync-marks--loaded-p ov)))

(defun sly-sync-marks--signals (ov)
  "What sly-flymake knows to come out of the code in OV, a function: its sites.
Nil without sly-flymake-signals, or when they are from before an edit."
  (and (fboundp 'sly-flymake-wrap-handler-case)
       (member (sly-sync-marks--ov-op ov) '("defun" "defmethod"))
       (eql sly-flymake--signals-tick (buffer-chars-modified-tick))
       (cl-remove-if-not (lambda (s) (and (<= (overlay-start ov) (plist-get s :start))
                                          (<= (plist-get s :end) (overlay-end ov))))
                         sly-flymake--signal-sites)))
(defun sly-sync-marks--signals-p (ov) (and (sly-sync-marks--signals ov) t))
(defun sly-sync-marks--restarts-p (ov)
  (cl-some (lambda (s) (cl-some (lambda (c) (plist-get c :restarts)) (plist-get s :conditions)))
           (sly-sync-marks--signals ov)))

;;;;; Hidden marks

(defvar-local sly-sync-marks--hidden nil
  "Keys (OP . NAME) of definitions whose marks were hidden; they survive refreshes.")

(defun sly-sync-marks--hidden-p (ov)
  (and sly-sync-marks--hidden
       (member (sly-sync-marks--ov-key ov) sly-sync-marks--hidden)))

(defun sly-sync-marks-unhide-all ()
  "Show again every mark hidden in this buffer."
  (interactive)
  (setq sly-sync-marks--hidden nil)
  (mapc #'sly-sync-marks--render sly-sync-marks--overlays)
  (message "All sync marks shown again"))

;;;;; Choosing

(defun sly-sync-marks--form-at-point ()
  (or (sly-sync-marks--at (point))
      (save-excursion (beginning-of-defun) (sly-sync-marks--at (point)))))

(defun sly-sync-marks--actions-for (ov)
  (cl-remove-if-not (lambda (a) (funcall (nth 2 a) ov)) sly-sync-marks-actions))

(defun sly-sync-marks--choose (ov)
  "Ask which action to run on OV's definition, then run it."
  (let* ((acts (sly-sync-marks--actions-for ov))
         (choice (completing-read
                  (format "%s (%s): " (or (sly-sync-marks--ov-name ov) "form")
                          (or (overlay-get ov 'sly-sync-label)
                              (sly-sync-marks--fallback-label (sly-sync-marks--ov-status ov))))
                  (mapcar #'car acts) nil t)))
    (funcall (nth 1 (assoc choice acts)) ov)))

;;;###autoload
(defun sly-sync-marks-act (&optional unhide)
  "Choose an action for the definition at point: compile, diff, debug...
With a prefix argument UNHIDE, show again the marks hidden with
\"Hide this mark\"."
  (interactive "P")
  (if unhide
      (sly-sync-marks-unhide-all)
    (let ((ov (sly-sync-marks--form-at-point)))
      (unless ov (user-error "No sync mark on the definition here"))
      (sly-sync-marks--choose ov))))

(defun sly-sync-marks-act-at-click (event)
  "Choose an action for the definition whose label was clicked in EVENT."
  (interactive "e")
  (let* ((posn (event-start event))
         (str (posn-string posn))
         (ov (and str (get-text-property (cdr str) 'sly-sync-ov (car str)))))
    (when (and ov (overlay-buffer ov))
      (select-window (posn-window posn))
      (with-current-buffer (overlay-buffer ov)
        (sly-sync-marks--choose ov)))))

(defun sly-sync-marks-context-menu (menu click)
  "Add a \"Sync\" submenu to MENU for the definition under CLICK.
For use in `context-menu-functions'."
  (let* ((pos (posn-point (event-start click)))
         (ov (and (integer-or-marker-p pos) (sly-sync-marks--at pos))))
    (when ov
      (let ((sub (make-sparse-keymap "Sync")))
        (dolist (a (reverse (sly-sync-marks--actions-for ov)))
          (let ((fn (nth 1 a)))
            (define-key sub (vector (intern (concat "sly-sync-" (nth 0 a))))
                        `(menu-item ,(nth 0 a) ,(lambda () (interactive) (funcall fn ov))))))
        (define-key-after menu [sly-sync-marks-separator] menu-bar-separator)
        (define-key-after menu [sly-sync-marks] `(menu-item "Sync" ,sub)))))
  menu)

;;;;; The actions

(defun sly-sync-marks--ov-or-point (ov)
  (or ov (sly-sync-marks--form-at-point) (user-error "No sync mark on the definition here")))

(defmacro sly-sync-marks--at-name (ov &rest body)
  "Run BODY with point on OV's definition name."
  (declare (indent 1))
  `(save-excursion
     (goto-char (or (nth 1 (sly-sync-marks--ov-head ,ov)) (1+ (overlay-start ,ov))))
     ,@body))

(defun sly-sync-marks--name-or-error (ov)
  (or (sly-sync-marks--ov-name ov) (user-error "Can't find this definition's name")))

(defun sly-sync-marks-action-compile (&optional ov)
  "Compile the definition, like \\[sly-compile-defun] on it.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (when (or (not (sly-sync-marks--struct-reshape-p ov))
            (yes-or-no-p "This struct's slots changed; SBCL will ask in the debugger how to redefine it.  Compile? "))
    (sly-sync-marks--compile-region (overlay-start ov) (overlay-end ov))))

(defun sly-sync-marks-action-step (&optional ov)
  "Compile the definition OV with full debug settings, then break on its call.
In the debugger, s, x and o step in, over and out."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (let ((name (sly-sync-marks--name-or-error ov))
        (buf (current-buffer)))
    (letrec ((after (lambda (&rest _)
                      (remove-hook 'sly-compilation-finished-hook after)
                      (when (buffer-live-p buf)
                        (with-current-buffer buf (sly-sync-marks--set-break name :on))))))
      (add-hook 'sly-compilation-finished-hook after)
      (let ((sly-compilation-policy (sly-compute-policy '(4))))
        (sly-sync-marks--compile-region (overlay-start ov) (overlay-end ov))))))

(declare-function sly-flymake-wrap-handler-case "sly-flymake-signals")
(declare-function sly-flymake-wrap-restart "sly-flymake-signals")
(declare-function sly-flymake-signals--wrap-site "sly-flymake-signals")
(declare-function sly-flymake-signals--restarts "sly-flymake-signals")

(defun sly-sync-marks--wrap (ov command usable-p)
  "Call COMMAND, which wraps the form at point, for the definition OV.
That is the region or the form at point if USABLE-P is true of what is known to
come out of it (see `sly-flymake-signals--site'), else the definition's body."
  (setq ov (sly-sync-marks--ov-or-point ov))
  (unless (and (<= (overlay-start ov) (point) (overlay-end ov))
               (or (use-region-p)
                   (let ((site (ignore-errors (sly-flymake-signals--wrap-site (point) (point)))))
                     (and site (funcall usable-p site)))))
    (deactivate-mark)
    (goto-char (overlay-start ov)))
  (call-interactively command))

(defun sly-sync-marks-action-handler-case (&optional ov)
  "Wrap the form at point, or the definition's body, in a HANDLER-CASE.
See `sly-flymake-wrap-handler-case'.  OV is the form's overlay, by default
the one at point."
  (interactive)
  (sly-sync-marks--wrap ov #'sly-flymake-wrap-handler-case #'identity))

(defun sly-sync-marks-action-restart (&optional ov)
  "Have the form at point, or the definition's body, recover with a restart.
See `sly-flymake-wrap-restart'.  OV is the form's overlay, by default the one
at point."
  (interactive)
  (sly-sync-marks--wrap ov #'sly-flymake-wrap-restart #'sly-flymake-signals--restarts))

(defun sly-sync-marks--set-break (name how)
  "Break in the debugger each time NAME is called, using SBCL's trace.
HOW is :on, :off or :toggle; it runs (trace NAME :break t) or untraces."
  (sly-flymake--eval-async
   (sly-cl-forms-call
    '(lambda (name how)
       (handler-case
           (let* ((sym (let ((*read-eval* nil)) (read-from-string name)))
                  (on (member sym (eval '(trace)) :test #'equal)))
             (if (case how (:on t) (:off nil) (t (not on)))
                 (progn (when on (eval (list 'untrace sym)))
                        (eval (list 'trace sym :break t))
                        (format nil "Will break on the next call to ~S" sym))
                 (progn (eval (list 'untrace sym))
                        (format nil "No longer breaking on ~S" sym))))
         (error (e) (format nil "Couldn't trace ~A: ~A" name e))))
    name how)
   (lambda (r) (message "%s" (if (stringp r) r (or (plist-get r :failed) r))))))

(defun sly-sync-marks-action-break (&optional ov)
  "Toggle breaking into the debugger on the definition's next call.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (sly-sync-marks--set-break (sly-sync-marks--name-or-error ov) :toggle))

(defun sly-sync-marks-action-trace (&optional ov)
  "Toggle tracing the definition in SLY's trace dialog.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (unless (fboundp 'sly-trace-dialog-toggle-trace)
    (user-error "The sly-trace-dialog contrib isn't loaded"))
  (sly-sync-marks--at-name ov (call-interactively #'sly-trace-dialog-toggle-trace)))

(defun sly-sync-marks-action-jump (&optional ov)
  "Go to where the running definition came from.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (sly-edit-definition (sly-sync-marks--name-or-error ov)))

(defun sly-sync-marks-action-who-calls (&optional ov)
  "List the callers (or, for a macro, the expanders) of the definition.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (let ((name (sly-sync-marks--name-or-error ov)))
    (if (equal (sly-sync-marks--ov-op ov) "defmacro")
        (sly-who-macroexpands name)
      (sly-who-calls name))))

(defun sly-sync-marks-action-describe (&optional ov)
  "Describe the definition's symbol.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (sly-describe-symbol (sly-sync-marks--name-or-error ov)))

(defun sly-sync-marks-action-disassemble (&optional ov)
  "Disassemble the running function.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (sly-disassemble-symbol (sly-sync-marks--name-or-error ov)))

(defun sly-sync-marks-action-undefine (&optional ov)
  "Remove the definition's function, macro or variable from the image.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (sly-sync-marks-undefine (sly-sync-marks--name-or-error ov)))

(defun sly-sync-marks-undefine (name)
  "Remove NAME's function, macro or variable from the Lisp.
Asks which when NAME is both, and confirms first.  A variable is made
unbound, so re-evaluating its `defvar' sets it again."
  (interactive (list (sly-read-symbol-name "Undefine: " t)))
  (let* ((kinds (sly-eval
                 (sly-cl-forms-call
                  '(lambda (name)
                     (let ((s (slynk::parse-symbol name)))
                       (when s
                         (remove nil
                                 (list (and (fboundp s)
                                            (if (macro-function s) "macro" "function"))
                                       (and (boundp s) (not (constantp s))
                                            "variable"))))))
                  name)))
         (kind (cond ((null kinds)
                      (user-error "%s has no function, macro or variable in the Lisp" name))
                     ((cdr kinds)
                      (completing-read (format "Undefine %s as: " name) kinds nil t))
                     (t (car kinds)))))
    (when (yes-or-no-p (format "Undefine %s %s in the Lisp? " kind name))
      (if (equal kind "variable")
          (sly-eval `(cl:progn (cl:makunbound (slynk::parse-symbol ,name)) cl:nil))
        (sly-undefine-function name))
      (message "Undefined %s %s" kind name))))

(defun sly-sync-marks-action-hide (&optional ov)
  "Hide this definition's mark until \\[universal-argument] \\[sly-sync-marks-act].
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (cl-pushnew (sly-sync-marks--ov-key ov) sly-sync-marks--hidden :test #'equal)
  (sly-sync-marks--render ov))

(defun sly-sync-marks-action-diff (&optional ov)
  "Diff the definition's text with the version the Lisp is running.
OV is the form's overlay, by default the one at point."
  (interactive)
  (setq ov (sly-sync-marks--ov-or-point ov))
  (let* ((buf (current-buffer))
         (name (or (sly-sync-marks--ov-name ov) "form"))
         (start (overlay-start ov))
         (here (buffer-substring-no-properties start (overlay-end ov)))
         (text (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
    (sly-flymake--eval-async
     (sly-flymake--remote-call "LOADED-SOURCE" text (sly-flymake--initial-package) (1- start)
                               :file (if buffer-file-name (sly-flymake--lisp-filename buffer-file-name) 'cl:nil)
                               :buffer (buffer-name))
     (lambda (r)
       (cond ((plist-get r :failed) (message "Diff: %s" (plist-get r :failed)))
             ((plist-get r :none) (message "Nothing to diff with: %s" (plist-get r :none)))
             ((plist-get r :text)
              (sly-sync-marks--show-diff name (plist-get r :origin) (plist-get r :text)
                                         (buffer-name buf) here))
             (t (message "Diff: unexpected reply %S" r)))))))

(defun sly-sync-marks--show-diff (name origin loaded bufname here)
  (let ((old (get-buffer-create (format " *sly-sync %s: %s*" name origin)))
        (new (get-buffer-create (format " *sly-sync %s: %s*" name bufname))))
    (dolist (b (list (cons old loaded) (cons new here)))
      (with-current-buffer (car b)
        (erase-buffer)
        (insert (cdr b))
        (unless (string-suffix-p "\n" (cdr b)) (insert "\n"))))
    (diff-buffers old new)))

;;;;; Embark

(defun sly-sync-marks-embark-target ()
  "Target the marked definition whose header point is on as `sly-sync-form'.
The header is the operator, name and lambda list."
  (when (bound-and-true-p sly-sync-marks-mode)
    (let ((ov (sly-sync-marks--at (point))))
      (when ov
        (let ((head (sly-sync-marks--ov-head ov)))
          (when (and head (<= (point) (nth 3 head)))
            `(sly-sync-form ,(or (sly-sync-marks--ov-name ov) "form")
                            ,(overlay-start ov) . ,(overlay-end ov))))))))

(defvar sly-sync-marks-embark-map
  (let ((m (make-sparse-keymap)))
    (define-key m "c" #'sly-sync-marks-action-compile)
    (define-key m "C" #'sly-sync-marks-compile-stale)
    (define-key m "=" #'sly-sync-marks-action-diff)
    (define-key m "." #'sly-sync-marks-action-jump)
    (define-key m "b" #'sly-sync-marks-action-break)
    (define-key m "s" #'sly-sync-marks-action-step)
    (define-key m "H" #'sly-sync-marks-action-handler-case)
    (define-key m "R" #'sly-sync-marks-action-restart)
    (define-key m "t" #'sly-sync-marks-action-trace)
    (define-key m "r" #'sly-sync-marks-action-who-calls)
    (define-key m "h" #'sly-sync-marks-action-describe)
    (define-key m "D" #'sly-sync-marks-action-disassemble)
    (define-key m "U" #'sly-sync-marks-action-undefine)
    (define-key m "x" #'sly-sync-marks-action-hide)
    m)
  "Embark actions on a `sly-sync-form' target.")

(defun sly-sync-marks-embark-symbol-target ()
  "Target the Lisp symbol at point as `sly-symbol' in SLY buffers."
  (when (or (bound-and-true-p sly-editing-mode) (derived-mode-p 'sly-mrepl-mode))
    (let ((b (bounds-of-thing-at-point 'symbol)))
      (when b
        `(sly-symbol ,(buffer-substring-no-properties (car b) (cdr b)) . ,b)))))

(defvar sly-sync-marks-symbol-embark-map
  (let ((m (make-sparse-keymap)))
    (define-key m "U" #'sly-sync-marks-undefine)
    m)
  "Embark actions on a `sly-symbol' target (any symbol in a SLY buffer).")

(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar embark-general-map)
(defvar embark-identifier-map)
(defvar embark-target-injection-hooks)
(with-eval-after-load 'embark
  (set-keymap-parent sly-sync-marks-embark-map embark-general-map)
  (set-keymap-parent sly-sync-marks-symbol-embark-map embark-identifier-map)
  ;; Added first, so the definition target (added next) comes before it.
  (add-to-list 'embark-target-finders #'sly-sync-marks-embark-symbol-target)
  (add-to-list 'embark-target-finders #'sly-sync-marks-embark-target)
  (add-to-list 'embark-keymap-alist '(sly-symbol . sly-sync-marks-symbol-embark-map))
  (add-to-list 'embark-keymap-alist '(sly-sync-form . sly-sync-marks-embark-map))
  ;; Definition actions find their form from point; any prompt they show
  ;; (say, a confirmation) is not for the target, so Embark mustn't type it in.
  (map-keymap (lambda (_key cmd)
                (when (and (symbolp cmd) (string-prefix-p "sly-" (symbol-name cmd)))
                  (add-to-list 'embark-target-injection-hooks
                               (list cmd #'embark--ignore-target))))
              sly-sync-marks-embark-map))

;;;; Commands and mode line

(defun sly-sync-marks--at (pos)
  (cl-find-if (lambda (ov) (overlay-get ov 'sly-sync-marks)) (overlays-at pos)))

(defun sly-sync-marks-describe ()
  "Say why the form at point is marked."
  (interactive)
  (let ((ov (or (sly-sync-marks--at (point))
                (save-excursion (beginning-of-defun) (sly-sync-marks--at (point))))))
    (message "%s" (cond (ov (overlay-get ov 'help-echo))
                        (sly-sync-marks--problems
                         (concat "No mark here; the last refresh had a problem: " sly-sync-marks--problems))
                        (t "No mark here")))))

(defun sly-sync-marks-next ()
  "Jump to the next form that differs from what the Lisp is running."
  (interactive)
  (let ((next (cl-loop for ov in sly-sync-marks--overlays
                       when (and (not (eq (overlay-get ov 'sly-sync-status) :synced))
                                 (> (overlay-start ov) (point)))
                       minimize (overlay-start ov))))
    (if (and next (> next 0))
        (progn (goto-char next) (sly-sync-marks-describe))
      (user-error "Everything below point matches what the Lisp is running"))))

(defun sly-sync-marks--lighter ()
  (let ((n (cl-count-if (lambda (ov) (not (eq (overlay-get ov 'sly-sync-status) :synced)))
                        sly-sync-marks--overlays)))
    (cond (sly-sync-marks--last-error
           (propertize " Sync[!]" 'face 'error
                       'help-echo (concat "Last refresh failed: " sly-sync-marks--last-error)))
          (sly-sync-marks--problems
           (propertize (if (> n 0) (format " Sync:%d[?]" n) " Sync[?]") 'face 'warning
                       'help-echo (concat "Some marks are missing, after a problem in sly-sync-marks itself:\n"
                                          sly-sync-marks--problems)))
          ((> n 0) (format " Sync:%d" n))
          (t " Sync"))))

(defvar sly-sync-marks-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "M-RET") #'sly-sync-marks-act)
    m))

(defun sly-sync-marks--mode-in-use-p ()
  "Non-nil if `sly-sync-marks-mode' is on in any buffer."
  (cl-some (lambda (b) (buffer-local-value 'sly-sync-marks-mode b))
           (buffer-list)))

(defun sly-sync-marks--remove-global ()
  "Cancel the idle timer and remove the global hooks of `sly-sync-marks-mode'."
  (when (timerp sly-sync-marks--timer) (cancel-timer sly-sync-marks--timer))
  (setq sly-sync-marks--timer nil)
  (remove-hook 'sly-compilation-finished-hook #'sly-sync-marks--refresh-all)
  (remove-hook 'slime-compilation-finished-hook #'sly-sync-marks--refresh-all)
  (remove-hook 'sly-connected-hook #'sly-sync-marks--refresh-all)
  (remove-hook 'slime-connected-hook #'sly-sync-marks--refresh-all)
  (remove-hook 'sly-net-process-close-hooks #'sly-sync-marks--connection-closed)
  (remove-hook 'slime-net-process-close-hooks #'sly-sync-marks--connection-closed))

;;;###autoload
(define-minor-mode sly-sync-marks-mode
  "Mark top-level definitions that differ from what the connected Lisp is running."
  :lighter (:eval (sly-sync-marks--lighter))
  (if sly-sync-marks-mode
      (progn
        (add-hook 'after-save-hook #'sly-sync-marks-refresh nil t)
        (add-hook 'change-major-mode-hook #'sly-sync-marks--clear nil t)
        (add-hook 'context-menu-functions #'sly-sync-marks-context-menu 20 t)
        (add-hook 'sly-compilation-finished-hook #'sly-sync-marks--refresh-all)
        (add-hook 'slime-compilation-finished-hook #'sly-sync-marks--refresh-all)
        (add-hook 'sly-connected-hook #'sly-sync-marks--refresh-all)
        (add-hook 'slime-connected-hook #'sly-sync-marks--refresh-all)
        (add-hook 'sly-net-process-close-hooks #'sly-sync-marks--connection-closed)
        (add-hook 'slime-net-process-close-hooks #'sly-sync-marks--connection-closed)
        (unless sly-sync-marks--timer
          (setq sly-sync-marks--timer
                (run-with-idle-timer sly-sync-marks-idle-delay t #'sly-sync-marks--idle)))
        (sly-sync-marks-refresh))
    (remove-hook 'after-save-hook #'sly-sync-marks-refresh t)
    (remove-hook 'change-major-mode-hook #'sly-sync-marks--clear t)
    (remove-hook 'context-menu-functions #'sly-sync-marks-context-menu t)
    (sly-sync-marks--finish)
    (sly-sync-marks--clear)
    (unless (sly-sync-marks--mode-in-use-p)
      (sly-sync-marks--remove-global))))

;;;; As a SLY contrib
;;
;; Add `sly-sync-marks' to `sly-contribs' (with this directory on
;; `load-path'): Lisp buffers then get `sly-sync-marks-mode'.

(defun sly-sync-marks--require-module ()
  "Load the Lisp side (slynk-flymake) into this connection, if it can."
  (sly-cl-forms-require (list sly-flymake-internals-file sly-flymake-lisp-file)))

(defvar sly-sync-marks--path)

(defun sly-sync-marks--define-contrib ()
  ;; Through `eval' so this file compiles and loads without SLY.
  (eval '(define-sly-contrib sly-sync-marks
           "Mark forms that differ from what the Lisp is running."
           (:on-load
            (sly-cl-forms-contrib-hook #'sly-sync-marks--require-module)
            (add-hook 'sly-editing-mode-hook #'sly-sync-marks-mode)
            (sly-cl-forms-each-editing-buffer (lambda () (sly-sync-marks-mode 1))))
           (:on-unload
            (remove-hook 'sly-connected-hook #'sly-sync-marks--require-module)
            (remove-hook 'sly-editing-mode-hook #'sly-sync-marks-mode)
            (sly-cl-forms-each-editing-buffer (lambda () (sly-sync-marks-mode -1)))))
        t)
  (setq sly-sync-marks--path (file-name-directory sly-flymake-lisp-file)))

(with-eval-after-load 'sly (sly-sync-marks--define-contrib))

(provide 'sly-sync-marks)
;;; sly-sync-marks.el ends here
