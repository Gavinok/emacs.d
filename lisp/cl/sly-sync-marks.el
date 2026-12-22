;;; sly-sync-marks.el --- Mark forms that differ from what the Lisp is running  -*- lexical-binding: t; -*-

;; Prototype, in the spirit of CIDER's load-state indicators.  A fringe mark on each
;; top-level definition says whether the connected Lisp is running this text:
;;
;;   green   compiled or loaded from exactly this text
;;   amber   edited since compiled, not loaded yet, loaded from another file or
;;           the REPL, or the file was saved after it was loaded
;;
;; Usage:  (load "/path/to/sly-sync-marks.el")   then M-x sly-sync-marks-mode
;; Hover a mark (or C-c C-s with point in the form) to see why; C-c C-] jumps to the
;; next amber form; C-c M-k compiles just the amber forms.  It shares its Lisp side with sly-flymake.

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
  '((((background dark)) :foreground "#6abf69")
    (t :foreground "#2e7d32"))
  "Mark for a form the Lisp is running as written.")

(defface sly-sync-marks-stale
  '((((background dark)) :foreground "#ffb74d")
    (t :foreground "#e65100"))
  "Mark for a form that differs from what the Lisp is running.")

(defcustom sly-sync-marks-idle-delay 1.5
  "Seconds of idle time before the marks are refreshed."
  :type 'number)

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
(defvar sly-sync-marks--request 0)
(defvar sly-sync-marks--timer nil)
(defvar sly-sync-marks-last-ms nil "Round trip of the last refresh, in ms.")

;;;; Drawing

(defun sly-sync-marks--indicator (stale)
  (propertize " " 'display
              `(left-fringe sly-sync-marks-bar
                            ,(if stale 'sly-sync-marks-stale 'sly-sync-marks-synced))))

(defun sly-sync-marks--set (ov status message)
  (let ((stale (not (eq status :synced))))
    (overlay-put ov 'sly-sync-status status)
    (overlay-put ov 'help-echo message)
    (overlay-put ov 'before-string (sly-sync-marks--indicator stale))))

(defun sly-sync-marks--edited (ov after &rest _)
  "Turn a green mark amber as soon as its form is edited, like CIDER does."
  (when (and after (eq (overlay-get ov 'sly-sync-status) :synced))
    (sly-sync-marks--set ov :edited "Edited since the last check")
    (force-mode-line-update)))

(defun sly-sync-marks--clear ()
  (mapc #'delete-overlay sly-sync-marks--overlays)
  (setq sly-sync-marks--overlays nil))

(defun sly-sync-marks--draw (entries)
  (sly-sync-marks--clear)
  (save-restriction
    (widen)
    (let ((max (point-max)))
      (dolist (e entries)
        (cl-destructuring-bind (start end status message) e
          (let ((ov (make-overlay (min max (1+ start)) (min max (1+ end)))))
            (overlay-put ov 'sly-sync-marks t)
            (overlay-put ov 'modification-hooks (list #'sly-sync-marks--edited))
            (overlay-put ov 'insert-in-front-hooks (list #'sly-sync-marks--edited))
            (sly-sync-marks--set ov status message)
            (push ov sly-sync-marks--overlays))))))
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
                                   :file (and buffer-file-name (expand-file-name buffer-file-name))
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
                            (setq sly-sync-marks--last-error nil)
                            (sly-sync-marks--draw result)))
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
  "C-c C-c on START..END, with point there so the right package is used."
  (save-excursion
    (goto-char start)
    (pcase (sly-flymake--backend)
      ('sly (sly-compile-region start end))
      ('slime (slime-compile-region start end)))))

(defun sly-sync-marks--struct-reshape-p (ov)
  "True for a DEFSTRUCT whose slots changed: SBCL can't redefine that in place,
and asks in the debugger, so leave it for a deliberate C-c C-c."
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

;;;; Commands and mode line

(defun sly-sync-marks--at (pos)
  (cl-find-if (lambda (ov) (overlay-get ov 'sly-sync-marks)) (overlays-at pos)))

(defun sly-sync-marks-describe ()
  "Say why the form at point is marked."
  (interactive)
  (let ((ov (or (sly-sync-marks--at (point))
                (save-excursion (beginning-of-defun) (sly-sync-marks--at (point))))))
    (message "%s" (if ov (overlay-get ov 'help-echo) "No mark here"))))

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
          ((> n 0) (format " Sync:%d" n))
          (t " Sync"))))

(defvar sly-sync-marks-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c C-s") #'sly-sync-marks-describe)
    (define-key m (kbd "C-c C-]") #'sly-sync-marks-next)
    (define-key m (kbd "C-c M-k") #'sly-sync-marks-compile-stale)
    m))

;;;###autoload
(define-minor-mode sly-sync-marks-mode
  "Mark top-level definitions that differ from what the connected Lisp is running."
  :lighter (:eval (sly-sync-marks--lighter))
  (if sly-sync-marks-mode
      (progn
        (add-hook 'after-save-hook #'sly-sync-marks-refresh nil t)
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
    (sly-sync-marks--finish)
    (sly-sync-marks--clear)))

(provide 'sly-sync-marks)
;;; sly-sync-marks.el ends here
