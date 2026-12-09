;;; branch-review-blame.el --- Annotate live buffers with branch commits  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools

;;; Commentary:

;; `branch-review-blame-mode' marks every line of a live, editable
;; buffer that differs from the base revision, and names the branch
;; commit that introduced it (or "uncommitted").  Lines from the base
;; are left alone.  Deleted lines are invisible to blame; pair this
;; with a gutter such as diff-hl pointed at the same base.
;;
;; Architecture:
;;
;; - `branch-review-blame-step' is a pure state machine:
;;     (STATE EVENT CONFIG) -> (NEW-STATE . EFFECTS)
;;   Events: (:refresh TICK) (:edited) (:blame-done REQUEST RESULT TICK)
;;           (:disable)
;;   Effects: (:start-blame REQUEST) (:cancel-blame) (:start-timer SECS)
;;            (:cancel-timer) (:render CHUNKS) (:clear) (:notify CHUNKS)
;;            (:message STRING)
;; - `branch-review-blame-render-specs' turns chunks into overlay specs.
;; - `branch-review-blame-dispatch' is the only place that performs
;;   effects; it holds the buffer-local process, timer and overlays.
;;
;; Other code reacts to new chunks via
;; `branch-review-blame-update-functions' and reads them with
;; `branch-review-blame-chunks' / `branch-review-blame-chunk-at'.

;;; Code:

(require 'branch-review-core)
(require 'branch-review-git)

;;;; Options

(defgroup branch-review-blame nil
  "Annotate live buffers with the branch commits that changed them."
  :group 'branch-review
  :prefix "branch-review-blame-")

(defface branch-review-blame-changed
  '((((class color) (background dark)) :background "#1d2b22" :extend t)
    (((class color) (background light)) :background "#eaf5ea" :extend t)
    (t :inherit highlight))
  "Face for lines changed by a branch commit.")

(defface branch-review-blame-uncommitted
  '((((class color) (background dark)) :background "#2e2a1a" :extend t)
    (((class color) (background light)) :background "#fbf3dc" :extend t)
    (t :inherit highlight))
  "Face for lines changed but not committed yet.")

(defface branch-review-blame-heading
  '((t :inherit shadow :slant italic :extend t))
  "Face for chunk headings.")

(defcustom branch-review-blame-heading-function
  #'branch-review-blame-default-heading
  "Function of one chunk returning a heading string, or nil for none.
The string is shown above the chunk and should end in a newline.
Set to nil to only highlight changed lines."
  :type '(choice (const :tag "No headings" nil) function))

(defcustom branch-review-blame-idle-delay 1.0
  "Seconds of idle time after an edit before re-blaming.
nil means only refresh on save, revert and base changes."
  :type '(choice (const :tag "Never" nil) number))

(defcustom branch-review-blame-stale-delay 0.5
  "Seconds before retrying when the buffer changed while blaming."
  :type 'number)

(defcustom branch-review-blame-eldoc t
  "Whether to describe the chunk at point through eldoc."
  :type 'boolean)

(defcustom branch-review-show-commit-function
  #'branch-review-show-commit-default
  "Function called with a revision (nil for uncommitted) and file name."
  :type 'function)

(defvar branch-review-blame-update-functions nil
  "Abnormal hook run in the buffer after chunks are redrawn.
Each function receives the list of branch chunks.")

;;;; State machine (pure)

(cl-defstruct (branch-review-blame-state
               (:constructor branch-review-blame-state-create)
               (:copier nil))
  "Blame state of one buffer.
STATUS is `idle' or `running'.  REQUEST identifies the latest blame
started, TICK the buffer text it was started on, and CHUNKS the
branch chunks currently shown."
  (status 'idle) (request 0) tick chunks)

(defun branch-review-blame-step (state event config)
  "Advance STATE by EVENT.  Return (NEW-STATE . EFFECTS).
CONFIG is a plist with :idle-delay and :stale-delay.  See the
Commentary for the events and effects."
  (pcase-let (((cl-struct branch-review-blame-state status request tick chunks)
               state))
    (pcase event
      (`(:refresh ,now)
       (let ((next (1+ request)))
         (cons (branch-review-blame-state-create
                :status 'running :request next :tick now :chunks chunks)
               `((:cancel-timer) (:cancel-blame) (:start-blame ,next)))))
      ('(:edited)
       (cons state
             (when-let* ((delay (plist-get config :idle-delay)))
               `((:start-timer ,delay)))))
      (`(:blame-done ,done ,result ,now)
       (if (not (and (eq status 'running) (eql done request)))
           (cons state nil)             ; superseded
         (let ((idle (branch-review-blame-state-create
                      :status 'idle :request request :tick tick :chunks chunks)))
           (pcase result
             (`(:error . ,message) (cons idle `((:message ,message))))
             ((guard (not (equal now tick)))
              ;; The text changed while git ran; line numbers are off.
              (cons idle `((:start-timer ,(plist-get config :stale-delay)))))
             (`(:ok . ,all)
              (let ((branch (seq-filter #'branch-review-chunk-branch-p all)))
                (cons (branch-review-blame-state-create
                       :status 'idle :request request :tick tick :chunks branch)
                      `((:render ,branch) (:notify ,branch)))))))))
      ('(:disable)
       (cons (branch-review-blame-state-create :request request)
             '((:cancel-timer) (:cancel-blame) (:clear)))))))

(defun branch-review-blame-default-heading (chunk)
  "Return a heading line for CHUNK."
  (propertize (concat (branch-review-chunk-description chunk) "\n")
              'face 'branch-review-blame-heading))

(defun branch-review-blame-render-specs (chunks heading-function)
  "Return overlay specs for CHUNKS.
Each spec is a plist with :beg and :end lines and the overlay
properties :chunk, :face, :help-echo and :heading.
HEADING-FUNCTION, if non-nil, makes the heading from a chunk."
  (mapcar (lambda (chunk)
            (list :beg (branch-review-chunk-beg chunk)
                  :end (branch-review-chunk-end chunk)
                  :chunk chunk
                  :face (if (branch-review-chunk-uncommitted-p chunk)
                            'branch-review-blame-uncommitted
                          'branch-review-blame-changed)
                  :help-echo (branch-review-chunk-description chunk)
                  :heading (and heading-function
                                (funcall heading-function chunk))))
          chunks))

;;;; Interpreter

(defvar branch-review-blame-mode)
(declare-function magit-show-commit "magit-diff")

(defvar branch-review-blame--quiet nil
  "Non-nil while the global mode enables buffers; suppresses hints.")

(defvar-local branch-review-blame--state nil)
(defvar-local branch-review-blame--process nil)
(defvar-local branch-review-blame--timer nil)
(defvar-local branch-review-blame--overlays nil)

(defun branch-review-blame-chunks ()
  "Return the branch chunks currently shown in this buffer."
  (and branch-review-blame--state
       (branch-review-blame-state-chunks branch-review-blame--state)))

(defun branch-review-blame-dispatch (event)
  "Feed EVENT to the state machine and perform the resulting effects."
  (pcase-let ((`(,state . ,effects)
               (branch-review-blame-step
                (or branch-review-blame--state (branch-review-blame-state-create))
                event
                (list :idle-delay branch-review-blame-idle-delay
                      :stale-delay branch-review-blame-stale-delay))))
    (setq branch-review-blame--state state)
    (mapc #'branch-review-blame--perform effects)))

(defun branch-review-blame--perform (effect)
  "Perform EFFECT in the current buffer."
  (pcase effect
    ('(:cancel-timer)
     (when branch-review-blame--timer
       (cancel-timer branch-review-blame--timer)
       (setq branch-review-blame--timer nil)))
    (`(:start-timer ,delay)
     (branch-review-blame--perform '(:cancel-timer))
     (setq branch-review-blame--timer
           (run-with-idle-timer delay nil #'branch-review-blame--timer-fired
                                (current-buffer))))
    ('(:cancel-blame)
     (branch-review-git-cancel branch-review-blame--process)
     (setq branch-review-blame--process nil))
    (`(:start-blame ,request) (branch-review-blame--start request))
    (`(:render ,chunks)
     (branch-review-blame--apply-specs
      (branch-review-blame-render-specs chunks branch-review-blame-heading-function)))
    ('(:clear) (branch-review-blame--apply-specs nil))
    (`(:notify ,chunks)
     (run-hook-with-args 'branch-review-blame-update-functions chunks))
    (`(:message ,message) (message "branch-review-blame: %s" message))))

(defun branch-review-blame--start (request)
  "Start blaming the current buffer for REQUEST."
  (let ((buffer (current-buffer))
        (base (branch-review-base-rev)))
    (if (not base)
        (branch-review-blame-dispatch
         `(:blame-done ,request ,(branch-review-error "No base revision")
                       ,(buffer-chars-modified-tick)))
      (setq branch-review-blame--process
            (branch-review-git-blame
             (file-name-directory buffer-file-name)
             (file-name-nondirectory buffer-file-name)
             base
             (save-restriction
               (widen)
               (buffer-substring-no-properties (point-min) (point-max)))
             (or buffer-file-coding-system 'utf-8)
             (lambda (result)
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq branch-review-blame--process nil)
                   (branch-review-blame-dispatch
                    `(:blame-done ,request ,result
                                  ,(buffer-chars-modified-tick)))))))))))

(defun branch-review-blame--timer-fired (buffer)
  "Refresh BUFFER if it is live and the mode is still on."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq branch-review-blame--timer nil)
      (when branch-review-blame-mode (branch-review-blame-refresh)))))

(defun branch-review-blame--apply-specs (specs)
  "Replace this buffer's chunk overlays with ones made from SPECS."
  (mapc #'delete-overlay branch-review-blame--overlays)
  (setq branch-review-blame--overlays nil)
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((line 1))
        (dolist (spec specs)
          (forward-line (- (plist-get spec :beg) line))
          (let ((start (point)))
            (forward-line (1+ (- (plist-get spec :end) (plist-get spec :beg))))
            (setq line (1+ (plist-get spec :end)))
            (let ((ov (make-overlay start (point) nil nil nil)))
              (overlay-put ov 'branch-review-chunk (plist-get spec :chunk))
              (overlay-put ov 'face (plist-get spec :face))
              (overlay-put ov 'help-echo (plist-get spec :help-echo))
              (overlay-put ov 'before-string (plist-get spec :heading))
              (overlay-put ov 'priority -50)
              (overlay-put ov 'evaporate t)
              (push ov branch-review-blame--overlays))))))))

;;;; Mode

(defun branch-review-blame-refresh ()
  "Re-blame the current buffer against the base revision."
  (interactive)
  (branch-review-blame-dispatch `(:refresh ,(buffer-chars-modified-tick))))

(defun branch-review-blame--edited (&rest _)
  "Note an edit to the buffer."
  (branch-review-blame-dispatch '(:edited)))

(defun branch-review-blame-chunk-at (&optional pos)
  "Return the branch chunk at POS (default point), or nil."
  (seq-some (lambda (ov) (overlay-get ov 'branch-review-chunk))
            (overlays-at (or pos (point)))))

(defun branch-review-blame--eldoc (callback &rest _)
  "Eldoc backend describing the chunk at point via CALLBACK."
  (when-let* ((chunk (branch-review-blame-chunk-at)))
    (funcall callback (branch-review-chunk-description chunk) :thing "branch")))

(defconst branch-review-blame--hooks
  '((after-save-hook . branch-review-blame-refresh)
    (after-revert-hook . branch-review-blame-refresh)
    (branch-review-base-changed-hook . branch-review-blame-refresh)
    (after-change-functions . branch-review-blame--edited))
  "Buffer-local hooks installed by `branch-review-blame-mode'.")

(defvar-keymap branch-review-blame-mode-map
  :doc "Keymap for `branch-review-blame-mode'."
  "C-x v n" #'branch-review-blame-next-chunk
  "C-x v p" #'branch-review-blame-previous-chunk
  "C-x v RET" #'branch-review-blame-show-commit)

;;;###autoload
(define-minor-mode branch-review-blame-mode
  "Highlight lines this branch changed and name the commit responsible.
The buffer stays editable; annotations follow edits and refresh
after saves and, optionally, idle time."
  :lighter " BrBlame"
  :keymap branch-review-blame-mode-map
  (if (not branch-review-blame-mode)
      (progn
        (pcase-dolist (`(,hook . ,fn) branch-review-blame--hooks)
          (remove-hook hook fn t))
        (remove-hook 'eldoc-documentation-functions #'branch-review-blame--eldoc t)
        (branch-review-blame-dispatch '(:disable)))
    (cond ((not buffer-file-name)
           (setq branch-review-blame-mode nil)
           (user-error "Buffer is not visiting a file"))
          ((not (branch-review-base-rev))
           (setq branch-review-blame-mode nil)
           (user-error "No base revision; set `branch-review-base'")))
    (pcase-dolist (`(,hook . ,fn) branch-review-blame--hooks)
      (add-hook hook fn nil t))
    (when branch-review-blame-eldoc
      (add-hook 'eldoc-documentation-functions #'branch-review-blame--eldoc nil t))
    (unless branch-review-blame--quiet
      (branch-review-blame--explain-empty-range (branch-review-base-rev)))
    (branch-review-blame-refresh)))

(defun branch-review-blame--explain-empty-range (base)
  "Tell the user when HEAD has no commits beyond BASE."
  (when (eql 0 (branch-review-git-ahead-count base))
    (message "HEAD has no commits beyond %s (already merged?); only uncommitted \
edits will show.  Change the base with `branch-review-set-base'" base)))

(defun branch-review-blame--turn-on ()
  "Enable `branch-review-blame-mode' in git-tracked file buffers."
  (when (and buffer-file-name
             (not branch-review-blame-mode)
             (equal (branch-review-git-string "rev-parse" "--is-inside-work-tree")
                    "true")
             (branch-review-base-rev))
    (let ((branch-review-blame--quiet t))
      (branch-review-blame-mode 1))))

;;;###autoload
(define-globalized-minor-mode global-branch-review-blame-mode
  branch-review-blame-mode branch-review-blame--turn-on
  :group 'branch-review-blame)

;;;; Navigation

(defun branch-review-blame--starts ()
  "Return the sorted start positions of chunk overlays."
  (sort (delq nil (mapcar #'overlay-start branch-review-blame--overlays)) #'<))

(defun branch-review-blame-next-chunk (&optional n)
  "Move to the start of the Nth next changed chunk."
  (interactive "p")
  (dotimes (_ (or n 1))
    (goto-char (or (seq-find (lambda (p) (> p (point)))
                             (branch-review-blame--starts))
                   (user-error "No later branch change")))))

(defun branch-review-blame-previous-chunk (&optional n)
  "Move to the start of the Nth previous changed chunk."
  (interactive "p")
  (dotimes (_ (or n 1))
    (let ((here (if-let* ((ov (seq-find
                               (lambda (o) (overlay-get o 'branch-review-chunk))
                               (overlays-at (point)))))
                    (overlay-start ov)
                  (point))))
      (goto-char (or (car (last (seq-filter (lambda (p) (< p here))
                                            (branch-review-blame--starts))))
                     (user-error "No earlier branch change"))))))

(defun branch-review-show-commit-default (rev file)
  "Show REV with magit when available, else with git show.
REV nil means show the uncommitted changes to FILE."
  (if (and rev (require 'magit nil t))
      (magit-show-commit rev)
    (let ((dir default-directory)
          (buf (get-buffer-create "*branch-review-commit*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (default-directory dir))
          (erase-buffer)
          (if rev
              (process-file "git" nil t nil "--no-pager" "show" rev)
            (process-file "git" nil t nil "--no-pager" "diff" "HEAD" "--" file))
          (goto-char (point-min))
          (diff-mode)
          (view-mode 1)))
      (display-buffer buf))))

(defun branch-review-blame-show-commit ()
  "Show the commit that produced the chunk at point."
  (interactive)
  (let ((chunk (or (branch-review-blame-chunk-at)
                   (user-error "No branch change at point"))))
    (funcall branch-review-show-commit-function
             (when-let* ((commit (branch-review-chunk-commit chunk)))
               (branch-review-commit-rev commit))
             (file-name-nondirectory buffer-file-name))))

(defvar-keymap branch-review-blame-repeat-map
  :doc "Repeat map for moving between branch changes."
  :repeat (:exit (branch-review-blame-show-commit))
  "n" #'branch-review-blame-next-chunk
  "p" #'branch-review-blame-previous-chunk
  "RET" #'branch-review-blame-show-commit)

(provide 'branch-review-blame)
;;; branch-review-blame.el ends here
