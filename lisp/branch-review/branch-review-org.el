;;; branch-review-org.el --- Org-mode review notes for branch-review  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools, outlines

;;; Commentary:

;; Manages a per-worktree `review.org' buffer for reviewing branches
;; and pull requests alongside an AI agent.
;;
;; Architecture:
;; - Pure core: finding representation, Org formatting, initial file
;;   template, `orgit-topic' ID encoding, and the sync decision table.
;; - Effectful edge: worktree discovery, `.git/info/exclude', native
;;   `org-capture' integration, `next-error' navigation, and
;;   `branch-review-org-mode' (turn-based `read-only-mode' locking and
;;   delicate `revert-buffer' via `replace-buffer-contents').
;;
;; No global keybindings or `org-capture-templates' entries are
;; modified automatically; bind `branch-review-org-open',
;; `branch-review-org-capture', `branch-review-org-next-finding', and
;; `branch-review-org-prev-finding' however you prefer.

;;; Code:

(require 'branch-review-git)
(require 'cl-lib)
(require 'org)
(require 'org-capture)
(require 'seq)
(require 'subr-x)

(defgroup branch-review-org nil
  "Org-mode review notes for `branch-review'."
  :group 'branch-review)

(defcustom branch-review-org-file-name "review.org"
  "Filename for the review document at the worktree root."
  :type 'string
  :group 'branch-review-org)

(defcustom branch-review-org-severities
  '("High" "Medium" "Low" "Test gaps")
  "Ordered severity headings under `* Findings'."
  :type '(repeat string)
  :group 'branch-review-org)

(defcustom branch-review-org-revert-timeout 0.5
  "Maximum seconds spent computing a minimal diff in `replace-buffer-contents'."
  :type 'number
  :group 'branch-review-org)

;;; Pure core

(defconst branch-review-org-active-states '("TODO" "DISCUSS" "ACCEPTED")
  "Active Org TODO states for `review.org' findings.")

(defconst branch-review-org-done-states '("REJECTED" "POSTED")
  "Done Org TODO states for `review.org' findings.")

(defconst branch-review-org-todo-keywords
  (append branch-review-org-active-states branch-review-org-done-states)
  "All valid Org TODO keywords for `review.org' findings.")

(defun branch-review-org-todo-line ()
  "Return the `#+TODO:' header line for `review.org'."
  (format "#+TODO: %s | %s"
          (string-join branch-review-org-active-states " ")
          (string-join branch-review-org-done-states " ")))

(cl-defstruct (branch-review-org-finding
               (:constructor branch-review-org-finding-create)
               (:copier nil))
  "A single review finding (captured, formatted, or parsed from `review.org')."
  (title "" :type string)
  (severity "Medium" :type (or null string))
  (file nil :type (or null string))
  (line nil :type (or null integer))
  (end-line nil :type (or null integer))
  (side "RIGHT" :type (or null string))
  (commit nil :type (or null string))
  (anchor nil :type (or null string))
  (label nil :type (or null string))
  (body "" :type string)
  (by nil :type (or null string))
  (state "TODO" :type (or null string))
  (summary-only nil :type boolean)
  (pos nil :type (or null integer)))

(defun branch-review-org-orgit-topic-id (repo-node-id kind number)
  "Encode a Forge `orgit-topic' ID for REPO-NODE-ID, KIND, and NUMBER.
KIND is \"pullreq\" or \"issue\".  NUMBER is an integer or string."
  (base64-encode-string
   (format "github.com:%s:%s%s" repo-node-id kind number)
   t))

(defun branch-review-org-sync-action (modified-p disk-changed-p file-exists-p)
  "Decide how to reconcile a `review.org' buffer after an agent turn.
MODIFIED-P is non-nil when the buffer has unsaved edits.
DISK-CHANGED-P is non-nil when the visited file changed on disk.
FILE-EXISTS-P is non-nil when the visited file exists on disk.
Return one of `noop', `sync', or `conflict'."
  (cond
   ((not file-exists-p) 'noop)
   ((not disk-changed-p) 'noop)
   (modified-p 'conflict)
   (t 'sync)))

(defun branch-review-org-check-branch (recorded-branch current-branch)
  "Verify RECORDED-BRANCH matches CURRENT-BRANCH.
Return `(ok . CURRENT-BRANCH)' when compatible or either is nil,
otherwise `(err . MESSAGE)'."
  (if (and recorded-branch current-branch
           (not (string= recorded-branch current-branch)))
      (cons 'err (format "review.org is for branch %S, but current branch is %S"
                         recorded-branch current-branch))
    (cons 'ok current-branch)))

(defun branch-review-org--location-label (finding)
  "Return a concise link label for FINDING."
  (or (and (branch-review-org-finding-label finding)
           (not (string-empty-p (branch-review-org-finding-label finding)))
           (branch-review-org-finding-label finding))
      (let ((line (branch-review-org-finding-line finding))
            (end-line (branch-review-org-finding-end-line finding)))
        (cond
         ((and line end-line (> end-line line))
          (format "L%d–L%d" line end-line))
         (line (format "L%d" line))
         (t (or (branch-review-org-finding-file finding) "location"))))))

(defun branch-review-org--finding-properties (finding include-by)
  "Return an alist of Org property pairs for FINDING.
Include `BY' only when INCLUDE-BY is non-nil and slot `by' is set."
  (let ((file (branch-review-org-finding-file finding))
        (line (branch-review-org-finding-line finding))
        (side (branch-review-org-finding-side finding))
        (commit (branch-review-org-finding-commit finding))
        (anchor (branch-review-org-finding-anchor finding))
        (by (branch-review-org-finding-by finding)))
    (delq nil
          (list
           (when (and include-by by) (cons "BY" by))
           (when file (cons "FILE" file))
           (when line (cons "LINE" (number-to-string line)))
           (when (and file side) (cons "SIDE" side))
           (when commit (cons "COMMIT" commit))
           (when (and anchor (not (string-empty-p anchor)))
             (cons "ANCHOR" anchor))))))

(defun branch-review-org--format-properties (props)
  "Format property alist PROPS as a list of Org drawer lines."
  (when props
    (append (list ":PROPERTIES:")
            (mapcar (lambda (pair)
                      (format ":%-8s %s" (concat (car pair) ":") (cdr pair)))
                    props)
            (list ":END:"))))

(defun branch-review-org--comment-on-line (finding)
  "Return the `- Comment on: ...' line for FINDING, or nil."
  (when-let* ((file (branch-review-org-finding-file finding)))
    (let* ((line (branch-review-org-finding-line finding))
           (target (if line (format "file:%s::%d" file line) (format "file:%s" file)))
           (label (branch-review-org--location-label finding)))
      (format "- Comment on: [[%s][%s]]" target label))))

(defun branch-review-org-format-finding (finding)
  "Render FINDING as an Org level-3 heading string.
Omits `:BY:' when FINDING's `by' slot is nil (user-authored)."
  (let* ((state (or (branch-review-org-finding-state finding) "TODO"))
         (title (or (branch-review-org-finding-title finding) ""))
         (summary-only (branch-review-org-finding-summary-only finding))
         (body (string-trim (or (branch-review-org-finding-body finding) "")))
         (heading (if summary-only
                      (format "*** %s %s :summary_only:" state title)
                    (format "*** %s %s" state title)))
         (props (branch-review-org--format-properties
                 (branch-review-org--finding-properties finding t)))
         (comment-line (unless summary-only
                         (branch-review-org--comment-on-line finding)))
         (body-lines (unless (string-empty-p body)
                       (list "" "#+begin_quote" body "#+end_quote")))
         (lines (append (list heading)
                        props
                        (when comment-line (list comment-line))
                        body-lines)))
    (concat (string-join lines "\n") "\n")))

(defun branch-review-org-capture-template-string (finding)
  "Return an `org-capture' template string prefilled from FINDING."
  (let* ((props (branch-review-org--format-properties
                 (branch-review-org--finding-properties finding nil)))
         (comment-line (branch-review-org--comment-on-line finding))
         (lines (append (list "*** TODO %^{Title}")
                        props
                        (when comment-line (list comment-line))
                        (list "" "#+begin_quote" "%?" "#+end_quote"))))
    (concat (string-join lines "\n") "\n")))

(defun branch-review-org-parse-commits (log-output)
  "Parse `git log --format=%H%x1f%h%x1f%s' LOG-OUTPUT into commit plists.
Each element is `(:sha FULL :short SHORT :subject SUBJECT)'."
  (delq nil
        (mapcar (lambda (line)
                  (let ((parts (split-string line "\x1f")))
                    (when (>= (length parts) 3)
                      (list :sha (nth 0 parts)
                            :short (nth 1 parts)
                            :subject (string-join (nthcdr 2 parts) "\x1f")))))
                (split-string (or log-output "") "\n" t))))

(defun branch-review-org-format-commit-heading (commit &optional repo)
  "Format COMMIT plist as a level-2 Org heading under `* Commits'.
When REPO is non-nil, wrap the label in an `orgit-rev' link."
  (let* ((sha (plist-get commit :sha))
         (short (or (plist-get commit :short) sha))
         (raw-subj (or (plist-get commit :subject) ""))
         (safe-subj (replace-regexp-in-string
                     "\\]" ")"
                     (replace-regexp-in-string "\\[" "(" raw-subj)))
         (label (string-trim (format "%s %s" short safe-subj))))
    (if (and repo sha)
        (format "** [[orgit-rev:%s::%s][%s]]" repo sha label)
      (format "** %s" label))))

(cl-defun branch-review-org-initial-template
    (&key title branch base head pr pr-link ticket-link commits repo
          (severities branch-review-org-severities))
  "Return initial contents for a `review.org' buffer.
TITLE defaults to \"Review\".  BRANCH, BASE, and HEAD are strings.
PR is an optional PR number (omitted for local branch reviews).
PR-LINK and TICKET-LINK are optional Org link strings.
COMMITS is an optional list of commit plists for `* Commits', linked
using REPO when provided.
SEVERITIES is the ordered list of level-2 headings under `* Findings'."
  (let* ((header (delq nil
                       (list (format "#+TITLE: %s" (or title "Review"))
                             (branch-review-org-todo-line)
                             (when branch (format "#+PROPERTY: BRANCH %s" branch))
                             (when base (format "#+PROPERTY: BASE %s" base))
                             (when head (format "#+PROPERTY: HEAD %s" head))
                             (when pr (format "#+PROPERTY: PR %s" pr)))))
         (links (when (or pr-link ticket-link)
                  (delq nil
                        (list ""
                              (when pr-link (format "- PR:     %s" pr-link))
                              (when ticket-link (format "- Ticket: %s" ticket-link))))))
         (commit-lines (mapcar (lambda (c)
                                 (branch-review-org-format-commit-heading c repo))
                               commits))
         (sev-lines (mapcar (lambda (s) (format "** %s" s)) severities))
         (summary (delq nil
                        (list ""
                              "* Review summary                                                     :draft:"
                              (when head (format "All links are pinned to commit %s." head)))))
         (lines (append header
                        links
                        (list "" "* Overview" "* Commits")
                        commit-lines
                        (list "* Tour" "* Findings")
                        sev-lines
                        summary)))
    (concat (string-join lines "\n") "\n")))

;;; Worktree & git helpers

(defun branch-review-org-worktree-root (&optional dir)
  "Return the git worktree top-level directory for DIR, or nil."
  (let ((default-directory (or dir default-directory)))
    (when-let* ((top (branch-review-git-string "rev-parse" "--show-toplevel")))
      (file-name-as-directory (expand-file-name top)))))

(defun branch-review-org-file (&optional dir)
  "Return the path to `review.org' for the worktree containing DIR, or nil."
  (when-let* ((root (branch-review-org-worktree-root dir)))
    (expand-file-name branch-review-org-file-name root)))

(defcustom branch-review-org-diagram-dir ".review"
  "Directory, relative to `review.org', holding rendered diagrams."
  :type 'string
  :group 'branch-review-org)

(defun branch-review-org--ensure-excluded (dir)
  "Ensure `review.org' and the diagram dir are in git's info/exclude for DIR."
  (let ((default-directory dir))
    (when-let* ((rel (branch-review-git-string "rev-parse" "--git-path" "info/exclude")))
      (let* ((exclude-file (expand-file-name rel dir))
             (existing (when (file-readable-p exclude-file)
                         (with-temp-buffer
                           (insert-file-contents exclude-file)
                           (split-string (buffer-string) "\n" t))))
             (missing (seq-remove
                       (lambda (name)
                         (or (member (concat "/" name) existing)
                             (member name existing)))
                       (list branch-review-org-file-name
                             (file-name-as-directory branch-review-org-diagram-dir)))))
        (when missing
          (make-directory (file-name-directory exclude-file) t)
          (with-temp-buffer
            (when (file-readable-p exclude-file)
              (insert-file-contents exclude-file)
              (goto-char (point-max))
              (unless (or (bobp) (eq (char-before) ?\n))
                (insert "\n")))
            (dolist (name missing)
              (insert "/" name "\n"))
            (write-region (point-min) (point-max) exclude-file nil 'silent)))))))

;;; Buffer-local mode & turn-based concurrency

(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")

(defvar-local branch-review-org--agent-turn-p nil
  "Non-nil while an agent is actively updating this `review.org' buffer.")

(defvar-local branch-review-org--saved-header-line nil
  "Previous `header-line-format' saved before entering an agent turn.")

(defvar-local branch-review-org--header-line-saved-p nil
  "Non-nil when `branch-review-org--saved-header-line' holds a saved value.")

(defvar-local branch-review-org--in-transition nil
  "Re-entrancy guard around programmatic `read-only-mode' changes.")

(defvar-local branch-review-org--subscriptions nil
  "Alist of (SHELL-BUFFER . SUBSCRIPTION-TOKEN) for active agent turns.")

(defvar-local branch-review-org--capture-queue nil
  "List of (SEVERITY . ENTRY-STRING) queued while `review.org' is locked.")

(defun branch-review-org--restore-header-line ()
  "Restore the buffer's prior `header-line-format' if we saved one."
  (when branch-review-org--header-line-saved-p
    (setq-local header-line-format branch-review-org--saved-header-line)
    (setq branch-review-org--saved-header-line nil
          branch-review-org--header-line-saved-p nil)))

(defun branch-review-org--unsubscribe-all ()
  "Cancel all `agent-shell' subscriptions owned by this buffer."
  (let ((subs branch-review-org--subscriptions))
    (setq branch-review-org--subscriptions nil)
    (when (fboundp 'agent-shell-unsubscribe)
      (pcase-dolist (`(,shell-buf . ,token) subs)
        (when (buffer-live-p shell-buf)
          (with-current-buffer shell-buf
            (ignore-errors
              (agent-shell-unsubscribe :subscription token))))))))

(defun branch-review-org--replace-insert-file-contents (file &optional _visit _beg _end _replace)
  "Insert FILE using `replace-region-contents' to preserve folds and point.
Intended for `revert-buffer-insert-file-contents-function'."
  (let ((src (generate-new-buffer " *branch-review-org-revert*")))
    (unwind-protect
        (progn
          (with-current-buffer src
            (insert-file-contents file))
          ;; Update modtime before editing so `prepare-to-modify-buffer'
          ;; does not trigger `ask-user-about-supersession-threat'.
          (set-visited-file-modtime)
          (save-restriction
            (widen)
            (replace-region-contents
             (point-min) (point-max)
             (lambda () src)
             branch-review-org-revert-timeout))
          (set-visited-file-modtime))
      (when (buffer-live-p src)
        (kill-buffer src)))))

(defun branch-review-org--delicate-revert ()
  "Revert the current buffer from disk preserving Org folds, cache, and point."
  (let* ((orig revert-buffer-insert-file-contents-function)
         (revert-buffer-insert-file-contents-function
          (lambda (file auto-save-p)
            (if auto-save-p
                (funcall orig file auto-save-p)
              (branch-review-org--replace-insert-file-contents file)))))
    (revert-buffer t t t)))

(defun branch-review-org--goto-severity-heading (severity)
  "Move point to the `** SEVERITY' heading under `* Findings'.
Create `* Findings' and the severity heading when missing."
  (widen)
  (goto-char (point-min))
  (if (re-search-forward "^\\* Findings\\b" nil t)
      (forward-line 0)
    (goto-char (point-max))
    (unless (bolp)
      (insert "\n"))
    (insert "* Findings\n")
    (forward-line -1))
  (let ((findings-end (save-excursion
                        (org-end-of-subtree t t)
                        (point)))
        (sev-re (format "^\\*\\* %s\\b" (regexp-quote severity))))
    (if (re-search-forward sev-re findings-end t)
        (forward-line 0)
      (goto-char findings-end)
      (unless (bolp)
        (insert "\n"))
      (insert (format "** %s\n" severity))
      (forward-line -1))))

(defun branch-review-org--goto-severity (severity)
  "Move point to the end of `** SEVERITY' under `* Findings', creating if needed."
  (branch-review-org--goto-severity-heading severity)
  (org-end-of-subtree t t)
  (unless (bolp)
    (insert "\n")))

(defun branch-review-org--insert-entry (severity entry-text)
  "Insert ENTRY-TEXT under `** SEVERITY' in the current `review.org' buffer."
  (save-excursion
    (branch-review-org--goto-severity severity)
    (insert entry-text)
    (unless (string-suffix-p "\n" entry-text)
      (insert "\n"))))

(defun branch-review-org--flush-capture-queue ()
  "Insert any queued findings into the current `review.org' buffer and save."
  (when branch-review-org--capture-queue
    (let ((queued (nreverse branch-review-org--capture-queue)))
      (setq branch-review-org--capture-queue nil)
      (pcase-dolist (`(,sev . ,text) queued)
        (branch-review-org--insert-entry sev text))
      (when (and buffer-file-name (not buffer-read-only))
        (basic-save-buffer))
      (message "Inserted %d queued review finding%s"
               (length queued)
               (if (= (length queued) 1) "" "s")))))

(defun branch-review-org--on-agent-event (org-buf event)
  "Handle `agent-shell' EVENT for ORG-BUF."
  (when (memq (alist-get :event event) '(turn-complete error clean-up))
    (when (buffer-live-p org-buf)
      (branch-review-org-end-agent-turn org-buf))))

(defun branch-review-org-begin-agent-turn (&optional shell-buffer)
  "Lock the current `review.org' buffer while an agent updates it.
Saves unsaved edits first, enables `read-only-mode', sets a
reminder in `header-line-format', and subscribes to SHELL-BUFFER
when provided and `agent-shell-subscribe-to' is available."
  (interactive)
  (unless branch-review-org-mode
    (branch-review-org-mode 1))
  (when (and buffer-file-name (buffer-modified-p))
    (basic-save-buffer))
  (unless branch-review-org--header-line-saved-p
    (setq branch-review-org--saved-header-line header-line-format
          branch-review-org--header-line-saved-p t))
  (setq branch-review-org--agent-turn-p t)
  (setq-local header-line-format
              (propertize " Agent updating review.org — C-x C-q to reclaim"
                          'face 'warning))
  (let ((branch-review-org--in-transition t))
    (read-only-mode 1))
  (when (and shell-buffer
             (buffer-live-p shell-buffer)
             (fboundp 'agent-shell-subscribe-to))
    (let ((org-buf (current-buffer)))
      (dolist (ev '(turn-complete error clean-up))
        (let ((tok (agent-shell-subscribe-to
                    :shell-buffer shell-buffer
                    :event ev
                    :on-event (lambda (event)
                                (branch-review-org--on-agent-event org-buf event)))))
          (push (cons shell-buffer tok) branch-review-org--subscriptions))))))

(defun branch-review-org-end-agent-turn (&optional buffer)
  "Exit the agent turn for BUFFER (default current), syncing from disk.
Flushes any findings captured while the buffer was locked."
  (interactive)
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (branch-review-org--unsubscribe-all)
        (setq branch-review-org--agent-turn-p nil)
        (branch-review-org--restore-header-line)
        (let ((branch-review-org--in-transition t))
          (when buffer-read-only
            (read-only-mode -1)))
        (let* ((exists-p (and buffer-file-name (file-exists-p buffer-file-name)))
               (disk-changed-p (and exists-p (not (verify-visited-file-modtime buf))))
               (action (branch-review-org-sync-action
                        (buffer-modified-p) disk-changed-p exists-p)))
          (pcase-exhaustive action
            ('sync (branch-review-org--delicate-revert))
            ('conflict
             (display-warning
              'branch-review-org
              (format "%s changed on disk and has unsaved edits; run `diff-buffer-with-file'"
                      (buffer-name buf))
              :warning))
            ('noop nil))
          (unless (eq action 'conflict)
            (branch-review-org--flush-capture-queue)
            (branch-review-org--maybe-render-diagrams)))))))

(defun branch-review-org--on-read-only-change ()
  "Detect user reclaiming `review.org' early via `C-x C-q'."
  (when (and branch-review-org--agent-turn-p
             (not branch-review-org--in-transition)
             (not buffer-read-only))
    (branch-review-org-end-agent-turn (current-buffer))))

(defun branch-review-org--cleanup ()
  "Release subscriptions and header-line state for this buffer.
Indirect clones (e.g. `org-capture' buffers) inherit a copy of the
subscription list; never unsubscribe on behalf of the base buffer."
  (unless (buffer-base-buffer)
    (branch-review-org--unsubscribe-all))
  (setq branch-review-org--agent-turn-p nil
        branch-review-org--capture-queue nil)
  (branch-review-org--restore-header-line))

(declare-function branch-review-org-send "branch-review-agent")
(autoload 'branch-review-org-dispatch "branch-review-agent"
  "Dispatch review actions for the current `review.org' buffer." t)

(defun branch-review-org--ctrl-c-ctrl-c ()
  "Delegate `C-c C-c' fallback to `branch-review-org-send'."
  (when (and branch-review-org-mode
             (require 'branch-review-agent nil t))
    (branch-review-org-send)))

;;; Diagrams (agent-written PlantUML/dot blocks, rendered by Emacs)

(defcustom branch-review-org-render-diagrams t
  "When non-nil, render diagram source blocks in `review.org' automatically.
Rendering happens when the mode is enabled and after each agent turn."
  :type 'boolean
  :group 'branch-review-org)

(defcustom branch-review-org-diagram-commands
  '(("plantuml" "plantuml" "-tsvg" "-pipe")
    ("dot" "dot" "-Tsvg"))
  "Alist of (LANG PROGRAM . ARGS) rendering block source on stdin to stdout.
Only languages listed here are ever executed."
  :type '(alist :key-type string :value-type (repeat string))
  :group 'branch-review-org)

(defun branch-review-org-diagram-stale-p (source out-file src-file)
  "Return non-nil when OUT-FILE must be re-rendered from SOURCE.
SRC-FILE holds the source OUT-FILE was last rendered from."
  (not (and (file-exists-p out-file)
            (file-readable-p src-file)
            (string= source
                     (with-temp-buffer
                       (insert-file-contents src-file)
                       (buffer-string))))))

(defun branch-review-org--diagram-blocks ()
  "Return renderable diagram blocks in the current buffer.
Each element is a plist (:lang :source :file) where :file is absolute."
  (let ((dir (file-name-directory (or buffer-file-name default-directory)))
        (langs (mapcar #'car branch-review-org-diagram-commands))
        blocks)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((case-fold-search t))
          (while (re-search-forward "^[ \t]*#\\+begin_src[ \t]+\\([^ \t\n]+\\)" nil t)
            (let ((lang (match-string-no-properties 1)))
              (when (member lang langs)
                (let* ((info (org-babel-get-src-block-info 'no-eval))
                       (file (cdr (assq :file (nth 2 info)))))
                  (when (and info file)
                    (push (list :lang lang
                                :source (nth 1 info)
                                :file (expand-file-name file dir))
                          blocks)))))))))
    (nreverse blocks)))

(defun branch-review-org--refresh-images (buf)
  "Redisplay inline images in BUF if it is live."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (save-restriction
        (widen)
        (if (fboundp 'org-link-preview-region)
            (org-link-preview-region nil t (point-min) (point-max))
          (with-no-warnings (org-display-inline-images nil t)))))))

(defun branch-review-org--render-block (block buf)
  "Asynchronously render diagram BLOCK, then refresh images in BUF."
  (let* ((lang (plist-get block :lang))
         (source (plist-get block :source))
         (out (plist-get block :file))
         (src-file (concat out ".src"))
         (cmd (cdr (assoc lang branch-review-org-diagram-commands))))
    (if (not (executable-find (car cmd)))
        (message "branch-review: `%s' not found; cannot render %s"
                 (car cmd) (file-name-nondirectory out))
      (make-directory (file-name-directory out) t)
      (let* ((stdout (generate-new-buffer " *branch-review-diagram*"))
             (proc (make-process
                    :name "branch-review-diagram"
                    :buffer stdout
                    :command cmd
                    :coding 'utf-8
                    :connection-type 'pipe
                    :stderr (get-buffer-create " *branch-review-diagram-err*")
                    :sentinel
                    (lambda (p _event)
                      (when (memq (process-status p) '(exit signal))
                        (unwind-protect
                            (if (and (eq (process-status p) 'exit)
                                     (zerop (process-exit-status p)))
                                (progn
                                  (with-current-buffer stdout
                                    (let ((coding-system-for-write 'utf-8))
                                      (write-region nil nil out nil 'silent)))
                                  (with-temp-file src-file
                                    (insert source))
                                  (branch-review-org--refresh-images buf))
                              (message "branch-review: rendering %s failed; see %s"
                                       (file-name-nondirectory out)
                                       " *branch-review-diagram-err*"))
                          (kill-buffer stdout)))))))
        (process-send-string proc source)
        (process-send-eof proc)
        proc))))

(defun branch-review-org-render-diagrams (&optional force)
  "Render stale diagram blocks in this `review.org' and show them inline.
With FORCE (prefix arg), re-render every block."
  (interactive "P")
  (let ((buf (current-buffer))
        (procs nil))
    (dolist (block (branch-review-org--diagram-blocks))
      (let ((out (plist-get block :file)))
        (when (or force
                  (branch-review-org-diagram-stale-p
                   (plist-get block :source) out (concat out ".src")))
          (when-let* ((p (branch-review-org--render-block block buf)))
            (push p procs)))))
    (unless procs
      (branch-review-org--refresh-images buf))
    procs))

(defun branch-review-org--maybe-render-diagrams ()
  "Render diagrams when enabled and this is a file-visiting base buffer."
  (when (and branch-review-org-render-diagrams
             buffer-file-name
             (not (buffer-base-buffer)))
    (condition-case err
        (branch-review-org-render-diagrams)
      (error (message "branch-review: diagram render error: %s"
                      (error-message-string err))))))

(declare-function branch-review-agent-header-hint "branch-review-agent")

(defcustom branch-review-org-header-hint t
  "When non-nil, show a context-sensitive action hint in the header line."
  :type 'boolean
  :group 'branch-review-org)

(defvar-local branch-review-org--pre-mode-header-line nil
  "`header-line-format' before `branch-review-org-mode' was enabled.")

(defun branch-review-org--header-line ()
  "Return the `branch-review-org-mode' header-line string."
  (if (require 'branch-review-agent nil t)
      (condition-case err
          (branch-review-agent-header-hint)
        (error (format " review.org hint error: %s" (error-message-string err))))
    " C-x v c capture finding from code"))

(declare-function branch-review-agent-mode-line "branch-review-agent")

(defun branch-review-org--mode-line ()
  "Return the `branch-review-org-mode' mode-line string."
  (when (require 'branch-review-agent nil t)
    (condition-case nil
        (branch-review-agent-mode-line)
      (error nil))))

(defconst branch-review-org--mode-line-entry
  '(branch-review-org-mode (:eval (branch-review-org--mode-line)))
  "`mode-line-misc-info' entry showing review state.")

(defconst branch-review-org--header-line-format
  '(:eval (branch-review-org--header-line))
  "`header-line-format' installed by `branch-review-org-mode'.")

(defun branch-review-org-review-buffer-p ()
  "Return non-nil when the current buffer is a branch-review `review.org'.
The file must be named `branch-review-org-file-name' and either carry
a `#+PROPERTY: BRANCH|BASE|HEAD' keyword or sit at a git worktree root."
  (and buffer-file-name
       (not (buffer-base-buffer))
       (string= (file-name-nondirectory buffer-file-name)
                branch-review-org-file-name)
       (or (save-excursion
             (save-restriction
               (widen)
               (goto-char (point-min))
               (let ((case-fold-search t))
                 (re-search-forward
                  "^#\\+PROPERTY:[ \t]+\\(BRANCH\\|BASE\\|HEAD\\)\\b" nil t))))
           (equal (branch-review-org-worktree-root
                   (file-name-directory buffer-file-name))
                  (file-name-as-directory
                   (expand-file-name (file-name-directory buffer-file-name)))))))

;;;###autoload
(defun branch-review-org-maybe-enable ()
  "Enable `branch-review-org-mode' when visiting a branch-review `review.org'.
Intended for `org-mode-hook'.  See `branch-review-org-review-buffer-p'."
  (when (and (not (bound-and-true-p branch-review-org-mode))
             (branch-review-org-review-buffer-p))
    (branch-review-org-mode 1)))

(defvar-keymap branch-review-org-mode-map
  :doc "Keymap for `branch-review-org-mode'."
  "C-c C-x r" #'branch-review-org-dispatch)

;;;###autoload
(define-minor-mode branch-review-org-mode
  "Minor mode for `review.org' buffers with turn-based agent locking."
  :lighter " ReviewOrg"
  :keymap branch-review-org-mode-map
  :group 'branch-review-org
  (if branch-review-org-mode
      (progn
        (when (bound-and-true-p auto-revert-mode)
          (auto-revert-mode -1))
        (setq-local next-error-function #'branch-review-org-next-error)
        (add-hook 'read-only-mode-hook #'branch-review-org--on-read-only-change nil t)
        (add-hook 'kill-buffer-hook #'branch-review-org--cleanup nil t)
        (add-hook 'org-ctrl-c-ctrl-c-final-hook #'branch-review-org--ctrl-c-ctrl-c nil t)
        (add-to-list 'mode-line-misc-info branch-review-org--mode-line-entry)
        (unless branch-review-org--agent-turn-p
          (branch-review-org--maybe-render-diagrams))
        (when (and branch-review-org-header-hint
                   (not branch-review-org--agent-turn-p))
          ;; Re-enabling an active mode reruns this body; never save our
          ;; own hint as the "previous" header line.
          (unless (equal header-line-format branch-review-org--header-line-format)
            (setq branch-review-org--pre-mode-header-line header-line-format))
          (setq-local header-line-format branch-review-org--header-line-format)))
    (remove-hook 'read-only-mode-hook #'branch-review-org--on-read-only-change t)
    (remove-hook 'kill-buffer-hook #'branch-review-org--cleanup t)
    (remove-hook 'org-ctrl-c-ctrl-c-final-hook #'branch-review-org--ctrl-c-ctrl-c t)
    (branch-review-org--cleanup)
    (when (equal header-line-format branch-review-org--header-line-format)
      (setq-local header-line-format branch-review-org--pre-mode-header-line))))

;;; Opening & scaffolding

(defun branch-review-org--buffer-keyword-property (name)
  "Return the value of `#+PROPERTY: NAME VALUE' in the current buffer, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (when (re-search-forward
             (format "^#\\+PROPERTY:[ \t]+%s[ \t]+\\(.+\\)$" (regexp-quote name))
             nil t)
        (string-trim (match-string-no-properties 1))))))

(defun branch-review-org--branch-pr-number (branch)
  "Return the PR number configured for BRANCH in git config, or nil."
  (when branch
    (branch-review-git-string "config" "--get"
                              (format "branch.%s.pullRequest" branch))))

(defun branch-review-org--branch-commits (base)
  "Return commit plists from BASE..HEAD in oldest-first order, or nil."
  (when base
    (when-let* ((out (branch-review-git-string
                      "log" "--reverse" "--format=%H%x1f%h%x1f%s"
                      (concat base "..HEAD"))))
      (branch-review-org-parse-commits out))))

;;;###autoload
(defun branch-review-org-open (&optional dir)
  "Open or create `review.org' for the git worktree at DIR.
Signals a `user-error' if an existing `review.org' was created
for a different branch."
  (interactive)
  (let* ((root (or (branch-review-org-worktree-root dir)
                   (user-error "Not inside a git worktree")))
         (file (expand-file-name branch-review-org-file-name root))
         (default-directory root)
         (branch (branch-review-git-string "symbolic-ref" "--short" "-q" "HEAD")))
    (branch-review-org--ensure-excluded root)
    (unless (file-exists-p file)
      (let* ((base (branch-review-base-rev))
             (head (branch-review-git-string "rev-parse" "--short" "HEAD"))
             (pr (branch-review-org--branch-pr-number branch))
             (commits (branch-review-org--branch-commits base))
             (repo (abbreviate-file-name root))
             (title (cond
                     (pr (format "Review: PR #%s" pr))
                     (branch (format "Review: %s" branch))
                     (t "Review"))))
        (with-temp-file file
          (insert (branch-review-org-initial-template
                   :title title
                   :branch branch
                   :base base
                   :head head
                   :pr pr
                   :commits commits
                   :repo repo)))))
    (let ((buf (find-file-noselect file)))
      (with-current-buffer buf
        (pcase-exhaustive (branch-review-org-check-branch
                           (branch-review-org--buffer-keyword-property "BRANCH")
                           branch)
          (`(ok . ,_) nil)
          (`(err . ,msg) (user-error "%s" msg)))
        (unless branch-review-org-mode
          (branch-review-org-mode 1)))
      (when (called-interactively-p 'any)
        (pop-to-buffer buf))
      buf)))

;;; Context extraction (source buffer & Magit diff)

(declare-function magit-current-section "magit-section")
(declare-function magit-file-at-point "magit-git")
(declare-function magit-diff-hunk-line "magit-diff")

(defun branch-review-org--magit-context ()
  "Extract a `branch-review-org-finding' from point in a Magit diff buffer."
  (when (and (derived-mode-p 'magit-diff-mode 'magit-revision-mode)
             (fboundp 'magit-current-section)
             (fboundp 'magit-file-at-point)
             (fboundp 'magit-diff-hunk-line))
    (let* ((file (magit-file-at-point))
           (section (magit-current-section))
           (hunk-p (and section (eq (eieio-oref section 'type) 'hunk)))
           (bol-char (char-after (line-beginning-position)))
           (side (if (eq bol-char ?-) "LEFT" "RIGHT"))
           (line (when hunk-p
                   (magit-diff-hunk-line section (string= side "LEFT"))))
           (raw-line (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position)))
           (anchor (string-trim
                    (if (and hunk-p (memq bol-char '(?+ ?- ?\s)))
                        (substring raw-line 1)
                      raw-line)))
           (head (branch-review-git-string "rev-parse" "--short" "HEAD")))
      (when file
        (branch-review-org-finding-create
         :file file
         :line line
         :side side
         :commit head
         :anchor (unless (string-empty-p anchor) anchor))))))

(defun branch-review-org-context-at-point ()
  "Build a `branch-review-org-finding' from point or region in the current buffer.
Supports regular file-visiting buffers and Magit diff/revision buffers."
  (or (branch-review-org--magit-context)
      (let* ((root (branch-review-org-worktree-root))
             (file (when (and root buffer-file-name)
                     (file-relative-name (expand-file-name buffer-file-name) root)))
             (start-pos (if (use-region-p) (region-beginning) (point)))
             (end-pos (if (use-region-p) (region-end) (point)))
             (line (when file (line-number-at-pos start-pos)))
             (end-line (when (and file (use-region-p))
                         (save-excursion
                           (goto-char end-pos)
                           (when (and (bolp) (> end-pos start-pos))
                             (forward-char -1))
                           (line-number-at-pos))))
             (anchor (save-excursion
                       (goto-char start-pos)
                       (string-trim
                        (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position)))))
             (head (when root
                     (branch-review-git-string "rev-parse" "--short" "HEAD"))))
        (branch-review-org-finding-create
         :file file
         :line line
         :end-line (unless (eql line end-line) end-line)
         :side "RIGHT"
         :commit head
         :anchor (unless (string-empty-p anchor) anchor)))))

;;; Native `org-capture' integration

(defvar branch-review-org--capture-state nil
  "Transient plist holding context for an in-flight `org-capture'.")

(defun branch-review-org--capture-target ()
  "Navigate `org-capture' to the target severity heading in `review.org'.
When `review.org' is locked by an active agent turn, target a
temporary staging buffer so the finalized entry is queued instead."
  (let* ((root (plist-get branch-review-org--capture-state :root))
         (severity (plist-get branch-review-org--capture-state :severity))
         (org-buf (branch-review-org-open root)))
    (if (with-current-buffer org-buf branch-review-org--agent-turn-p)
        (let ((stage (generate-new-buffer " *branch-review-capture-stage*")))
          (setq branch-review-org--capture-state
                (plist-put branch-review-org--capture-state :stage-buffer stage))
          (setq branch-review-org--capture-state
                (plist-put branch-review-org--capture-state :org-buffer org-buf))
          (set-buffer stage)
          (org-mode)
          (insert "* Staging\n")
          (goto-char (point-min)))
      ;; `org-capture' only files the entry as a child when the target
      ;; function leaves point on a heading; otherwise it appends a
      ;; top-level entry at the end of the file.
      (set-buffer org-buf)
      (branch-review-org--goto-severity-heading severity))))

(defun branch-review-org--capture-after-finalize ()
  "Queue or flush a staged capture if it was created during an agent turn."
  (when-let* ((stage (plist-get branch-review-org--capture-state :stage-buffer)))
    (let ((org-buf (plist-get branch-review-org--capture-state :org-buffer))
          (severity (plist-get branch-review-org--capture-state :severity))
          (aborted (bound-and-true-p org-note-abort)))
      (unwind-protect
          (when (and (not aborted)
                     (buffer-live-p stage)
                     (buffer-live-p org-buf))
            (let ((entry (with-current-buffer stage
                           (goto-char (point-min))
                           (when (re-search-forward "^\\*\\*+ " nil t)
                             (buffer-substring-no-properties
                              (line-beginning-position) (point-max))))))
              (when (and entry (not (string-empty-p (string-trim entry))))
                (let ((normalized (replace-regexp-in-string
                                   "\\`\\*+ " "*** " entry)))
                  (with-current-buffer org-buf
                    (if branch-review-org--agent-turn-p
                        (progn
                          (push (cons severity normalized)
                                branch-review-org--capture-queue)
                          (message "Finding queued — will insert when agent turn finishes"))
                      (branch-review-org--insert-entry severity normalized)
                      (when (and buffer-file-name (not buffer-read-only))
                        (basic-save-buffer))))))))
        (when (buffer-live-p stage)
          (kill-buffer stage))
        (setq branch-review-org--capture-state nil)))))

;;;###autoload
(defun branch-review-org-capture (&optional severity)
  "Capture a review finding at point into `review.org' via `org-capture'.
Prompts for SEVERITY unless provided.  Works from file buffers and
Magit diff buffers.  If `review.org' is currently locked by an
agent turn, the finalized entry is queued and inserted once the
agent finishes."
  (interactive)
  (let* ((root (or (branch-review-org-worktree-root)
                   (user-error "Not inside a git worktree")))
         (finding (branch-review-org-context-at-point))
         (sev (or severity
                  (completing-read "Severity: " branch-review-org-severities
                                   nil t nil nil "Medium")))
         (template (branch-review-org-capture-template-string finding)))
    (setq branch-review-org--capture-state
          (list :root root :severity sev))
    (let ((org-capture-templates
           `(("r" "Review finding" entry
              (function branch-review-org--capture-target)
              ,template
              :after-finalize branch-review-org--capture-after-finalize
              :empty-lines-before 0
              :empty-lines-after 1))))
      (org-capture nil "r"))))

;;; Navigation (`next-error' + finding commands)

(defun branch-review-org--entry-drawer-prop (prop)
  "Return drawer property PROP at point, ignoring Org special properties.
Reads directly from `org-get-property-block' because \"FILE\" is in
`org-special-properties' and would otherwise return `buffer-file-name'."
  (save-excursion
    (when-let* ((range (org-get-property-block)))
      (goto-char (car range))
      (let ((case-fold-search t))
        (when (re-search-forward
               (format "^[ \t]*:%s:[ \t]+\\(.*?\\)[ \t]*$" (regexp-quote prop))
               (cdr range) t)
          (match-string-no-properties 1))))))

(defun branch-review-org--finding-location-at-point ()
  "Return (FILE . LINE) from the Org heading at point, or nil."
  (when-let* ((file (branch-review-org--entry-drawer-prop "FILE")))
    (let ((line-str (branch-review-org--entry-drawer-prop "LINE")))
      (cons file (if line-str (string-to-number line-str) 1)))))

(defun branch-review-org--collect-finding-markers ()
  "Return a list of markers for headings under `* Findings' with `:FILE:'."
  (save-excursion
    (widen)
    (goto-char (point-min))
    (when (re-search-forward "^\\* Findings\\b" nil t)
      (let ((limit (save-excursion (org-end-of-subtree t t) (point)))
            (markers nil))
        (while (re-search-forward "^\\*\\*\\* " limit t)
          (when (branch-review-org--entry-drawer-prop "FILE")
            (push (copy-marker (line-beginning-position)) markers)))
        (nreverse markers)))))

(defun branch-review-org-visit-finding ()
  "Open the source file and line referenced by the finding at point."
  (interactive)
  (let* ((loc (or (branch-review-org--finding-location-at-point)
                  (user-error "No :FILE: property on heading at point")))
         (root (or (branch-review-org-worktree-root) default-directory))
         (path (expand-file-name (car loc) root))
         (line (cdr loc)))
    (unless (file-exists-p path)
      (user-error "File does not exist: %s" path))
    (let ((buf (find-file-noselect path)))
      (pop-to-buffer buf)
      (goto-char (point-min))
      (forward-line (max 0 (1- line)))
      (recenter))))

(defun branch-review-org-next-error (arg &optional reset)
  "Move to the next anchored finding in `review.org' and visit its code.
Implements `next-error-function' for `branch-review-org-mode'.
ARG is the relative offset; RESET non-nil starts from the first finding."
  (let ((markers (branch-review-org--collect-finding-markers)))
    (unless markers
      (user-error "No anchored findings in %s" (buffer-name)))
    (let* ((cur (point))
           (idx (if reset
                    0
                  (let ((pos (or (cl-position-if (lambda (m) (> (marker-position m) cur))
                                                 markers)
                                 (length markers))))
                    (if (>= arg 0)
                        (+ pos (1- arg))
                      (let ((prev (cl-position-if (lambda (m) (< (marker-position m) cur))
                                                  markers :from-end t)))
                        (if prev (+ prev (1+ arg)) -1)))))))
      (when (or (< idx 0) (>= idx (length markers)))
        (mapc (lambda (m) (set-marker m nil)) markers)
        (user-error "Moved past %s finding" (if (< idx 0) "first" "last")))
      (let ((target (marker-position (nth idx markers))))
        (mapc (lambda (m) (set-marker m nil)) markers)
        (goto-char target)
        (org-fold-show-entry)
        (branch-review-org-visit-finding)))))

;;;###autoload
(defun branch-review-org-next-finding (&optional n)
  "Jump to the Nth next anchored finding in the worktree's `review.org'."
  (interactive "p")
  (let ((buf (branch-review-org-open)))
    (with-current-buffer buf
      (setq next-error-last-buffer buf)
      (branch-review-org-next-error (or n 1)))))

;;;###autoload
(defun branch-review-org-prev-finding (&optional n)
  "Jump to the Nth previous anchored finding in the worktree's `review.org'."
  (interactive "p")
  (branch-review-org-next-finding (- (or n 1))))

(provide 'branch-review-org)
;;; branch-review-org.el ends here
