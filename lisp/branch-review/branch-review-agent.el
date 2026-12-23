;;; branch-review-agent.el --- Agent-shell dispatch for review.org  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (transient "0.4.0"))
;; Keywords: vc, tools, outlines

;;; Commentary:

;; Three-layer bridge between `review.org' and `agent-shell':
;;
;; 1. Pure core: finding parser, state counter, DWIM send classifier,
;;    shell selection planner, prompt builders, and dispatch header.
;; 2. Shared effectful commands: `branch-review-org-send-finding',
;;    `branch-review-org-send-pass', `branch-review-org-post-to-agent',
;;    and `branch-review-org-set-shell'.
;; 3. Two thin frontends with 100% shared logic:
;;    - `branch-review-org-send' (DWIM, wired into buffer-local
;;      `org-ctrl-c-ctrl-c-final-hook' with `y-or-n-p' confirmation)
;;    - `branch-review-org-dispatch' (declarative `transient' menu).

;;; Code:

(require 'branch-review-org)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'transient)

(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-project-buffers "agent-shell")
(declare-function branch-review-github-post-review "branch-review-github")
(declare-function branch-review-reanchor-buffer "branch-review-reanchor")

;;; Pure core

(defun branch-review-agent--parse-heading-line (line)
  "Parse a level-3 heading LINE into a plist (:state :title :summary-only)."
  (let* ((rest (string-trim (replace-regexp-in-string "\\`\\*\\*\\*[ \t]+" "" line)))
         (summary-only (string-match-p ":summary_only:" rest))
         (without-tags (string-trim
                        (replace-regexp-in-string "[ \t]+:[[:alnum:]_@#%:]+:\\'" "" rest)))
         (parts (split-string without-tags "[ \t]+" t))
         (first (car parts))
         (has-state (member first branch-review-org-todo-keywords)))
    (list :state (when has-state first)
          :title (if has-state
                     (string-join (cdr parts) " ")
                   without-tags)
          :summary-only (if summary-only t nil))))

(defun branch-review-agent--parse-properties (block)
  "Parse a `:PROPERTIES: ... :END:' drawer in BLOCK into an alist."
  (when (string-match ":PROPERTIES:\n\\(\\(?:.\\|\n\\)*?\\)\n:END:" block)
    (let ((inner (match-string 1 block)))
      (delq nil
            (mapcar (lambda (line)
                      (when (string-match "\\`:\\([^:\n]+\\):[ \t]*\\(.*\\)\\'" line)
                        (cons (upcase (string-trim (match-string 1 line)))
                              (string-trim (match-string 2 line)))))
                    (split-string inner "\n" t))))))

(defun branch-review-agent--extract-body (block)
  "Extract the human-readable body from a finding BLOCK, stripping properties."
  (let* ((lines (cdr (split-string block "\n")))
         (without-drawer
          (let ((in-drawer nil))
            (seq-filter
             (lambda (line)
               (cond
                ((string-match-p "\\`[ \t]*:PROPERTIES:[ \t]*\\'" line)
                 (setq in-drawer t) nil)
                ((and in-drawer (string-match-p "\\`[ \t]*:END:[ \t]*\\'" line))
                 (setq in-drawer nil) nil)
                (in-drawer nil)
                (t t)))
             lines))))
    (string-trim (string-join without-drawer "\n"))))

(defun branch-review-agent--parse-finding-block (block severity pos)
  "Parse a single level-3 finding BLOCK under SEVERITY at POS."
  (let* ((first-nl (string-match "\n" block))
         (head-line (if first-nl (substring block 0 first-nl) block))
         (head (branch-review-agent--parse-heading-line head-line))
         (props (branch-review-agent--parse-properties block))
         (line-str (cdr (assoc "LINE" props))))
    (branch-review-org-finding-create
     :title (plist-get head :title)
     :state (plist-get head :state)
     :severity severity
     :by (cdr (assoc "BY" props))
     :file (cdr (assoc "FILE" props))
     :line (when (and line-str (string-match-p "\\`[0-9]+\\'" line-str))
             (string-to-number line-str))
     :side (cdr (assoc "SIDE" props))
     :commit (cdr (assoc "COMMIT" props))
     :anchor (cdr (assoc "ANCHOR" props))
     :body (branch-review-agent--extract-body block)
     :summary-only (plist-get head :summary-only)
     :pos pos)))

(defun branch-review-agent-collect-findings (text)
  "Parse all level-3 findings under `* Findings' in Org string TEXT.
Returns a list of `branch-review-org-finding' structs in document order."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (when (re-search-forward "^\\* Findings\\b" nil t)
      (let* ((findings-start (line-end-position))
             (findings-end (save-excursion
                             (forward-line 1)
                             (if (re-search-forward "^\\* " nil t)
                                 (line-beginning-position)
                               (point-max))))
             (severity nil))
        (goto-char findings-start)
        (cl-loop
         while (re-search-forward "^\\(\\*\\*\\*?\\) \\(.*\\)$" findings-end t)
         for stars = (match-string-no-properties 1)
         for heading = (string-trim (match-string-no-properties 2))
         for start = (line-beginning-position)
         if (string= stars "**")
         do (setq severity heading)
         else collect
         (let ((end (save-excursion
                      (forward-line 1)
                      (if (re-search-forward "^\\*\\{1,3\\} " findings-end t)
                          (line-beginning-position)
                        findings-end))))
           (branch-review-agent--parse-finding-block
            (buffer-substring-no-properties start end)
            severity
            start)))))))

(defun branch-review-agent--parse-commit-block (block pos)
  "Parse a level-2 commit heading BLOCK at POS into a plist."
  (let* ((first-nl (string-match "\n" block))
         (head-line (if first-nl (substring block 0 first-nl) block))
         (rest (string-trim (replace-regexp-in-string "\\`\\*\\*[ \t]+" "" head-line)))
         (state (when (string-match
                       (concat "\\`" (regexp-opt branch-review-org-todo-keywords t) "[ \t]+")
                       rest)
                  (prog1 (match-string 1 rest)
                    (setq rest (substring rest (match-end 0))))))
         (sha nil)
         (short nil)
         (subject rest))
    (cond
     ((string-match "\\`\\[\\[orgit-rev:[^]]+::\\([0-9a-fA-F]+\\)\\]\\[\\([^]]+\\)\\]\\]" rest)
      (setq sha (match-string 1 rest))
      (let ((label (string-trim (match-string 2 rest))))
        (if (string-match "\\`\\([0-9a-fA-F]\\{7,\\}\\)[ \t]+\\(.*\\)\\'" label)
            (setq short (match-string 1 label)
                  subject (match-string 2 label))
          (setq short (substring sha 0 (min 7 (length sha)))
                subject label))))
     ((string-match "\\`\\([0-9a-fA-F]\\{7,\\}\\)[ \t]+\\(.*\\)\\'" rest)
      (setq sha (match-string 1 rest)
            short sha
            subject (match-string 2 rest))))
    (list :sha sha
          :short short
          :subject subject
          :state state
          :body (branch-review-agent--extract-body block)
          :pos pos)))

(defun branch-review-agent-collect-commits (text)
  "Parse all level-2 commit headings under `* Commits' in Org string TEXT.
Returns a list of plists (:sha :short :subject :state :body :pos)."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (when (re-search-forward "^\\* Commits\\b" nil t)
      (let* ((commits-start (line-end-position))
             (commits-end (save-excursion
                            (forward-line 1)
                            (if (re-search-forward "^\\* " nil t)
                                (line-beginning-position)
                              (point-max)))))
        (goto-char commits-start)
        (cl-loop
         while (re-search-forward "^\\*\\* " commits-end t)
         for start = (line-beginning-position)
         collect
         (let ((end (save-excursion
                      (forward-line 1)
                      (if (re-search-forward "^\\*\\{1,2\\} " commits-end t)
                          (line-beginning-position)
                        commits-end))))
           (branch-review-agent--parse-commit-block
            (buffer-substring-no-properties start end)
            start)))))))

(defun branch-review-agent-counts (findings)
  "Tally FINDINGS by state and count new user findings (TODO with nil `by').
Returns an alist with keys `todo', `discuss', `accepted', `posted',
`rejected', and `new-user'."
  (let ((init '((todo . 0) (discuss . 0) (accepted . 0)
                (posted . 0) (rejected . 0) (new-user . 0))))
    (seq-reduce
     (lambda (acc f)
       (let* ((state (branch-review-org-finding-state f))
              (by (branch-review-org-finding-by f))
              (key (pcase state
                     ("TODO" 'todo)
                     ("DISCUSS" 'discuss)
                     ("ACCEPTED" 'accepted)
                     ("POSTED" 'posted)
                     ("REJECTED" 'rejected)
                     (_ nil)))
              (new-user-p (and (null by) (member state '("TODO" nil)))))
         (mapcar (lambda (pair)
                   (let ((k (car pair))
                         (v (cdr pair)))
                     (cond
                      ((eq k key) (cons k (1+ v)))
                      ((and (eq k 'new-user) new-user-p) (cons k (1+ v)))
                      (t pair))))
                 acc)))
     findings
     init)))

(cl-defun branch-review-agent-classify-send
    (&key section finding commit pr-p prefix-p counts)
  "Classify the DWIM send action from cursor context.
SECTION is one of `finding', `findings', `commit', `commits', `summary',
or `other'.
FINDING is a `branch-review-org-finding' when SECTION is `finding'.
COMMIT is a commit plist when SECTION is `commit'.
PR-P is non-nil when `review.org' targets a GitHub PR.
PREFIX-P is non-nil when invoked with a prefix argument.
COUNTS is the alist returned by `branch-review-agent-counts'.

Returns a tagged sum value:
  (discuss-finding . FINDING)
  (discuss-commit . COMMIT)
  (apply-finding . FINDING)
  (prompt-discuss-todo . FINDING)
  (second-pass . COUNTS)
  (send-accepted-github . COUNTS)
  (send-accepted-agent . COUNTS)
  (noop . REASON)"
  (let ((accepted (or (alist-get 'accepted counts) 0))
        (discuss (or (alist-get 'discuss counts) 0))
        (new-user (or (alist-get 'new-user counts) 0)))
    (cond
     ((or prefix-p (eq section 'summary))
      (if (= accepted 0)
          (cons 'noop "No ACCEPTED findings to send")
        (cons (if pr-p 'send-accepted-github 'send-accepted-agent) counts)))
     ((eq section 'commit)
      (if (null commit)
          (cons 'noop "No commit at point")
        (let ((state (plist-get commit :state)))
          (if (member state branch-review-org-done-states)
              (cons 'noop (format "Commit is already %s" state))
            (cons 'discuss-commit commit)))))
     ((eq section 'finding)
      (if (null finding)
          (cons 'noop "No finding at point")
        (let ((state (branch-review-org-finding-state finding))
              (by (branch-review-org-finding-by finding)))
          (cond
           ((string= state "ACCEPTED")
            (cons 'apply-finding finding))
           ((member state branch-review-org-done-states)
            (cons 'noop (format "Finding is already %s" state)))
           ((or (string= state "DISCUSS") (null by))
            (cons 'discuss-finding finding))
           (t
            (cons 'prompt-discuss-todo finding))))))
     (t
      (if (= (+ discuss new-user) 0)
          (cons 'noop "No DISCUSS items or new user findings for a second pass")
        (cons 'second-pass counts))))))

(defun branch-review-agent-shell-plan (bound-live project-shells all-shells)
  "Decide how to pick an `agent-shell' buffer.
BOUND-LIVE is the currently linked live buffer, or nil.
PROJECT-SHELLS are live project shells.  ALL-SHELLS are all live shells.
Returns `(use . BUF)', `(choose . BUFS)', or `(none . REASON)'."
  (cond
   (bound-live
    (cons 'use bound-live))
   ((= (length project-shells) 1)
    (cons 'use (car project-shells)))
   ((> (length project-shells) 1)
    (cons 'choose project-shells))
   (all-shells
    (cons 'choose all-shells))
   (t
    (cons 'none "No live agent-shell buffer found"))))

(defun branch-review-agent-second-pass-findings (findings)
  "Return the subset of FINDINGS needing a second pass.
Includes `DISCUSS' findings and user-authored `TODO' findings
\(headings without `:BY: agent')."
  (seq-filter (lambda (f)
                (let ((state (branch-review-org-finding-state f)))
                  (or (string= state "DISCUSS")
                      (and (string= state "TODO")
                           (not (equal (branch-review-org-finding-by f) "agent"))))))
              findings))

(defun branch-review-agent--format-location (entry)
  "Format `FILE:LINE' or `FILE' for ENTRY, or \"(summary-only)\"."
  (let ((file (branch-review-org-finding-file entry))
        (line (branch-review-org-finding-line entry)))
    (cond
     ((and file line) (format "%s:%d" file line))
     (file file)
     (t "(summary-only)"))))

(defun branch-review-agent--format-entries-list (entries)
  "Format ENTRIES as a compact bullet list for agent prompts."
  (mapconcat
   (lambda (e)
     (format "- [%s] %s (%s)\n  %s"
             (or (branch-review-org-finding-state e) "TODO")
             (branch-review-org-finding-title e)
             (branch-review-agent--format-location e)
             (replace-regexp-in-string
              "\n" "\n  "
              (branch-review-org-finding-body e))))
   entries
   "\n\n"))

(defun branch-review-agent-build-prompt (action review-path)
  "Build the prompt string for ACTION targeting REVIEW-PATH.
ACTION is a tagged cons:
  (discuss-finding . ENTRY)
  (discuss-commit . COMMIT)
  (apply-finding . ENTRY)
  (second-pass . ENTRIES)
  (send-accepted-agent . ENTRIES)."
  (pcase-exhaustive action
    (`(discuss-finding . ,entry)
     (format
      (concat "Respond to this finding in %s by appending a `****' sub-heading with `:BY: agent'.\n"
              "Do not edit my heading or TODO state. Reply in chat with 1 line only.\n\n"
              "Finding: %s (%s)\n"
              "Location: %s\n\n"
              "%s")
      review-path
      (branch-review-org-finding-title entry)
      (or (branch-review-org-finding-state entry) "TODO")
      (branch-review-agent--format-location entry)
      (branch-review-org-finding-body entry)))
    (`(discuss-commit . ,commit)
     (let ((sha (or (plist-get commit :sha) (plist-get commit :short) ""))
           (subj (or (plist-get commit :subject) ""))
           (body (or (plist-get commit :body) "")))
       (format
        (concat "Review commit %s (%s) and respond in %s under its `**' heading "
                "by appending a `***' sub-heading with `:BY: agent'.\n"
                "Inspect `git show %s'. Do not edit my heading or TODO state. "
                "Reply in chat with 1 line only.\n\n"
                "%s")
        sha subj review-path sha
        (if (string-empty-p body)
            "(No user notes yet — give a concise commit-level assessment.)"
          body))))
    (`(apply-finding . ,entry)
     (format
      (concat "Implement the fix for this ACCEPTED finding from %s:\n\n"
              "Finding: %s\n"
              "Location: %s\n\n"
              "%s")
      review-path
      (branch-review-org-finding-title entry)
      (branch-review-agent--format-location entry)
      (branch-review-org-finding-body entry)))
    (`(second-pass . ,entries)
     (if entries
         (format
          (concat "Second review pass for %s.\n"
                  "Append a `****' sub-heading with `:BY: agent' under each finding below.\n"
                  "Do not re-read unrelated sections, edit user headings, or change TODO states.\n"
                  "Reply in chat with a 1-line summary only.\n\n"
                  "%s")
          review-path
          (branch-review-agent--format-entries-list entries))
       (format
        (concat "Second review pass for %s.\n"
                "Reply to every `DISCUSS' and user-authored finding with a `****' `:BY: agent' sub-heading.\n"
                "Do not edit user headings or change TODO states. Reply in chat with a 1-line summary only.")
        review-path)))
    (`(send-accepted-agent . ,entries)
     (format
      (concat "Implement fixes for these ACCEPTED findings from %s:\n\n"
              "%s")
      review-path
      (branch-review-agent--format-entries-list entries)))))

(defun branch-review-agent-dispatch-header (counts shell-name pr-number)
  "Format the status header line for `branch-review-org-dispatch'.
COUNTS is from `branch-review-agent-counts'.
SHELL-NAME and PR-NUMBER may be nil."
  (format "Review (%s) | TODO: %d  DISCUSS: %d  ACCEPTED: %d | Agent: %s"
          (if pr-number (format "PR #%s" pr-number) "local branch")
          (or (alist-get 'todo counts) 0)
          (or (alist-get 'discuss counts) 0)
          (or (alist-get 'accepted counts) 0)
          (or shell-name "<unbound>")))

;;; Effectful edge: shell binding & submission

(defvar-local branch-review-org--shell-buffer nil
  "Buffer-local `agent-shell' buffer linked to this `review.org'.")

(defun branch-review-agent--live-project-shells ()
  "Return live `agent-shell' buffers for the current project.
Filters out nil entries (guards against advice returning `(nil)')."
  (when (fboundp 'agent-shell-project-buffers)
    (seq-filter #'buffer-live-p (agent-shell-project-buffers))))

(defun branch-review-agent--live-all-shells ()
  "Return all live `agent-shell' buffers."
  (when (fboundp 'agent-shell-buffers)
    (seq-filter #'buffer-live-p (agent-shell-buffers))))

(defun branch-review-agent--prompt-shell (buffers)
  "Prompt the user to choose one buffer from BUFFERS via `completing-read'."
  (let* ((names (mapcar #'buffer-name buffers))
         (choice (completing-read "Agent shell for review: " names nil t nil nil (car names))))
    (get-buffer choice)))

(defun branch-review-agent-resolve-shell ()
  "Return the live `agent-shell' buffer for this `review.org', binding if needed."
  (let ((bound (when (and branch-review-org--shell-buffer
                          (buffer-live-p branch-review-org--shell-buffer))
                 branch-review-org--shell-buffer)))
    (unless bound
      (setq branch-review-org--shell-buffer nil))
    (pcase-exhaustive (branch-review-agent-shell-plan
                       bound
                       (branch-review-agent--live-project-shells)
                       (branch-review-agent--live-all-shells))
      (`(use . ,buf)
       (setq branch-review-org--shell-buffer buf)
       buf)
      (`(choose . ,bufs)
       (let ((picked (branch-review-agent--prompt-shell bufs)))
         (setq branch-review-org--shell-buffer picked)
         picked))
      (`(none . ,reason)
       (user-error "%s" reason)))))

;;;###autoload
(defun branch-review-org-set-shell ()
  "Link the current `review.org' buffer to a specific `agent-shell' buffer."
  (interactive)
  (let ((bufs (or (branch-review-agent--live-project-shells)
                  (branch-review-agent--live-all-shells))))
    (unless bufs
      (user-error "No live agent-shell buffers found"))
    (let ((picked (branch-review-agent--prompt-shell bufs)))
      (setq branch-review-org--shell-buffer picked)
      (message "Linked %s to %s" (buffer-name) (buffer-name picked))
      picked)))

(defun branch-review-agent--submit (prompt shell-buf)
  "Save `review.org', begin an agent turn on SHELL-BUF, and submit PROMPT."
  (unless (fboundp 'agent-shell-insert)
    (user-error "Package `agent-shell' is not loaded"))
  (branch-review-org-begin-agent-turn shell-buf)
  (agent-shell-insert :text prompt
                      :submit t
                      :no-focus t
                      :shell-buffer shell-buf))

;;; Buffer inspection helpers

(defun branch-review-agent--finding-at-point (findings)
  "Return the entry in FINDINGS containing point, or nil."
  (let ((pt (point)))
    (seq-reduce
     (lambda (best f)
       (if (and (branch-review-org-finding-pos f)
                (<= (branch-review-org-finding-pos f) pt))
           f
         best))
     findings
     nil)))

(defun branch-review-agent--commit-at-point (commits)
  "Return the commit plist in COMMITS containing point, or nil."
  (let ((pt (point)))
    (seq-reduce
     (lambda (best c)
       (let ((pos (plist-get c :pos)))
         (if (and pos (<= pos pt)) c best)))
     commits
     nil)))

(defun branch-review-agent--section-at-point ()
  "Classify the top-level section containing point.
Returns one of `finding', `findings', `commit', `commits', `summary',
or `other'."
  (save-excursion
    (let ((pt (point)))
      (goto-char (point-min))
      (let* ((commits-beg (when (re-search-forward "^\\* Commits\\b" nil t)
                            (line-beginning-position)))
             (commits-end (when commits-beg
                            (forward-line 1)
                            (when (re-search-forward "^\\* " nil t)
                              (line-beginning-position))))
             (findings-beg (progn
                             (goto-char (point-min))
                             (when (re-search-forward "^\\* Findings\\b" nil t)
                               (line-beginning-position))))
             (summary-beg (progn
                            (goto-char (point-min))
                            (when (re-search-forward "^\\* Review summary\\b" nil t)
                              (line-beginning-position)))))
        (cond
         ((and summary-beg (>= pt summary-beg)) 'summary)
         ((and findings-beg (>= pt findings-beg))
          (goto-char pt)
          (if (save-excursion
                (end-of-line)
                (and (re-search-backward "^\\*\\{1,3\\} " findings-beg t)
                     (looking-at-p "^\\*\\*\\* ")))
              'finding
            'findings))
         ((and commits-beg (>= pt commits-beg)
               (or (null commits-end) (< pt commits-end)))
          (goto-char pt)
          (if (save-excursion
                (end-of-line)
                (and (re-search-backward "^\\*\\{1,2\\} " commits-beg t)
                     (looking-at-p "^\\*\\* ")))
              'commit
            'commits))
         (t 'other))))))

(defun branch-review-agent--set-finding-state (pos new-state)
  "Update the TODO keyword of the level-3 finding at POS to NEW-STATE."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (when (looking-at (concat "^\\(\\*\\*\\* \\)"
                              (regexp-opt branch-review-org-todo-keywords t)
                              "\\b"))
      (replace-match (concat "\\1" new-state) t))))

;;; Shared effectful commands

;;;###autoload
(defun branch-review-org-send-finding ()
  "Send the finding at point to the linked `agent-shell' for a reply."
  (interactive)
  (save-restriction
    (widen)
    (let* ((findings (branch-review-agent-collect-findings (buffer-string)))
           (entry (or (branch-review-agent--finding-at-point findings)
                      (user-error "Point is not inside a level-3 finding")))
           (shell (branch-review-agent-resolve-shell))
           (prompt (branch-review-agent-build-prompt
                    (cons 'discuss-finding entry)
                    (or buffer-file-name (buffer-name)))))
      (branch-review-agent--submit prompt shell))))

;;;###autoload
(defun branch-review-org-send-pass ()
  "Ask the linked `agent-shell' to reply to `DISCUSS' and new user findings."
  (interactive)
  (save-restriction
    (widen)
    (let* ((findings (branch-review-agent-collect-findings (buffer-string)))
           (entries (branch-review-agent-second-pass-findings findings)))
      (unless entries
        (user-error "No DISCUSS or new user findings for second pass"))
      (let* ((shell (branch-review-agent-resolve-shell))
             (prompt (branch-review-agent-build-prompt
                      (cons 'second-pass entries)
                      (or buffer-file-name (buffer-name)))))
        (branch-review-agent--submit prompt shell)))))

;;;###autoload
(defun branch-review-org-post-to-agent ()
  "Send all `ACCEPTED' findings to the linked `agent-shell' and mark `POSTED'."
  (interactive)
  (save-restriction
    (widen)
    (let* ((findings (branch-review-agent-collect-findings (buffer-string)))
           (accepted (seq-filter (lambda (f)
                                   (string= (branch-review-org-finding-state f) "ACCEPTED"))
                                 findings)))
      (unless accepted
        (user-error "No ACCEPTED findings in %s" (buffer-name)))
      (let* ((shell (branch-review-agent-resolve-shell))
             (prompt (branch-review-agent-build-prompt
                      (cons 'send-accepted-agent accepted)
                      (or buffer-file-name (buffer-name)))))
        ;; Update states from bottom to top so positions stay valid.
        (dolist (entry (reverse accepted))
          (when (branch-review-org-finding-pos entry)
            (branch-review-agent--set-finding-state
             (branch-review-org-finding-pos entry) "POSTED")))
        (branch-review-agent--submit prompt shell)))))

;;; Thin Frontend 1: DWIM `branch-review-org-send'

(defun branch-review-agent--intent-at-point (&optional prefix)
  "Return (INTENT . COUNTS) for `branch-review-org-send' at point.
INTENT is from `branch-review-agent-classify-send'; PREFIX is the
raw prefix argument."
  (save-restriction
    (widen)
    (let* ((text (buffer-string))
           (findings (branch-review-agent-collect-findings text))
           (counts (branch-review-agent-counts findings))
           (section (branch-review-agent--section-at-point))
           (entry (when (eq section 'finding)
                    (branch-review-agent--finding-at-point findings)))
           (commit (when (eq section 'commit)
                     (branch-review-agent--commit-at-point
                      (branch-review-agent-collect-commits text))))
           (pr-p (not (null (branch-review-org--buffer-keyword-property "PR")))))
      (cons (branch-review-agent-classify-send
             :section section
             :finding entry
             :commit commit
             :pr-p pr-p
             :prefix-p (not (null prefix))
             :counts counts)
            counts))))

;;;###autoload
(defun branch-review-org-send (&optional prefix)
  "DWIM send command for `review.org'.
Also suitable for `org-ctrl-c-ctrl-c-final-hook'.
With PREFIX, send all `ACCEPTED' findings."
  (interactive "P")
  (when (bound-and-true-p branch-review-org-mode)
    (save-restriction
      (widen)
      (let ((intent (car (branch-review-agent--intent-at-point prefix))))
	(pcase-exhaustive intent
          (`(noop . ,reason)
           (message "%s" reason)
           t)
          (`(discuss-commit . ,c)
           (let ((shell (branch-review-agent-resolve-shell)))
             (when (y-or-n-p (format "Discuss commit %s (%s) in %s? "
                                     (or (plist-get c :short) (plist-get c :sha))
                                     (plist-get c :subject)
                                     (buffer-name shell)))
               (branch-review-agent--submit
		(branch-review-agent-build-prompt
		 (cons 'discuss-commit c)
		 (or buffer-file-name (buffer-name)))
		shell)))
           t)
          (`(discuss-finding . ,f)
           (let ((shell (branch-review-agent-resolve-shell)))
             (when (y-or-n-p (format "Send finding %S to %s for reply? "
                                     (branch-review-org-finding-title f)
                                     (buffer-name shell)))
               (branch-review-agent--submit
		(branch-review-agent-build-prompt
		 (cons 'discuss-finding f)
		 (or buffer-file-name (buffer-name)))
		shell)))
           t)
          (`(prompt-discuss-todo . ,f)
           (let ((shell (branch-review-agent-resolve-shell)))
             (when (y-or-n-p (format "Mark %S as DISCUSS and send to %s? "
                                     (branch-review-org-finding-title f)
                                     (buffer-name shell)))
               (when (branch-review-org-finding-pos f)
		 (branch-review-agent--set-finding-state
                  (branch-review-org-finding-pos f) "DISCUSS"))
               (branch-review-agent--submit
		(branch-review-agent-build-prompt
		 (cons 'discuss-finding f)
		 (or buffer-file-name (buffer-name)))
		shell)))
           t)
          (`(apply-finding . ,f)
           (let ((shell (branch-review-agent-resolve-shell)))
             (when (y-or-n-p (format "Ask %s to implement %S and mark POSTED? "
                                     (buffer-name shell)
                                     (branch-review-org-finding-title f)))
               (when (branch-review-org-finding-pos f)
		 (branch-review-agent--set-finding-state
                  (branch-review-org-finding-pos f) "POSTED"))
               (branch-review-agent--submit
		(branch-review-agent-build-prompt
		 (cons 'apply-finding f)
		 (or buffer-file-name (buffer-name)))
		shell)))
           t)
          (`(second-pass . ,c)
           (let ((shell (branch-review-agent-resolve-shell)))
             (when (y-or-n-p (format "Run second pass (%d DISCUSS, %d new user) in %s? "
                                     (alist-get 'discuss c)
                                     (alist-get 'new-user c)
                                     (buffer-name shell)))
               (branch-review-org-send-pass)))
           t)
          (`(send-accepted-agent . ,c)
           (let ((shell (branch-review-agent-resolve-shell)))
             (when (y-or-n-p (format "Send %d ACCEPTED finding(s) to %s to implement? "
                                     (alist-get 'accepted c)
                                     (buffer-name shell)))
               (branch-review-org-post-to-agent)))
           t)
          (`(send-accepted-github . ,c)
           (when (y-or-n-p (format "Create pending GitHub review with %d ACCEPTED finding(s)? "
                                   (alist-get 'accepted c)))
             (require 'branch-review-github)
             (branch-review-github-post-review))
           t))))))

;;; Thin Frontend 3: header-line hint

(defun branch-review-agent-intent-hint (intent)
  "Describe what `C-c C-c' does for INTENT, a `classify-send' result."
  (pcase-exhaustive intent
    (`(discuss-finding . ,_) "ask agent to reply to this finding")
    (`(prompt-discuss-todo . ,_) "mark DISCUSS and ask agent to reply")
    (`(apply-finding . ,_) "ask agent to implement this fix (marks POSTED)")
    (`(discuss-commit . ,_) "discuss this commit with agent")
    (`(second-pass . ,c)
     (format "second pass (%d DISCUSS, %d new)"
             (or (alist-get 'discuss c) 0) (or (alist-get 'new-user c) 0)))
    (`(send-accepted-github . ,c)
     (format "post %d ACCEPTED as pending GitHub review"
             (or (alist-get 'accepted c) 0)))
    (`(send-accepted-agent . ,c)
     (format "send %d ACCEPTED to agent to fix"
             (or (alist-get 'accepted c) 0)))
    (`(noop . ,reason) (concat "nothing (" reason ")"))))

(defun branch-review-agent-format-header-hint (intent)
  "Format the `review.org' header line describing INTENT."
  (concat
   " " (propertize "C-c C-c" 'face 'help-key-binding) " "
   (if (eq (car intent) 'noop)
       (propertize (branch-review-agent-intent-hint intent) 'face 'shadow)
     (branch-review-agent-intent-hint intent))
   "  │  " (propertize "C-c C-x r" 'face 'help-key-binding) " menu"))

(defun branch-review-agent-format-mode-line (counts pr-number shell-status)
  "Format the review state for the mode line.
COUNTS is from `branch-review-agent-counts'; PR-NUMBER may be nil.
SHELL-STATUS is from `branch-review-agent-shell-status'."
  (let ((n (lambda (k) (or (alist-get k counts) 0))))
    (concat
     (propertize (if pr-number (format "PR#%s" pr-number) "Review")
                 'face 'bold)
     " "
     (propertize (format "T%d" (funcall n 'todo)) 'face 'org-todo
                 'help-echo "TODO findings")
     " "
     (propertize (format "D%d" (funcall n 'discuss)) 'face 'warning
                 'help-echo "DISCUSS findings")
     " "
     (propertize (format "A%d" (funcall n 'accepted)) 'face 'success
                 'help-echo "ACCEPTED findings")
     " "
     (pcase-exhaustive shell-status
       (`(linked . ,name)
        (propertize "●" 'face 'success 'help-echo (concat "Agent: " name)))
       (`(auto . ,name)
        (propertize "◐" 'face 'success
                    'help-echo (concat "Agent: will link " name " on send")))
       (`(choose . ,n)
        (propertize "◐" 'face 'warning
                    'help-echo (format "Agent: will ask (%d shells)" n)))
       (`(none . ,_)
        (propertize "○" 'face 'shadow 'help-echo "No live agent-shell")))
     " ")))

(defun branch-review-agent-shell-status (plan bound-live)
  "Summarize shell PLAN for display.
PLAN is from `branch-review-agent-shell-plan'; BOUND-LIVE is the
linked live shell or nil.  Returns (linked . NAME), (auto . NAME),
\(choose . COUNT) or (none . nil)."
  (pcase-exhaustive plan
    (`(use . ,buf)
     (cons (if (eq buf bound-live) 'linked 'auto) (buffer-name buf)))
    (`(choose . ,bufs) (cons 'choose (length bufs)))
    (`(none . ,_) (cons 'none nil))))

(defvar-local branch-review-agent--header-cache nil
  "Cons of (KEY . STRING) memoizing `branch-review-agent-header-hint'.")

(defvar-local branch-review-agent--mode-line-cache nil
  "Cons of (KEY . STRING) memoizing `branch-review-agent-mode-line'.")

(defun branch-review-agent--linked-shell ()
  "Return the live linked `agent-shell' buffer, or nil."
  (and branch-review-org--shell-buffer
       (buffer-live-p branch-review-org--shell-buffer)
       branch-review-org--shell-buffer))

(defun branch-review-agent-header-hint ()
  "Return the context-sensitive header-line hint for this `review.org'.
Memoized on buffer modification tick and heading at point, so it is
cheap to call from `header-line-format'."
  (let ((key (list (buffer-chars-modified-tick)
                   (save-excursion
                     (if (ignore-errors (org-back-to-heading t) t)
                         (point)
                       0)))))
    (if (equal key (car branch-review-agent--header-cache))
        (cdr branch-review-agent--header-cache)
      (let ((str (branch-review-agent-format-header-hint
                  (car (branch-review-agent--intent-at-point)))))
        (setq branch-review-agent--header-cache (cons key str))
        str))))

(defun branch-review-agent-mode-line ()
  "Return the review state string for the mode line.
Memoized on buffer modification tick and the live shell candidates."
  (let* ((bound (branch-review-agent--linked-shell))
         (project (branch-review-agent--live-project-shells))
         (all (unless (or bound project)
                (branch-review-agent--live-all-shells)))
         (key (list (buffer-chars-modified-tick) bound project all)))
    (if (equal key (car branch-review-agent--mode-line-cache))
        (cdr branch-review-agent--mode-line-cache)
      (let ((str (branch-review-agent-format-mode-line
                  (save-restriction
                    (widen)
                    (branch-review-agent-counts
                     (branch-review-agent-collect-findings (buffer-string))))
                  (branch-review-org--buffer-keyword-property "PR")
                  (branch-review-agent-shell-status
                   (branch-review-agent-shell-plan bound project all)
                   bound))))
        (setq branch-review-agent--mode-line-cache (cons key str))
        str))))

;;; Thin Frontend 2: Declarative `transient' menu

(defun branch-review-agent--transient-description ()
  "Compute the live header string for `branch-review-org-dispatch'."
  (let* ((findings (branch-review-agent-collect-findings (buffer-string)))
         (counts (branch-review-agent-counts findings))
         (shell-name (when (and branch-review-org--shell-buffer
                                (buffer-live-p branch-review-org--shell-buffer))
                       (buffer-name branch-review-org--shell-buffer)))
         (pr-num (branch-review-org--buffer-keyword-property "PR")))
    (branch-review-agent-dispatch-header counts shell-name pr-num)))

;;;###autoload (autoload 'branch-review-org-dispatch "branch-review-agent" nil t)
(transient-define-prefix branch-review-org-dispatch ()
  "Dispatch review actions for the current `review.org' buffer."
  [:description branch-review-agent--transient-description
   ["Agent"
    ("d" "Discuss finding at point" branch-review-org-send-finding)
    ("p" "Second pass (DISCUSS + new user)" branch-review-org-send-pass)
    ("a" "Send ACCEPTED fixes to agent" branch-review-org-post-to-agent)
    ("s" "Switch linked agent-shell" branch-review-org-set-shell)]
   ["Review"
    ("g" "Post pending GitHub review" branch-review-github-post-review)
    ("r" "Re-anchor findings to HEAD" branch-review-reanchor-buffer)
    ("v" "Render diagrams (C-u: all)" branch-review-org-render-diagrams)
    ("n" "Next finding" branch-review-org-next-finding)
    ("P" "Previous finding" branch-review-org-prev-finding)]])

(provide 'branch-review-agent)
;;; branch-review-agent.el ends here
