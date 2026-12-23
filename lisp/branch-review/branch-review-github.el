;;; branch-review-github.el --- Post review.org findings as pending GitHub reviews  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools

;;; Commentary:

;; Validates `ACCEPTED' findings from `review.org' against `gh pr diff'
;; and posts them as a single PENDING GitHub pull-request review
;; (omitting `event' in the API payload) so you can inspect and submit
;; from GitHub or Forge.
;;
;; Checks for an existing pending review by the current user first
;; (GitHub rejects creating a second pending review with HTTP 422).

;;; Code:

(require 'branch-review-agent)
(require 'branch-review-org)
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

;;; Pure core

(defun branch-review-github-parse-diff-right-lines (diff-text)
  "Parse unified DIFF-TEXT into an alist of `(FILE . LINES)'.
LINES is a list of 1-based RIGHT-side line numbers present in hunks
of FILE (valid targets for GitHub inline PR comments)."
  (let ((state
         (seq-reduce
          (lambda (st line)
            (let ((file (plist-get st :file))
                  (rline (plist-get st :rline))
                  (acc (plist-get st :acc)))
              (cond
               ((string-prefix-p "+++ b/" line)
                (list :file (substring line 6) :rline nil :acc acc))
               ((string-prefix-p "+++ /dev/null" line)
                (list :file nil :rline nil :acc acc))
               ((and file (string-match "\\`@@ -[0-9,]+ \\+\\([0-9]+\\)\\(?:,[0-9]+\\)? @@" line))
                (list :file file
                      :rline (string-to-number (match-string 1 line))
                      :acc acc))
               ((and file rline (or (string-prefix-p "+" line)
                                    (string-prefix-p " " line)))
                (let* ((existing (cdr (assoc file acc)))
                       (updated (cons (cons file (cons rline existing))
                                      (assoc-delete-all file (copy-alist acc)))))
                  (list :file file :rline (1+ rline) :acc updated)))
               (t st))))
          (split-string diff-text "\n")
          (list :file nil :rline nil :acc nil))))
    (mapcar (lambda (pair) (cons (car pair) (reverse (cdr pair))))
            (plist-get state :acc))))

(defun branch-review-github-line-commentable-p (diff-map file line)
  "Return non-nil when FILE at 1-based LINE is commentable in DIFF-MAP."
  (and file line
       (not (null (memq line (cdr (assoc file diff-map)))))))

(defun branch-review-github-extract-quote (body)
  "Return text inside `#+begin_quote ... #+end_quote' in BODY, or trimmed BODY."
  (if (string-match "#\\+begin_quote\n\\(\\(?:.\\|\n\\)*?\\)\n#\\+end_quote" body)
      (string-trim (match-string 1 body))
    (string-trim body)))

(defun branch-review-github--format-body-item (entry &optional note)
  "Format ENTRY as a markdown bullet for the review body, with optional NOTE."
  (let ((sev (or (branch-review-org-finding-severity entry) "General"))
        (title (branch-review-org-finding-title entry))
        (loc (branch-review-agent--format-location entry))
        (quote (branch-review-github-extract-quote
                (branch-review-org-finding-body entry))))
    (format "- **[%s] %s** (%s%s)\n\n  %s"
            sev
            title
            loc
            (if note (concat " — " note) "")
            (replace-regexp-in-string "\n" "\n  " quote))))

(cl-defun branch-review-github-build-review (findings diff-map &key head summary-text)
  "Build a GitHub pending-review payload from ACCEPTED entries in FINDINGS.
DIFF-MAP is from `branch-review-github-parse-diff-right-lines'.
HEAD is the commit SHA to pin.  SUMMARY-TEXT is optional top-level text.

Returns a plist with keys `:inline', `:demoted', `:summary-only',
`:body', and `:payload'."
  (let* ((accepted (seq-filter (lambda (f)
                                 (string= (branch-review-org-finding-state f) "ACCEPTED"))
                               findings))
         (classified
          (mapcar
           (lambda (f)
             (cond
              ((branch-review-org-finding-summary-only f)
               (cons 'summary-only f))
              ((and (not (string= (or (branch-review-org-finding-side f) "RIGHT") "LEFT"))
                    (branch-review-github-line-commentable-p
                     diff-map
                     (branch-review-org-finding-file f)
                     (branch-review-org-finding-line f)))
               (cons 'inline f))
              (t
               (cons 'demoted f))))
           accepted))
         (inline-entries (mapcar #'cdr (seq-filter (lambda (x) (eq (car x) 'inline)) classified)))
         (demoted (mapcar #'cdr (seq-filter (lambda (x) (eq (car x) 'demoted)) classified)))
         (summary-only (mapcar #'cdr (seq-filter (lambda (x) (eq (car x) 'summary-only)) classified)))
         (inline-comments
          (mapcar (lambda (f)
                    `((path . ,(branch-review-org-finding-file f))
                      (line . ,(branch-review-org-finding-line f))
                      (side . "RIGHT")
                      (body . ,(branch-review-github-extract-quote
                                (branch-review-org-finding-body f)))))
                  inline-entries))
         (body-sections
          (delq nil
                (list
                 (when (and summary-text (not (string-empty-p (string-trim summary-text))))
                   (string-trim summary-text))
                 (when summary-only
                   (concat "### Summary findings\n\n"
                           (mapconcat #'branch-review-github--format-body-item
                                      summary-only "\n\n")))
                 (when demoted
                   (concat "### Additional findings (not directly commentable in diff)\n\n"
                           (mapconcat (lambda (e)
                                        (branch-review-github--format-body-item
                                         e "anchor outside PR diff"))
                                      demoted "\n\n")))
                 (when head
                   (format "_All links pinned to commit `%s`._" head)))))
         (body (string-join body-sections "\n\n"))
         ;; Omit `event' so GitHub creates a PENDING review.
         (payload (delq nil
                        (list
                         (when head (cons 'commit_id head))
                         (cons 'body body)
                         (when inline-comments
                           (cons 'comments (vconcat inline-comments)))))))
    (list :inline inline-comments
          :demoted demoted
          :summary-only summary-only
          :body body
          :payload payload)))

(defun branch-review-github-existing-pending-review (reviews current-login)
  "Return the review ID of CURRENT-LOGIN's PENDING review in REVIEWS, or nil."
  (when-let* ((match (seq-find
                      (lambda (rev)
                        (and (equal (alist-get 'state rev) "PENDING")
                             (equal (alist-get 'login (alist-get 'user rev))
                                    current-login)))
                      reviews)))
    (alist-get 'id match)))

;;; Effectful edge (`gh' CLI)

(defun branch-review-github--gh-call (args &optional stdin-string)
  "Run `gh' with argument list ARGS and optional STDIN-STRING.
Returns `(ok . OUTPUT)' or `(err . MESSAGE)'."
  (let ((err-file (make-temp-file "brg-gh-err-")))
    (unwind-protect
        (with-temp-buffer
          (when stdin-string
            (insert stdin-string))
          (let ((status (apply #'call-process-region
                               (point-min) (point-max)
                               "gh" t (list (current-buffer) err-file) nil
                               args)))
            (if (and (integerp status) (= status 0))
                (cons 'ok (buffer-string))
              (let ((err (with-temp-buffer
                           (insert-file-contents err-file)
                           (string-trim (buffer-string)))))
                (cons 'err (if (string-empty-p err)
                               (format "gh exited with %s" status)
                             err))))))
      (when (file-exists-p err-file)
        (delete-file err-file)))))

(defun branch-review-github--gh-or-error (args &optional stdin-string)
  "Run `gh' with ARGS and optional STDIN-STRING; return stdout or `user-error'."
  (pcase-exhaustive (branch-review-github--gh-call args stdin-string)
    (`(ok . ,out) out)
    (`(err . ,msg) (user-error "gh failed: %s" msg))))

(defun branch-review-github--json-parse (str)
  "Parse JSON string STR using alists and lists."
  (json-parse-string str :object-type 'alist :array-type 'list))

(defun branch-review-github--review-summary-text ()
  "Extract the body of `* Review summary' from the current `review.org' buffer."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (when (re-search-forward "^\\* Review summary\\b.*$" nil t)
        (let ((start (min (1+ (point)) (point-max)))
              (end (if (re-search-forward "^\\* " nil t)
                       (line-beginning-position)
                     (point-max))))
          (string-trim (buffer-substring-no-properties start end)))))))

;;;###autoload
(defun branch-review-github-post-review ()
  "Create a PENDING GitHub review from `ACCEPTED' findings in `review.org'.
Validates every inline anchor against `gh pr diff' and checks for
an existing pending review before posting."
  (interactive)
  (let* ((pr (or (branch-review-org--buffer-keyword-property "PR")
                 (user-error "No #+PROPERTY: PR set in %s" (buffer-name))))
         (findings (branch-review-agent-collect-findings (buffer-string)))
         (accepted (seq-filter (lambda (f)
                                 (string= (branch-review-org-finding-state f) "ACCEPTED"))
                               findings)))
    (unless accepted
      (user-error "No ACCEPTED findings to post"))
    (let* ((repo (string-trim
                  (branch-review-github--gh-or-error
                   '("repo" "view" "--json" "nameWithOwner" "-q" ".nameWithOwner"))))
           (head (string-trim
                  (branch-review-github--gh-or-error
                   (list "pr" "view" pr "--json" "headRefOid" "-q" ".headRefOid"))))
           (diff-text (branch-review-github--gh-or-error (list "pr" "diff" pr)))
           (diff-map (branch-review-github-parse-diff-right-lines diff-text))
           (built (branch-review-github-build-review
                   findings diff-map
                   :head head
                   :summary-text (branch-review-github--review-summary-text)))
           (login (string-trim
                   (branch-review-github--gh-or-error '("api" "user" "--jq" ".login"))))
           (reviews-json (branch-review-github--gh-or-error
                          (list "api" (format "repos/%s/pulls/%s/reviews" repo pr))))
           (existing-id (branch-review-github-existing-pending-review
                         (branch-review-github--json-parse reviews-json)
                         login)))
      (when existing-id
        (if (y-or-n-p (format "Pending review #%s already exists on PR #%s; delete and recreate? "
                              existing-id pr))
            (branch-review-github--gh-or-error
             (list "api" "-X" "DELETE"
                   (format "repos/%s/pulls/%s/reviews/%s" repo pr existing-id)))
          (user-error "Aborted: existing pending review #%s kept" existing-id)))
      (when (y-or-n-p (format "Create PENDING review on %s#%s (%d inline, %d demoted, %d summary-only)? "
                              repo pr
                              (length (plist-get built :inline))
                              (length (plist-get built :demoted))
                              (length (plist-get built :summary-only))))
        (let ((json-body (json-encode (plist-get built :payload))))
          (branch-review-github--gh-or-error
           (list "api" "-X" "POST"
                 (format "repos/%s/pulls/%s/reviews" repo pr)
                 "--input" "-")
           json-body)
          (dolist (entry (reverse accepted))
            (when (branch-review-org-finding-pos entry)
              (branch-review-agent--set-finding-state
               (branch-review-org-finding-pos entry) "POSTED")))
          (when (and buffer-file-name (not buffer-read-only))
            (basic-save-buffer))
          (message "Created PENDING review on %s#%s with %d finding(s)"
                   repo pr (length accepted)))))))

(provide 'branch-review-github)
;;; branch-review-github.el ends here
