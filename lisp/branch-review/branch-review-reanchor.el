;;; branch-review-reanchor.el --- Re-anchor review.org findings after pushes  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools

;;; Commentary:

;; Re-anchors `:LINE:', `:COMMIT:', and `file:' links in `review.org'
;; when new commits move lines around, using each finding's `:ANCHOR:'
;; snippet.  Updates `#+PROPERTY: HEAD' and the pinned commit footer.

;;; Code:

(require 'branch-review-agent)
(require 'branch-review-git)
(require 'branch-review-org)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;; Pure core

(defun branch-review-reanchor-locate (file-text anchor old-line)
  "Find ANCHOR in FILE-TEXT relative to 1-based OLD-LINE.
Returns a sum type:
  (unchanged . OLD-LINE)
  (moved . NEW-LINE)
  (ambiguous . LINES)
  (missing . nil)"
  (let* ((needle (string-trim anchor))
         (lines (split-string file-text "\n"))
         (matches (delq nil
                        (seq-map-indexed
                         (lambda (text idx)
                           (when (string-search needle text)
                             (1+ idx)))
                         lines))))
    (cond
     ((null matches)
      (cons 'missing nil))
     ((and old-line (memq old-line matches))
      (cons 'unchanged old-line))
     ((= (length matches) 1)
      (cons 'moved (car matches)))
     ((null old-line)
      (cons 'ambiguous matches))
     (t
      (let* ((scored (mapcar (lambda (n) (cons (abs (- n old-line)) n)) matches))
             (best-dist (apply #'min (mapcar #'car scored)))
             (closest (mapcar #'cdr
                              (seq-filter (lambda (p) (= (car p) best-dist)) scored))))
        (if (= (length closest) 1)
            (cons 'moved (car closest))
          (cons 'ambiguous closest)))))))

(defun branch-review-reanchor--rewrite-block (block file old-line new-line new-head)
  "Rewrite `:LINE:', `:COMMIT:', and `file:' links inside finding BLOCK."
  (let* ((step1 (if (and old-line new-line)
                    (replace-regexp-in-string
                     "^\\(:LINE:[ \t]+\\)[0-9]+"
                     (format "\\1%d" new-line)
                     block)
                  block))
         (step2 (if new-head
                    (replace-regexp-in-string
                     "^\\(:COMMIT:[ \t]+\\)[^ \t\n]+"
                     (format "\\1%s" new-head)
                     step1)
                  step1))
         (step3 (if (and file old-line new-line)
                    (let* ((old-target (format "file:%s::%d" file old-line))
                           (new-target (format "file:%s::%d" file new-line))
                           (replaced-target
                            (replace-regexp-in-string
                             (regexp-quote old-target) new-target step2 t t)))
                      (replace-regexp-in-string
                       (regexp-quote (format "[L%d]]" old-line))
                       (format "[L%d]]" new-line)
                       replaced-target t t))
                  step2)))
    step3))

(defun branch-review-reanchor--replace-header-head (text new-head)
  "Update `#+PROPERTY: HEAD' and pinned-commit footer in TEXT to NEW-HEAD."
  (let* ((old-head (when (string-match "^#\\+PROPERTY:[ \t]+HEAD[ \t]+\\([^ \t\n]+\\)" text)
                     (match-string 1 text)))
         (with-prop (if (and new-head old-head)
                        (replace-regexp-in-string
                         "^\\(#\\+PROPERTY:[ \t]+HEAD[ \t]+\\)[^ \t\n]+"
                         (format "\\1%s" new-head)
                         text)
                      text)))
    (if (and new-head old-head (not (string= old-head new-head)))
        (replace-regexp-in-string
         (format "\\(pinned to commit \\(?:PR head commit \\)?\\)%s\\b"
                 (regexp-quote old-head))
         (format "\\1%s" new-head)
         with-prop)
      with-prop)))

(defun branch-review-reanchor--slice-findings (text findings)
  "Return a list of `(ENTRY START END)' ranges for FINDINGS in TEXT."
  (let ((end-of-findings
         (with-temp-buffer
           (insert text)
           (goto-char (point-min))
           (if (re-search-forward "^\\* Review summary\\b" nil t)
               (line-beginning-position)
             (1+ (length text))))))
    (cl-loop for (f . rest) on findings
             for start = (branch-review-org-finding-pos f)
             for next-start = (when rest (branch-review-org-finding-pos (car rest)))
             for end = (or next-start end-of-findings)
             when start
             collect (list f start end))))

(defun branch-review-reanchor-update-text (org-text file-reader new-head)
  "Re-anchor all findings in ORG-TEXT against FILE-READER and NEW-HEAD.
FILE-READER is a function `(FILE -> STRING-OR-NIL)'.
Returns a plist with keys `:text', `:moved', `:missing', `:ambiguous',
and `:unchanged'."
  (let* ((findings (branch-review-agent-collect-findings org-text))
         (slices (branch-review-reanchor--slice-findings org-text findings))
         ;; Process from back to front so string indices remain valid.
         (result
          (seq-reduce
           (lambda (acc slice)
             (pcase-let* ((`(,entry ,start ,end) slice)
                          (text (plist-get acc :text))
                          (moved (plist-get acc :moved))
                          (missing (plist-get acc :missing))
                          (ambiguous (plist-get acc :ambiguous))
                          (unchanged (plist-get acc :unchanged))
                          (file (branch-review-org-finding-file entry))
                          (anchor (branch-review-org-finding-anchor entry))
                          (old-line (branch-review-org-finding-line entry))
                          (title (branch-review-org-finding-title entry)))
               (if (not (and file anchor (not (string-empty-p anchor))))
                   acc
                 (let ((content (funcall file-reader file)))
                   (if (null content)
                       (list :text text
                             :moved moved
                             :missing (cons (list title file anchor) missing)
                             :ambiguous ambiguous
                             :unchanged unchanged)
                     (pcase-exhaustive (branch-review-reanchor-locate content anchor old-line)
                       (`(unchanged . ,line)
                        (let* ((s (1- start))
                               (e (1- end))
                               (block (substring text s e))
                               (rewritten (branch-review-reanchor--rewrite-block
                                           block file line line new-head)))
                          (list :text (concat (substring text 0 s) rewritten (substring text e))
                                :moved moved
                                :missing missing
                                :ambiguous ambiguous
                                :unchanged (1+ unchanged))))
                       (`(moved . ,new-line)
                        (let* ((s (1- start))
                               (e (1- end))
                               (block (substring text s e))
                               (rewritten (branch-review-reanchor--rewrite-block
                                           block file old-line new-line new-head)))
                          (list :text (concat (substring text 0 s) rewritten (substring text e))
                                :moved (cons (list title old-line new-line) moved)
                                :missing missing
                                :ambiguous ambiguous
                                :unchanged unchanged)))
                       (`(ambiguous . ,lines)
                        (list :text text
                              :moved moved
                              :missing missing
                              :ambiguous (cons (list title file lines) ambiguous)
                              :unchanged unchanged))
                       (`(missing . ,_)
                        (list :text text
                              :moved moved
                              :missing (cons (list title file anchor) missing)
                              :ambiguous ambiguous
                              :unchanged unchanged))))))))
           (reverse slices)
           (list :text org-text :moved nil :missing nil :ambiguous nil :unchanged 0))))
    (plist-put result :text
               (branch-review-reanchor--replace-header-head
                (plist-get result :text) new-head))))

;;; Effectful edge

;;;###autoload
(defun branch-review-reanchor-buffer ()
  "Re-anchor findings in the current `review.org' to the worktree's HEAD."
  (interactive)
  (let* ((root (or (branch-review-org-worktree-root)
                   (user-error "Not inside a git worktree")))
         (default-directory root)
         (head (or (branch-review-git-string "rev-parse" "--short" "HEAD")
                   (user-error "Could not determine HEAD")))
         (reader (lambda (rel)
                   (let ((path (expand-file-name rel root)))
                     (when (file-readable-p path)
                       (with-temp-buffer
                         (insert-file-contents path)
                         (buffer-string))))))
         (res (branch-review-reanchor-update-text (buffer-string) reader head))
         (new-text (plist-get res :text)))
    (let ((src (generate-new-buffer " *branch-review-reanchor*")))
      (unwind-protect
          (progn
            (with-current-buffer src (insert new-text))
            (save-restriction
              (widen)
              (replace-region-contents
               (point-min) (point-max)
               (lambda () src)
               branch-review-org-revert-timeout)))
        (when (buffer-live-p src)
          (kill-buffer src))))
    (message "Re-anchored to %s: %d moved, %d unchanged, %d missing, %d ambiguous"
             head
             (length (plist-get res :moved))
             (plist-get res :unchanged)
             (length (plist-get res :missing))
             (length (plist-get res :ambiguous)))))

(provide 'branch-review-reanchor)
;;; branch-review-reanchor.el ends here
