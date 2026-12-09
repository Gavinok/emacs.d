;;; branch-review-diff-hl.el --- Point diff-hl at the branch's fork point  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (diff-hl "1.10"))
;; Keywords: vc, tools

;;; Commentary:

;; `branch-review-diff-hl-mode' keeps `diff-hl-reference-revision' at
;; the merge base of HEAD and `branch-review-base-rev', so the fringe
;; shows everything the current branch changed (diff-hl draws those
;; with `diff-hl-highlight-reference-function') on top of uncommitted
;; edits.  Unlike blame, this also shows lines the branch deleted.
;;
;; The merge base is used rather than the base itself so that work
;; landing on main after the branch forked is not shown as reverted.
;; On the base branch itself the reference is left alone.  A reference
;; set by hand with `diff-hl-set-reference-rev' is never overridden.

;;; Code:

(require 'branch-review-git)
(require 'diff-hl)

(defvar-local branch-review-diff-hl--owned nil
  "Non-nil when this buffer's `diff-hl-reference-revision' is ours.")

(defvar branch-review-diff-hl--heads (make-hash-table :test #'equal)
  "Map from repository top level to the HEAD last synced there.")

(defun branch-review-diff-hl-reference ()
  "Return the fork point of HEAD from the base, or nil if there is none.
Nil also when HEAD is the fork point, i.e. on the base branch itself."
  (when-let* ((base (branch-review-base-rev))
              (fork (branch-review-git-string "merge-base" base "HEAD")))
    (unless (equal fork (branch-review-git-string "rev-parse" "HEAD"))
      fork)))

(defun branch-review-diff-hl-sync ()
  "Point this buffer's diff-hl reference at the branch's fork point."
  (when (and (bound-and-true-p diff-hl-mode)
             buffer-file-name
             (file-accessible-directory-p default-directory)
             ;; Leave references the user chose alone.
             (or branch-review-diff-hl--owned
                 (not diff-hl-reference-revision)))
    (let ((rev (branch-review-diff-hl-reference)))
      (unless (equal rev (and branch-review-diff-hl--owned
                              diff-hl-reference-revision))
        (if rev
            (setq-local diff-hl-reference-revision rev)
          (kill-local-variable 'diff-hl-reference-revision))
        (setq branch-review-diff-hl--owned (and rev t))
        (diff-hl-update)))))

(defun branch-review-diff-hl--release ()
  "Give this buffer's diff-hl reference back to diff-hl."
  (when branch-review-diff-hl--owned
    (kill-local-variable 'diff-hl-reference-revision)
    (setq branch-review-diff-hl--owned nil)
    (when (bound-and-true-p diff-hl-mode)
      (diff-hl-update))))

(defun branch-review-diff-hl--mode-hook ()
  "Sync when `diff-hl-mode' turns on; forget ownership when it turns off."
  (if diff-hl-mode
      (branch-review-diff-hl-sync)
    (setq branch-review-diff-hl--owned nil)))

(defun branch-review-diff-hl--after-head-change ()
  "Resync file buffers of the current repository if HEAD moved.
Meant for `magit-post-refresh-hook', which runs often, so this costs
two git calls unless HEAD actually changed."
  (when-let* ((top (branch-review-git-string "rev-parse" "--show-toplevel"))
              (head (branch-review-git-string "rev-parse" "HEAD")))
    (unless (equal head (gethash top branch-review-diff-hl--heads))
      (puthash top head branch-review-diff-hl--heads)
      (let ((top (file-name-as-directory (expand-file-name top))))
        (dolist (buf (buffer-list))
          (with-current-buffer buf
            (when (and buffer-file-name
                       (string-prefix-p top (expand-file-name buffer-file-name)))
              (with-demoted-errors "branch-review-diff-hl: %S"
                (branch-review-diff-hl-sync)))))))))

(defconst branch-review-diff-hl--hooks
  '((diff-hl-mode-hook . branch-review-diff-hl--mode-hook)
    (branch-review-base-changed-hook . branch-review-diff-hl-sync)
    (after-revert-hook . branch-review-diff-hl-sync)
    (magit-post-refresh-hook . branch-review-diff-hl--after-head-change))
  "Hooks installed by `branch-review-diff-hl-mode'.")

;;;###autoload
(define-minor-mode branch-review-diff-hl-mode
  "Make diff-hl show the whole branch's changes, not just uncommitted ones.
See `branch-review-diff-hl-reference'."
  :global t
  :group 'branch-review
  (pcase-dolist (`(,hook . ,fn) branch-review-diff-hl--hooks)
    (if branch-review-diff-hl-mode
        (add-hook hook fn)
      (remove-hook hook fn)))
  (clrhash branch-review-diff-hl--heads)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (with-demoted-errors "branch-review-diff-hl: %S"
        (if branch-review-diff-hl-mode
            (branch-review-diff-hl-sync)
          (branch-review-diff-hl--release))))))

(provide 'branch-review-diff-hl)
;;; branch-review-diff-hl.el ends here
