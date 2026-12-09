;;; branch-review-diff-hl-test.el --- Tests for branch-review-diff-hl  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'branch-review-diff-hl)
(require 'branch-review-blame-test)

(ert-deftest branch-review-diff-hl-tracks-fork-point ()
  (brt-with-repo
    (let ((fork (brt--git "rev-parse" "main"))
          (branch-review-base-candidates '("main")))
      ;; Main moving on after the fork must not change the reference.
      (brt--git "switch" "-q" "main")
      (brt--write "g" "later\n")
      (brt--commit "later on main")
      (brt--git "switch" "-q" "feat")
      (with-current-buffer (find-file-noselect "f")
        (unwind-protect
            (progn
              (branch-review-diff-hl-mode)
              (diff-hl-mode)
              (should (equal diff-hl-reference-revision fork))
              ;; On the base branch there is nothing to compare.
              (brt--git "switch" "-q" "main")
              (revert-buffer t t t)
              (should-not diff-hl-reference-revision)
              (brt--git "switch" "-q" "feat")
              (revert-buffer t t t)
              (should (equal diff-hl-reference-revision fork))
              ;; A hand-picked reference wins and survives disabling.
              (branch-review-diff-hl-mode -1)
              (should-not diff-hl-reference-revision)
              (setq-local diff-hl-reference-revision "HEAD~1")
              (branch-review-diff-hl-mode)
              (should (equal diff-hl-reference-revision "HEAD~1"))
              (branch-review-diff-hl-mode -1)
              (should (equal diff-hl-reference-revision "HEAD~1")))
          (branch-review-diff-hl-mode -1))))))

(provide 'branch-review-diff-hl-test)
;;; branch-review-diff-hl-test.el ends here
