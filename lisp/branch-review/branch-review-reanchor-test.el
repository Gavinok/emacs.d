;;; branch-review-reanchor-test.el --- Tests for branch-review-reanchor  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'branch-review-reanchor)

;;; Pure core tests (no mocks, no filesystem IO)

(ert-deftest branch-review-reanchor-locate-cases ()
  (let ((text "line1\nconst x = foo();\nline3\nline4\nconst y = bar();\n"))
    ;; Unchanged at same line
    (should (equal (branch-review-reanchor-locate text "const x = foo();" 2)
                   '(unchanged . 2)))
    ;; Moved down from line 1 to line 2
    (should (equal (branch-review-reanchor-locate text "const x = foo();" 1)
                   '(moved . 2)))
    ;; Missing anchor
    (should (equal (branch-review-reanchor-locate text "doesNotExist()" 2)
                   '(missing . nil))))
  ;; Multiple matches: pick uniquely closest to old-line, or ambiguous on tie
  (let ((dup "dup()\nmid\ndup()\n"))
    (should (equal (branch-review-reanchor-locate dup "dup()" 1)
                   '(unchanged . 1)))
    (should (equal (branch-review-reanchor-locate dup "dup()" 4)
                   '(moved . 3)))
    (should (equal (branch-review-reanchor-locate dup "dup()" 2)
                   '(ambiguous 1 3)))))

(ert-deftest branch-review-reanchor-update-text-rewrites-lines-links-and-head ()
  (let* ((org-text
          (concat
           "#+TITLE: Review: feat/x\n"
           "#+PROPERTY: HEAD aaa1111\n\n"
           "* Findings\n"
           "** High\n"
           "*** TODO 1. Check auth\n"
           ":PROPERTIES:\n"
           ":FILE:     src/auth.ts\n"
           ":LINE:     2\n"
           ":COMMIT:   aaa1111\n"
           ":ANCHOR:   verifyToken(tok)\n"
           ":END:\n"
           "- Comment on: [[file:src/auth.ts::2][L2]]\n\n"
           "*** TODO 2. Deleted code\n"
           ":PROPERTIES:\n"
           ":FILE:     src/auth.ts\n"
           ":LINE:     5\n"
           ":COMMIT:   aaa1111\n"
           ":ANCHOR:   removedFn()\n"
           ":END:\n"
           "- Comment on: [[file:src/auth.ts::5][L5]]\n\n"
           "* Review summary :draft:\n"
           "All links are pinned to commit aaa1111.\n"))
         (files '(("src/auth.ts" . "a\nb\nc\nd\n  verifyToken(tok);\n")))
         (res (branch-review-reanchor-update-text
               org-text
               (lambda (f) (cdr (assoc f files)))
               "bbb2222"))
         (out (plist-get res :text)))
    (should (string-match-p "#\\+PROPERTY: HEAD bbb2222" out))
    (should (string-match-p ":LINE: +5$" out))
    (should (string-match-p ":COMMIT: +bbb2222$" out))
    (should (string-match-p "\\[\\[file:src/auth\\.ts::5\\]\\[L5\\]\\]" out))
    (should (string-match-p "pinned to commit bbb2222\\." out))
    (should (= (length (plist-get res :moved)) 1))
    (should (= (length (plist-get res :missing)) 1))))

(provide 'branch-review-reanchor-test)
;;; branch-review-reanchor-test.el ends here
