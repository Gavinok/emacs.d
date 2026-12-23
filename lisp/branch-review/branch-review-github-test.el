;;; branch-review-github-test.el --- Tests for branch-review-github  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'branch-review-agent)
(require 'branch-review-github)

(defconst brg-test--sample-diff
  "diff --git a/src/auth.ts b/src/auth.ts
index 1111111..2222222 100644
--- a/src/auth.ts
+++ b/src/auth.ts
@@ -10,4 +10,5 @@ function verify() {
   const a = 1;
-  const old = 2;
+  const next = 2;
+  const extra = 3;
   return a;
 }
")

;;; Pure core tests (no mocks)

(ert-deftest branch-review-github-parse-diff-right-lines-tracks-hunk ()
  (let ((diff-map (branch-review-github-parse-diff-right-lines brg-test--sample-diff)))
    ;; Line 10 = context, 11 = added (next), 12 = added (extra), 13 = context, 14 = context
    (should (branch-review-github-line-commentable-p diff-map "src/auth.ts" 10))
    (should (branch-review-github-line-commentable-p diff-map "src/auth.ts" 11))
    (should (branch-review-github-line-commentable-p diff-map "src/auth.ts" 12))
    (should (branch-review-github-line-commentable-p diff-map "src/auth.ts" 14))
    (should-not (branch-review-github-line-commentable-p diff-map "src/auth.ts" 9))
    (should-not (branch-review-github-line-commentable-p diff-map "src/auth.ts" 99))
    (should-not (branch-review-github-line-commentable-p diff-map "other.ts" 10))))

(ert-deftest branch-review-github-extract-quote-prefers-quote-block ()
  (should (equal (branch-review-github-extract-quote
                  "- Comment on: [[file:a::1][L1]]\n\n#+begin_quote\nHello world.\n#+end_quote\n")
                 "Hello world."))
  (should (equal (branch-review-github-extract-quote "  Plain note  ")
                 "Plain note")))

(ert-deftest branch-review-github-build-review-splits-inline-demoted-and-summary ()
  (let* ((diff-map (branch-review-github-parse-diff-right-lines brg-test--sample-diff))
         (f-valid (branch-review-org-finding-create
                   :title "Valid inline" :state "ACCEPTED" :severity "High"
                   :file "src/auth.ts" :line 11 :side "RIGHT"
                   :body "#+begin_quote\nCheck next.\n#+end_quote"))
         (f-invalid (branch-review-org-finding-create
                     :title "Off-diff anchor" :state "ACCEPTED" :severity "Medium"
                     :file "src/auth.ts" :line 99 :side "RIGHT"
                     :body "#+begin_quote\nNot in diff.\n#+end_quote"))
         (f-summary (branch-review-org-finding-create
                     :title "Commit history" :state "ACCEPTED" :severity "Low"
                     :summary-only t :body "Squash fixups."))
         (f-ignored (branch-review-org-finding-create
                     :title "Still TODO" :state "TODO" :severity "High"
                     :file "src/auth.ts" :line 12 :body "Skip me."))
         (res (branch-review-github-build-review
               (list f-valid f-invalid f-summary f-ignored)
               diff-map
               :head "eb71988"
               :summary-text "Overall looks close.")))
    ;; Only f-valid becomes an inline comment
    (should (= (length (plist-get res :inline)) 1))
    (let ((c (car (plist-get res :inline))))
      (should (equal (alist-get 'path c) "src/auth.ts"))
      (should (= (alist-get 'line c) 11))
      (should (equal (alist-get 'side c) "RIGHT"))
      (should (equal (alist-get 'body c) "Check next.")))
    ;; f-invalid is demoted, f-summary is summary-only
    (should (= (length (plist-get res :demoted)) 1))
    (should (= (length (plist-get res :summary-only)) 1))
    ;; Payload MUST omit `event' so GitHub creates a PENDING review
    (let ((payload (plist-get res :payload)))
      (should-not (assq 'event payload))
      (should (equal (alist-get 'commit_id payload) "eb71988"))
      (should (string-match-p "Commit history" (alist-get 'body payload)))
      (should (string-match-p "Off-diff anchor" (alist-get 'body payload)))
      (should (string-match-p "eb71988" (alist-get 'body payload))))))

(ert-deftest branch-review-github-existing-pending-review-matches-user ()
  (let ((reviews '(((id . 101) (state . "COMMENTED") (user . ((login . "gavinok"))))
                   ((id . 202) (state . "PENDING")   (user . ((login . "other"))))
                   ((id . 303) (state . "PENDING")   (user . ((login . "gavinok")))))))
    (should (equal (branch-review-github-existing-pending-review reviews "gavinok") 303))
    (should (null (branch-review-github-existing-pending-review reviews "nobody")))))

(provide 'branch-review-github-test)
;;; branch-review-github-test.el ends here
