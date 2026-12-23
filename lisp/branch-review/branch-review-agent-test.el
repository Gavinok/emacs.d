;;; branch-review-agent-test.el --- Tests for branch-review-agent  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'branch-review-agent)

(defconst bra-test--sample-org
  "#+TITLE: Review: feat/auth
#+TODO: TODO DISCUSS ACCEPTED | REJECTED POSTED
#+PROPERTY: BRANCH feat/auth
#+PROPERTY: BASE 1111111
#+PROPERTY: HEAD 2222222

* Overview
Summary text.
* Tour
* Findings
** High
*** DISCUSS 1. Missing token expiry check
:PROPERTIES:
:BY:       agent
:FILE:     src/auth.ts
:LINE:     42
:SIDE:     RIGHT
:COMMIT:   2222222
:ANCHOR:   verifyToken(tok)
:END:
- Comment on: [[file:src/auth.ts::42][L42]]

#+begin_quote
verifyToken ignores exp claim.
#+end_quote

Is this handled upstream in middleware?
** Medium
*** TODO User spotted race condition
:PROPERTIES:
:FILE:     src/cache.ts
:LINE:     18
:SIDE:     RIGHT
:END:
- Comment on: [[file:src/cache.ts::18][L18]]

#+begin_quote
Concurrent writes can overwrite newer values.
#+end_quote
*** ACCEPTED 2. Drop unused import
:PROPERTIES:
:BY:       agent
:FILE:     src/auth.ts
:LINE:     3
:SIDE:     RIGHT
:END:
- Comment on: [[file:src/auth.ts::3][L3]]

#+begin_quote
Remove unused crypto import.
#+end_quote
** Low
*** POSTED 3. Typo in log message :summary_only:
Fixed already.
*** REJECTED 4. Style nit
:PROPERTIES:
:BY:       agent
:END:
Not needed.

* Review summary                                                     :draft:
All links are pinned to commit 2222222.
")

;;; Pure core tests (no mocks)

(ert-deftest branch-review-agent-collect-findings-parses-all-entries ()
  (let ((findings (branch-review-agent-collect-findings bra-test--sample-org)))
    (should (= (length findings) 5))
    (let ((f1 (nth 0 findings))
          (f2 (nth 1 findings))
          (f3 (nth 2 findings))
          (f4 (nth 3 findings))
          (f5 (nth 4 findings)))
      (should (equal (branch-review-org-finding-state f1) "DISCUSS"))
      (should (equal (branch-review-org-finding-severity f1) "High"))
      (should (equal (branch-review-org-finding-by f1) "agent"))
      (should (equal (branch-review-org-finding-file f1) "src/auth.ts"))
      (should (= (branch-review-org-finding-line f1) 42))
      (should (string-match-p "middleware" (branch-review-org-finding-body f1)))
      ;; User finding omits :BY:
      (should (equal (branch-review-org-finding-state f2) "TODO"))
      (should (null (branch-review-org-finding-by f2)))
      (should (equal (branch-review-org-finding-severity f2) "Medium"))
      ;; ACCEPTED finding
      (should (equal (branch-review-org-finding-state f3) "ACCEPTED"))
      ;; POSTED summary-only
      (should (equal (branch-review-org-finding-state f4) "POSTED"))
      (should (branch-review-org-finding-summary-only f4))
      ;; REJECTED
      (should (equal (branch-review-org-finding-state f5) "REJECTED")))))

(ert-deftest branch-review-agent-counts-tallies-states-and-new-user ()
  (let* ((findings (branch-review-agent-collect-findings bra-test--sample-org))
         (counts (branch-review-agent-counts findings)))
    (should (= (alist-get 'todo counts) 1))
    (should (= (alist-get 'discuss counts) 1))
    (should (= (alist-get 'accepted counts) 1))
    (should (= (alist-get 'posted counts) 1))
    (should (= (alist-get 'rejected counts) 1))
    (should (= (alist-get 'new-user counts) 1))))

(ert-deftest branch-review-agent-classify-send-matrix ()
  (let* ((findings (branch-review-agent-collect-findings bra-test--sample-org))
         (counts (branch-review-agent-counts findings))
         (discuss-f (nth 0 findings))
         (user-todo-f (nth 1 findings))
         (accepted-f (nth 2 findings))
         (posted-f (nth 3 findings))
         (agent-todo-f (branch-review-org-finding-create
                        :title "Agent item" :state "TODO" :by "agent")))
    ;; DISCUSS finding -> discuss-finding
    (should (eq (car (branch-review-agent-classify-send
                      :section 'finding :finding discuss-f :counts counts))
                'discuss-finding))
    ;; User-authored TODO finding -> discuss-finding
    (should (eq (car (branch-review-agent-classify-send
                      :section 'finding :finding user-todo-f :counts counts))
                'discuss-finding))
    ;; Agent-authored TODO finding -> prompt-discuss-todo
    (should (eq (car (branch-review-agent-classify-send
                      :section 'finding :finding agent-todo-f :counts counts))
                'prompt-discuss-todo))
    ;; ACCEPTED finding -> apply-finding
    (should (eq (car (branch-review-agent-classify-send
                      :section 'finding :finding accepted-f :counts counts))
                'apply-finding))
    ;; POSTED finding -> noop
    (should (eq (car (branch-review-agent-classify-send
                      :section 'finding :finding posted-f :counts counts))
                'noop))
    ;; On * Findings or top -> second-pass
    (should (eq (car (branch-review-agent-classify-send
                      :section 'findings :counts counts))
                'second-pass))
    ;; On * Review summary without PR -> send-accepted-agent
    (should (eq (car (branch-review-agent-classify-send
                      :section 'summary :pr-p nil :counts counts))
                'send-accepted-agent))
    ;; On * Review summary with PR -> send-accepted-github
    (should (eq (car (branch-review-agent-classify-send
                      :section 'summary :pr-p t :counts counts))
                'send-accepted-github))
    ;; Prefix arg anywhere overrides to send-accepted-*
    (should (eq (car (branch-review-agent-classify-send
                      :section 'finding :finding discuss-f :prefix-p t
                      :pr-p nil :counts counts))
                'send-accepted-agent))))

(ert-deftest branch-review-agent-shell-plan-cases ()
  ;; Bound live shell wins
  (should (equal (branch-review-agent-shell-plan 'b1 '(b2 b3) '(b1 b2 b3))
                 '(use . b1)))
  ;; Single project shell auto-binds
  (should (equal (branch-review-agent-shell-plan nil '(b2) '(b2 b3))
                 '(use . b2)))
  ;; Multiple project shells prompt
  (should (equal (branch-review-agent-shell-plan nil '(b2 b3) '(b1 b2 b3))
                 '(choose b2 b3)))
  ;; Zero project shells fall back to all shells
  (should (equal (branch-review-agent-shell-plan nil nil '(b1 b2))
                 '(choose b1 b2)))
  ;; No shells at all
  (should (eq (car (branch-review-agent-shell-plan nil nil nil))
              'none)))

(ert-deftest branch-review-agent-second-pass-findings-filters-correctly ()
  (let* ((findings (branch-review-agent-collect-findings bra-test--sample-org))
         (selected (branch-review-agent-second-pass-findings findings))
         (titles (mapcar #'branch-review-org-finding-title selected)))
    ;; Includes DISCUSS (agent) and user-authored TODO, excludes ACCEPTED/POSTED/REJECTED
    (should (equal titles '("1. Missing token expiry check"
                            "User spotted race condition")))))

(ert-deftest branch-review-agent-build-prompt-covers-all-actions ()
  (let* ((findings (branch-review-agent-collect-findings bra-test--sample-org))
         (discuss-f (nth 0 findings))
         (accepted-f (nth 2 findings))
         (pass-entries (branch-review-agent-second-pass-findings findings)))
    (let ((p1 (branch-review-agent-build-prompt (cons 'discuss-finding discuss-f) "/tmp/review.org")))
      (should (string-match-p "src/auth\\.ts:42" p1))
      (should (string-match-p ":BY:[ \t]+agent" p1)))
    (let ((p2 (branch-review-agent-build-prompt (cons 'second-pass pass-entries) "/tmp/review.org")))
      (should (string-match-p "/tmp/review\\.org" p2))
      (should (string-match-p "Missing token expiry check" p2))
      (should (string-match-p "User spotted race condition" p2))
      (should-not (string-match-p "Drop unused import" p2))
      (should-not (string-match-p "Already posted item" p2)))
    (let ((p3 (branch-review-agent-build-prompt (cons 'send-accepted-agent (list accepted-f)) "/tmp/review.org")))
      (should (string-match-p "Drop unused import" p3))
      (should (string-match-p "src/auth\\.ts:3" p3)))))

(ert-deftest branch-review-agent-collect-commits-and-classify-send ()
  (let* ((org-text (concat
                    "#+TITLE: Review: feat/auth\n"
                    "#+TODO: TODO DISCUSS ACCEPTED | REJECTED POSTED\n\n"
                    "* Overview\n"
                    "* Commits\n"
                    "** [[orgit-rev:~/app/::aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa][aaaaaaa Add auth]]\n"
                    "Should we split the migration out of this commit?\n"
                    "** REJECTED [[orgit-rev:~/app/::bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb][bbbbbbb Fixup lint]]\n"
                    "* Findings\n"))
         (commits (branch-review-agent-collect-commits org-text))
         (c1 (nth 0 commits))
         (c2 (nth 1 commits)))
    (should (= (length commits) 2))
    (should (equal (plist-get c1 :sha) "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))
    (should (equal (plist-get c1 :short) "aaaaaaa"))
    (should (equal (plist-get c1 :subject) "Add auth"))
    (should (string-match-p "split the migration" (plist-get c1 :body)))
    (should (equal (plist-get c2 :state) "REJECTED"))
    ;; Classify send on an active commit -> discuss-commit
    (should (eq (car (branch-review-agent-classify-send
                      :section 'commit :commit c1 :counts nil))
                'discuss-commit))
    ;; Classify send on a done commit -> noop
    (should (eq (car (branch-review-agent-classify-send
                      :section 'commit :commit c2 :counts nil))
                'noop))
    ;; Prompt includes SHA, subject, and user notes
    (let ((prompt (branch-review-agent-build-prompt
                   (cons 'discuss-commit c1) "/tmp/review.org")))
      (should (string-match-p "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" prompt))
      (should (string-match-p "Add auth" prompt))
      (should (string-match-p "split the migration" prompt))
      (should (string-match-p ":BY:[ \t]+agent" prompt)))))

(ert-deftest branch-review-agent-dispatch-header-formats-counts-and-shell ()
  (let* ((counts '((todo . 2) (discuss . 1) (accepted . 3) (posted . 0) (rejected . 0) (new-user . 1)))
         (hdr (branch-review-agent-dispatch-header counts "*Copilot @ repo*" "8")))
    (should (string-match-p "TODO: 2" hdr))
    (should (string-match-p "DISCUSS: 1" hdr))
    (should (string-match-p "ACCEPTED: 3" hdr))
    (should (string-match-p "Copilot @ repo" hdr))
    (should (string-match-p "PR #8" hdr))))

;;; Edge tests (DWIM + post-to-agent state transitions)

(ert-deftest branch-review-org-send-dwim-dispatches-and-confirms ()
  (let* ((dir (make-temp-file "bra-test-" t))
         (file (expand-file-name "review.org" dir))
         (fake-shell (generate-new-buffer "*fake-agent-shell*"))
         (submitted nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert bra-test--sample-org))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (branch-review-org-mode 1)
                  (setq branch-review-org--shell-buffer fake-shell)
                  (goto-char (point-min))
                  (re-search-forward "middleware")
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                            ((symbol-function 'branch-review-agent--submit)
                             (lambda (prompt shell)
                               (setq submitted (cons prompt shell)))))
                    (branch-review-org-send))
                  (should submitted)
                  (should (eq (cdr submitted) fake-shell))
                  (should (string-match-p "Missing token expiry check" (car submitted))))
              (when (buffer-live-p buf)
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))))
      (when (buffer-live-p fake-shell) (kill-buffer fake-shell))
      (delete-directory dir t))))

(ert-deftest branch-review-org-post-to-agent-flips-accepted-to-posted ()
  (let* ((dir (make-temp-file "bra-test-" t))
         (file (expand-file-name "review.org" dir))
         (fake-shell (generate-new-buffer "*fake-agent-shell*"))
         (submitted nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert bra-test--sample-org))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (branch-review-org-mode 1)
                  (setq branch-review-org--shell-buffer fake-shell)
                  (cl-letf (((symbol-function 'branch-review-agent--submit)
                             (lambda (prompt shell)
                               (setq submitted (cons prompt shell)))))
                    (branch-review-org-post-to-agent))
                  (should submitted)
                  (should (string-match-p "Drop unused import" (car submitted)))
                  (should (string-match-p "^\\*\\*\\* POSTED 2\\. Drop unused import$"
                                          (buffer-string))))
              (when (buffer-live-p buf)
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))))
      (when (buffer-live-p fake-shell) (kill-buffer fake-shell))
      (delete-directory dir t))))


(ert-deftest branch-review-agent-intent-hint-covers-all-intents ()
  (let ((c '((todo . 1) (discuss . 2) (accepted . 3) (new-user . 4))))
    (should (string-match-p "reply" (branch-review-agent-intent-hint '(discuss-finding . nil))))
    (should (string-match-p "DISCUSS" (branch-review-agent-intent-hint '(prompt-discuss-todo . nil))))
    (should (string-match-p "implement" (branch-review-agent-intent-hint '(apply-finding . nil))))
    (should (string-match-p "commit" (branch-review-agent-intent-hint '(discuss-commit . nil))))
    (should (string-match-p "2 DISCUSS, 4 new"
                            (branch-review-agent-intent-hint (cons 'second-pass c))))
    (should (string-match-p "3 ACCEPTED.*GitHub"
                            (branch-review-agent-intent-hint (cons 'send-accepted-github c))))
    (should (string-match-p "3 ACCEPTED.*agent"
                            (branch-review-agent-intent-hint (cons 'send-accepted-agent c))))
    (should (string-match-p "nothing (why)"
                            (branch-review-agent-intent-hint '(noop . "why"))))))

(ert-deftest branch-review-agent-format-header-hint-shows-keys ()
  (let ((h (branch-review-agent-format-header-hint '(noop . "x"))))
    (should (string-match-p "C-c C-c nothing (x)" h))
    (should (string-match-p "C-c C-x r menu" h))))

(ert-deftest branch-review-agent-format-mode-line-counts-pr-and-shell ()
  (let ((c '((todo . 1) (discuss . 2) (accepted . 3))))
    (should (equal (substring-no-properties
                    (branch-review-agent-format-mode-line c nil '(none . nil)))
                   "Review T1 D2 A3 ○ "))
    (let ((m (branch-review-agent-format-mode-line c "42" '(linked . "*shell*"))))
      (should (equal (substring-no-properties m) "PR#42 T1 D2 A3 ● "))
      (should (equal (get-text-property (string-match "●" m) 'help-echo m)
                     "Agent: *shell*")))
    (let ((m (branch-review-agent-format-mode-line c nil '(auto . "*s*"))))
      (should (string-match-p "will link \\*s\\*"
                              (get-text-property (string-match "◐" m) 'help-echo m))))
    (let ((m (branch-review-agent-format-mode-line c nil '(choose . 2))))
      (should (string-match-p "will ask (2 shells)"
                              (get-text-property (string-match "◐" m) 'help-echo m))))))

(ert-deftest branch-review-agent-shell-status-cases ()
  (with-temp-buffer
    (let ((a (current-buffer)))
      (should (equal (branch-review-agent-shell-status (cons 'use a) a)
                     (cons 'linked (buffer-name a))))
      (should (equal (branch-review-agent-shell-status (cons 'use a) nil)
                     (cons 'auto (buffer-name a))))
      (should (equal (branch-review-agent-shell-status (list 'choose a a) nil)
                     '(choose . 2)))
      (should (equal (branch-review-agent-shell-status '(none . "x") nil)
                     '(none . nil))))))

(ert-deftest branch-review-agent-header-hint-follows-point ()
  (with-temp-buffer
    (insert "#+TODO: TODO DISCUSS ACCEPTED | REJECTED POSTED\n"
            "* Findings\n** Medium\n*** ACCEPTED Fix it\nbody\n"
            "*** TODO Mine\nbody\n* Review summary\n")
    (org-mode)
    (branch-review-org-mode 1)
    (should (equal header-line-format '(:eval (branch-review-org--header-line))))
    (goto-char (point-min))
    (search-forward "body")
    (should (string-match-p "implement this fix" (branch-review-agent-header-hint)))
    (search-forward "Mine")
    (should (string-match-p "ask agent to reply" (branch-review-agent-header-hint)))
    (search-forward "Review summary")
    (should (string-match-p "send 1 ACCEPTED" (branch-review-agent-header-hint)))
    (should (string-match-p "T1 D0 A1" (branch-review-agent-mode-line)))
    (should (member branch-review-org--mode-line-entry mode-line-misc-info))
    (branch-review-org-mode -1)
    (should (null header-line-format))))

(ert-deftest branch-review-org-maybe-enable-only-for-review-org ()
  (cl-flet ((try (name content)
              (with-temp-buffer
                (insert content)
                (setq buffer-file-name name)
                (org-mode)
                (cl-letf (((symbol-function 'branch-review-org-worktree-root)
                           (lambda (&optional _) "/repo/")))
                  (branch-review-org-maybe-enable))
                (prog1 (bound-and-true-p branch-review-org-mode)
                  (when (bound-and-true-p branch-review-org-mode)
                    (branch-review-org-mode -1))
                  (setq buffer-file-name nil)))))
    ;; Has review keywords anywhere.
    (should (try "/tmp/x/review.org" "#+PROPERTY: BRANCH feat\n* Findings\n"))
    ;; No keywords, but at the worktree root.
    (should (try "/repo/review.org" "* Findings\n"))
    ;; No keywords, not at the worktree root.
    (should-not (try "/repo/sub/review.org" "* Findings\n"))
    ;; Wrong file name.
    (should-not (try "/repo/notes.org" "#+PROPERTY: BRANCH feat\n"))))

(ert-deftest branch-review-org-mode-reenable-then-disable-restores-header ()
  (with-temp-buffer
    (org-mode)
    (setq-local header-line-format "orig")
    (branch-review-org-mode 1)
    (branch-review-org-mode 1)
    (branch-review-org-mode -1)
    (should (equal header-line-format "orig"))))

(ert-deftest branch-review-agent-ignores-narrowing ()
  (with-temp-buffer
    (insert "* Findings\n** Medium\n*** ACCEPTED A\nbody\n*** TODO B\n* Review summary\n")
    (org-mode)
    (branch-review-org-mode 1)
    (goto-char (point-min))
    (search-forward "body")
    (org-narrow-to-subtree)
    (should (string-match-p "T1 D0 A1" (branch-review-agent-mode-line)))
    (should (string-match-p "implement this fix" (branch-review-agent-header-hint)))
    (should (buffer-narrowed-p))))

(provide 'branch-review-agent-test)
;;; branch-review-agent-test.el ends here
