;;; branch-review-org-test.el --- Tests for branch-review-org  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'branch-review-org)

;;; Pure core tests (no mocks, no IO)

(ert-deftest branch-review-org-orgit-topic-id-encodes-pullreq-and-issue ()
  (should (equal (branch-review-org-orgit-topic-id "R_kgDOJ8LfiA" "pullreq" 8)
                 (base64-encode-string "github.com:R_kgDOJ8LfiA:pullreq8" t)))
  (should (equal (branch-review-org-orgit-topic-id "R_kgDOJ8LfiA" "issue" 253)
                 (base64-encode-string "github.com:R_kgDOJ8LfiA:issue253" t))))

(ert-deftest branch-review-org-sync-action-truth-table ()
  ;; (modified-p disk-changed-p file-exists-p) -> noop | sync | conflict
  (should (eq (branch-review-org-sync-action nil nil nil) 'noop))
  (should (eq (branch-review-org-sync-action nil nil t)   'noop))
  (should (eq (branch-review-org-sync-action nil t   nil) 'noop))
  (should (eq (branch-review-org-sync-action nil t   t)   'sync))
  (should (eq (branch-review-org-sync-action t   nil nil) 'noop))
  (should (eq (branch-review-org-sync-action t   nil t)   'noop))
  (should (eq (branch-review-org-sync-action t   t   nil) 'noop))
  (should (eq (branch-review-org-sync-action t   t   t)   'conflict)))

(ert-deftest branch-review-org-check-branch-cases ()
  (should (equal (branch-review-org-check-branch "feat/x" "feat/x") '(ok . "feat/x")))
  (should (equal (branch-review-org-check-branch nil "feat/x") '(ok . "feat/x")))
  (should (equal (branch-review-org-check-branch "feat/x" nil) '(ok . nil)))
  (pcase (branch-review-org-check-branch "feat/old" "feat/new")
    (`(err . ,msg)
     (should (string-match-p "feat/old" msg))
     (should (string-match-p "feat/new" msg)))
    (other (ert-fail other))))

(ert-deftest branch-review-org-format-finding-user-omits-by ()
  (let* ((f (branch-review-org-finding-create
             :title "Missing null check"
             :file "src/foo.ts"
             :line 42
             :side "RIGHT"
             :commit "abc1234"
             :anchor "const x = y.z"
             :body "This throws when y is nil."))
         (out (branch-review-org-format-finding f)))
    (should (string-match-p "^\\*\\*\\* TODO Missing null check$" out))
    (should-not (string-match-p ":BY:" out))
    (should (string-match-p ":FILE: +src/foo\\.ts$" out))
    (should (string-match-p ":LINE: +42$" out))
    (should (string-match-p ":SIDE: +RIGHT$" out))
    (should (string-match-p ":COMMIT: +abc1234$" out))
    (should (string-match-p ":ANCHOR: +const x = y\\.z$" out))
    (should (string-match-p "- Comment on: \\[\\[file:src/foo\\.ts::42\\]\\[L42\\]\\]" out))
    (should (string-match-p "#\\+begin_quote\nThis throws when y is nil\\.\n#\\+end_quote" out))))

(ert-deftest branch-review-org-format-finding-agent-includes-by-and-range ()
  (let* ((f (branch-review-org-finding-create
             :title "Long transaction"
             :by "agent"
             :file "src/tx.ts"
             :line 79
             :end-line 100
             :side "RIGHT"))
         (out (branch-review-org-format-finding f)))
    (should (string-match-p ":BY: +agent$" out))
    (should (string-match-p "\\[\\[file:src/tx\\.ts::79\\]\\[L79–L100\\]\\]" out))))

(ert-deftest branch-review-org-format-finding-summary-only ()
  (let* ((f (branch-review-org-finding-create
             :title "Commit history"
             :summary-only t
             :body "Squash fixup commits."))
         (out (branch-review-org-format-finding f)))
    (should (string-match-p "^\\*\\*\\* TODO Commit history :summary_only:$" out))
    (should-not (string-match-p "- Comment on:" out))))

(ert-deftest branch-review-org-capture-template-string-prefills-context ()
  (let* ((f (branch-review-org-finding-create
             :file "src/a.el"
             :line 12
             :side "LEFT"
             :commit "deadbee"
             :anchor "(defun foo ())"))
         (tpl (branch-review-org-capture-template-string f)))
    (should (string-match-p "^\\*\\*\\* TODO %\\^{Title}$" tpl))
    (should-not (string-match-p ":BY:" tpl))
    (should (string-match-p ":SIDE: +LEFT$" tpl))
    (should (string-match-p "- Comment on: \\[\\[file:src/a\\.el::12\\]\\[L12\\]\\]" tpl))
    (should (string-match-p "%\\?" tpl))))

(ert-deftest branch-review-org-initial-template-local-vs-pr ()
  (let ((local-tpl (branch-review-org-initial-template
                    :title "Review: feat/foo"
                    :branch "feat/foo"
                    :base "1111111"
                    :head "2222222"
                    :severities '("High" "Low")))
        (pr-tpl (branch-review-org-initial-template
                 :title "Review: PR #8"
                 :branch "feat/foo"
                 :base "1111111"
                 :head "2222222"
                 :pr 8
                 :pr-link "[[orgit-topic:abc][#8]]")))
    (should (string-match-p (regexp-quote (branch-review-org-todo-line)) local-tpl))
    (should (string-match-p "#\\+PROPERTY: BRANCH feat/foo" local-tpl))
    (should (string-match-p "#\\+PROPERTY: BASE 1111111" local-tpl))
    (should (string-match-p "#\\+PROPERTY: HEAD 2222222" local-tpl))
    (should-not (string-match-p "#\\+PROPERTY: PR" local-tpl))
    (should (string-match-p "^\\* Commits$" local-tpl))
    (should (string-match-p "^\\*\\* High$" local-tpl))
    (should (string-match-p "^\\*\\* Low$" local-tpl))
    (should (string-match-p "#\\+PROPERTY: PR 8" pr-tpl))
    (should (string-match-p "^- PR: +\\[\\[orgit-topic:abc\\]\\[#8\\]\\]" pr-tpl))))

(ert-deftest branch-review-org-commits-parse-and-format ()
  (let* ((raw (concat "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\037aaaaaaa\037Add auth [WIP]\n"
                      "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\037bbbbbbb\037Fix race\n"))
         (commits (branch-review-org-parse-commits raw))
         (tpl (branch-review-org-initial-template
               :title "Review: feat/auth"
               :branch "feat/auth"
               :commits commits
               :repo "~/code/app/")))
    (should (= (length commits) 2))
    (should (equal (plist-get (car commits) :short) "aaaaaaa"))
    (should (equal (plist-get (car commits) :subject) "Add auth [WIP]"))
    ;; Square brackets in subject are sanitized so the Org link stays valid.
    (should (string-match-p
             "\\*\\* \\[\\[orgit-rev:~/code/app/::aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\\]\\[aaaaaaa Add auth (WIP)\\]\\]"
             tpl))
    (should (string-match-p
             "\\*\\* \\[\\[orgit-rev:~/code/app/::bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\\]\\[bbbbbbb Fix race\\]\\]"
             tpl))))

;;; Effectful edge tests (temp files & temp git repos)

(defun bro-test--with-temp-review (contents fn)
  "Create a temp `review.org' with CONTENTS, open it in `branch-review-org-mode', call FN."
  (let* ((dir (make-temp-file "bro-test-" t))
         (file (expand-file-name "review.org" dir)))
    (unwind-protect
        (progn
          (with-temp-file file (insert contents))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buf
                  (branch-review-org-mode 1)
                  (funcall fn buf file dir))
              (when (buffer-live-p buf)
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))))
      (delete-directory dir t))))

(ert-deftest branch-review-org-mode-disables-auto-revert ()
  (bro-test--with-temp-review
   (branch-review-org-initial-template :title "T")
   (lambda (_buf _file _dir)
     (auto-revert-mode 1)
     (should auto-revert-mode)
     (branch-review-org-mode -1)
     (branch-review-org-mode 1)
     (should-not auto-revert-mode))))

(ert-deftest branch-review-org-mode-map-active-and-binds-dispatch ()
  (bro-test--with-temp-review
   (branch-review-org-initial-template :title "T")
   (lambda (_buf _file _dir)
     (should (keymapp branch-review-org-mode-map))
     (should (eq (key-binding (kbd "C-c C-x r")) #'branch-review-org-dispatch)))))

(ert-deftest branch-review-org-turn-preserves-header-line-and-reclaims ()
  (bro-test--with-temp-review
   (branch-review-org-initial-template :title "T")
   (lambda (_buf _file _dir)
     (setq-local header-line-format "custom-header")
     (branch-review-org-begin-agent-turn)
     (should buffer-read-only)
     (should branch-review-org--agent-turn-p)
     (should (string-match-p "Agent updating" header-line-format))
     ;; User reclaims early via C-x C-q (read-only-mode -1)
     (read-only-mode -1)
     (should-not buffer-read-only)
     (should-not branch-review-org--agent-turn-p)
     (should (equal header-line-format "custom-header")))))

(ert-deftest branch-review-org-end-turn-delicate-revert-and-queue-flush ()
  (bro-test--with-temp-review
   (branch-review-org-initial-template :title "T" :base "aaa" :head "bbb")
   (lambda (_buf file _dir)
     (goto-char (point-min))
     (re-search-forward "^\\* Overview$")
     (let ((saved-point (point)))
       (branch-review-org-begin-agent-turn)
       ;; Simulate an external agent writing to review.org on disk
       (sleep-for 0.05)
       (with-temp-file file
         (insert (branch-review-org-initial-template :title "T" :base "aaa" :head "bbb"))
         (goto-char (point-min))
         (re-search-forward "^\\*\\* High$")
         (end-of-line)
         (insert "\n*** TODO Agent finding\n:PROPERTIES:\n:BY: agent\n:END:\n"))
       ;; Touch mtime forward so verify-visited-file-modtime reliably sees a change
       (set-file-times file (time-add (current-time) 2))
       ;; Simulate a user capture queued while locked
       (push (cons "Medium" "*** TODO User queued finding\n")
             branch-review-org--capture-queue)
       (branch-review-org-end-agent-turn)
       (should-not buffer-read-only)
       (should (= (point) saved-point))
       (should (string-match-p "Agent finding" (buffer-string)))
       (should (string-match-p "User queued finding" (buffer-string)))
       (should (null branch-review-org--capture-queue))))))

(ert-deftest branch-review-org-diagram-stale-p-cases ()
  (let* ((dir (make-temp-file "br-diag" t))
         (out (expand-file-name "a.svg" dir))
         (src (concat out ".src")))
    (unwind-protect
        (progn
          (should (branch-review-org-diagram-stale-p "x" out src))
          (with-temp-file out (insert "<svg/>"))
          (should (branch-review-org-diagram-stale-p "x" out src))
          (with-temp-file src (insert "x"))
          (should-not (branch-review-org-diagram-stale-p "x" out src))
          (should (branch-review-org-diagram-stale-p "y" out src)))
      (delete-directory dir t))))

(ert-deftest branch-review-org-render-diagrams-renders-only-allowed-stale-blocks ()
  (let* ((dir (make-temp-file "br-diag" t))
         (file (expand-file-name "review.org" dir))
         (out (expand-file-name ".review/flow.svg" dir))
         (branch-review-org-diagram-commands '(("plantuml" "cat")))
         (buf nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* Tour\n"
                    "#+begin_src plantuml :file .review/flow.svg\n"
                    "A -> B: hi\n"
                    "#+end_src\n"
                    "#+begin_src sh :file .review/evil.svg\n"
                    "touch pwned\n"
                    "#+end_src\n"))
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (org-mode)
            (let ((procs (branch-review-org-render-diagrams)))
              (should (= (length procs) 1))
              (dolist (p procs)
                (while (process-live-p p) (accept-process-output p 0.05)))
              ;; Give the sentinel a chance to run.
              (accept-process-output nil 0.1))
            (should (file-exists-p out))
            (should (string-match-p "A -> B: hi"
                                    (with-temp-buffer
                                      (insert-file-contents out)
                                      (buffer-string))))
            (should-not (file-exists-p (expand-file-name ".review/evil.svg" dir)))
            ;; Unchanged source: nothing to re-render.
            (should (null (branch-review-org-render-diagrams)))
            ;; Forced: re-renders.
            (let ((procs (branch-review-org-render-diagrams t)))
              (should (= (length procs) 1))
              (dolist (p procs)
                (while (process-live-p p) (accept-process-output p 0.05))))))
      (when (buffer-live-p buf)
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-directory dir t))))

;; Regression: `org-capture' with a `function' target only nests the
;; entry when point is left on a heading; otherwise it appends a
;; top-level entry at end of file.
(ert-deftest branch-review-org-capture-files-under-severity-heading ()
  (let* ((dir (make-temp-file "br-org-capture" t))
         (file (expand-file-name "review.org" dir))
         (org-buf nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* Findings\n** High\n** Medium\n*** TODO Existing\nbody\n"
                    "** Low\n* Review summary\nsummary\n"))
          (setq org-buf (find-file-noselect file))
          (with-current-buffer org-buf (org-mode))
          (cl-letf (((symbol-function 'branch-review-org-open)
                     (lambda (&optional _dir) org-buf)))
            (setq branch-review-org--capture-state
                  (list :root dir :severity "Medium"))
            (let ((org-capture-templates
                   `(("r" "Review finding" entry
                      (function branch-review-org--capture-target)
                      "*** TODO New finding\n"
                      :immediate-finish t
                      :after-finalize branch-review-org--capture-after-finalize))))
              (org-capture nil "r")))
          (with-current-buffer org-buf
            (should (string-match-p
                     (concat "\\*\\* Medium\n\\*\\*\\* TODO Existing\nbody\n"
                             "\\*\\*\\* TODO New finding\n\\*\\* Low\n")
                     (buffer-string)))
            (should-not (string-match-p "summary\n\\*+ TODO New finding"
                                        (buffer-string)))))
      (when (buffer-live-p org-buf)
        (with-current-buffer org-buf (set-buffer-modified-p nil))
        (kill-buffer org-buf))
      (delete-directory dir t))))

(ert-deftest branch-review-org-end-turn-conflict-does-not-clobber ()
  (bro-test--with-temp-review
   (branch-review-org-initial-template :title "T")
   (lambda (_buf file _dir)
     ;; Simulate user edited buffer unsaved AND disk changed
     (goto-char (point-max))
     (insert "\nUser unsaved note\n")
     (with-temp-file file
       (insert "Completely different disk content\n"))
     (set-file-times file (time-add (current-time) 2))
     (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) nil)))
       (branch-review-org-end-agent-turn))
     ;; Must NOT overwrite user's unsaved edits
     (should (string-match-p "User unsaved note" (buffer-string)))
     (should-not (string-match-p "Completely different" (buffer-string))))))

(ert-deftest branch-review-org-open-creates-excludes-and-asserts-branch ()
  (let ((repo (make-temp-file "bro-repo-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory repo)))
          (call-process "git" nil nil nil "init" "-b" "main")
          (call-process "git" nil nil nil "config" "user.email" "t@example.com")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (with-temp-file (expand-file-name "a.txt" repo) (insert "hello\n"))
          (call-process "git" nil nil nil "add" "a.txt")
          (call-process "git" nil nil nil "commit" "-m" "init")
          (let ((buf (branch-review-org-open repo)))
            (unwind-protect
                (progn
                  (should (buffer-live-p buf))
                  (with-current-buffer buf
                    (should branch-review-org-mode)
                    (should (string-match-p "#\\+PROPERTY: BRANCH main" (buffer-string))))
                  ;; Excluded in .git/info/exclude
                  (let ((excl (expand-file-name ".git/info/exclude" repo)))
                    (should (file-exists-p excl))
                    (with-temp-buffer
                      (insert-file-contents excl)
                      (should (string-match-p "/review\\.org" (buffer-string)))
                      (should (string-match-p "^/\\.review/$" (buffer-string)))))
                  ;; Switching branches triggers assertion error on reopen
                  (call-process "git" nil nil nil "checkout" "-b" "other-branch")
                  (should-error (branch-review-org-open repo) :type 'user-error))
              (when (buffer-live-p buf)
                (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))))
      (delete-directory repo t))))

(ert-deftest branch-review-org-next-error-visits-anchored-findings ()
  (bro-test--with-temp-review
   (concat
    (branch-review-org-initial-template :title "T")
    "\n")
   (lambda (_buf _file dir)
     (let ((src (expand-file-name "src.txt" dir)))
       (with-temp-file src (insert "line1\nline2\nline3\nline4\n"))
       (branch-review-org--insert-entry
        "High"
        (branch-review-org-format-finding
         (branch-review-org-finding-create :title "First" :file "src.txt" :line 2)))
       (branch-review-org--insert-entry
        "Low"
        (branch-review-org-format-finding
         (branch-review-org-finding-create :title "Second" :file "src.txt" :line 4)))
       (let ((visited nil))
         (cl-letf (((symbol-function 'branch-review-org-visit-finding)
                    (lambda ()
                      (push (branch-review-org--finding-location-at-point) visited))))
           (goto-char (point-min))
           (branch-review-org-next-error 1)
           (branch-review-org-next-error 1)
           (should-error (branch-review-org-next-error 1) :type 'user-error)
           (should (equal (nreverse visited)
                          '(("src.txt" . 2) ("src.txt" . 4))))))))))

(provide 'branch-review-org-test)
;;; branch-review-org-test.el ends here
