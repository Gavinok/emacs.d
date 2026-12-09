;;; branch-review-blame-test.el --- Tests for branch-review-blame  -*- lexical-binding: t; -*-

;; Run all tests with:
;;   emacs -Q --batch -L . -l branch-review-core-test.el \
;;     -l branch-review-blame-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'branch-review-blame)

;;;; State machine (pure)

(defconst brb--config '(:idle-delay 1.0 :stale-delay 0.5))

(defun brb--run (events &optional config)
  "Feed EVENTS to a fresh state.  Return (STATE . ALL-EFFECTS)."
  (let ((state (branch-review-blame-state-create)) (effects nil))
    (dolist (e events)
      (pcase-let ((`(,s . ,effs) (branch-review-blame-step state e (or config brb--config))))
        (setq state s effects (append effects effs))))
    (cons state effects)))

(defun brb--chunk (origin)
  (branch-review-chunk-create :beg 1 :end 1 :origin origin))

(ert-deftest branch-review-blame-step-refresh-starts-blame ()
  (pcase-let ((`(,s . ,effs) (brb--run '((:refresh 7)))))
    (should (eq (branch-review-blame-state-status s) 'running))
    (should (equal (branch-review-blame-state-tick s) 7))
    (should (equal effs '((:cancel-timer) (:cancel-blame) (:start-blame 1))))))

(ert-deftest branch-review-blame-step-renders-only-branch-chunks ()
  (let* ((mine (brb--chunk 'uncommitted))
         (result (branch-review-ok (list (brb--chunk 'base) mine))))
    (pcase-let ((`(,s . ,effs) (brb--run `((:refresh 7) (:blame-done 1 ,result 7)))))
      (should (eq (branch-review-blame-state-status s) 'idle))
      (should (equal (branch-review-blame-state-chunks s) (list mine)))
      (should (member `(:render ,(list mine)) effs))
      (should (member `(:notify ,(list mine)) effs)))))

(ert-deftest branch-review-blame-step-never-renders-stale-text ()
  (pcase-let ((`(,s . ,effs)
               (brb--run `((:refresh 7)
                           (:blame-done 1 ,(branch-review-ok (list (brb--chunk 'uncommitted))) 8)))))
    (should (null (branch-review-blame-state-chunks s)))
    (should-not (assq :render effs))
    (should (member '(:start-timer 0.5) effs))))

(ert-deftest branch-review-blame-step-ignores-superseded-results ()
  (let ((ok (branch-review-ok (list (brb--chunk 'uncommitted)))))
    (pcase-let ((`(,s . ,effs) (brb--run `((:refresh 7) (:refresh 7) (:blame-done 1 ,ok 7)))))
      (should (eq (branch-review-blame-state-status s) 'running))
      (should-not (assq :render effs)))
    (pcase-let ((`(,_ . ,effs) (brb--run `((:refresh 7) (:disable) (:blame-done 1 ,ok 7)))))
      (should-not (assq :render effs)))))

(ert-deftest branch-review-blame-step-reports-errors-and-keeps-chunks ()
  (let ((mine (brb--chunk 'uncommitted)))
    (pcase-let ((`(,s . ,effs)
                 (brb--run `((:refresh 1) (:blame-done 1 ,(branch-review-ok (list mine)) 1)
                             (:refresh 2) (:blame-done 2 ,(branch-review-error "boom") 2)))))
      (should (equal (branch-review-blame-state-chunks s) (list mine)))
      (should (member '(:message "boom") effs)))))

(ert-deftest branch-review-blame-step-edits-respect-idle-delay ()
  (should (equal (cdr (brb--run '((:edited)))) '((:start-timer 1.0))))
  (should (null (cdr (brb--run '((:edited)) '(:idle-delay nil :stale-delay 0.5))))))

(ert-deftest branch-review-blame-step-disable-cleans-up ()
  (pcase-let ((`(,s . ,effs) (brb--run '((:refresh 1) (:disable)))))
    (should (eq (branch-review-blame-state-status s) 'idle))
    (should (equal (last effs 3) '((:cancel-timer) (:cancel-blame) (:clear))))))

(ert-deftest branch-review-blame-render-specs-shape ()
  (let* ((commit (branch-review-commit-create :rev (make-string 40 ?a) :summary "s"))
         (specs (branch-review-blame-render-specs
                 (list (branch-review-chunk-create :beg 2 :end 3 :origin commit)
                       (branch-review-chunk-create :beg 5 :end 5 :origin 'uncommitted))
                 nil)))
    (should (equal (mapcar (lambda (s) (list (plist-get s :beg) (plist-get s :end)
                                             (plist-get s :face) (plist-get s :heading)))
                           specs)
                   '((2 3 branch-review-blame-changed nil)
                     (5 5 branch-review-blame-uncommitted nil))))))

;;;; Integration with git

(defun brt--git (&rest args)
  (with-temp-buffer
    (unless (zerop (apply #'process-file "git" nil t nil args))
      (error "git %S failed: %s" args (buffer-string)))
    (string-trim (buffer-string))))

(defun brt--write (file content)
  (with-temp-file file (insert content)))

(defun brt--commit (msg)
  (brt--git "add" "-A")
  (brt--git "-c" "user.name=T" "-c" "user.email=t@t" "commit" "-qm" msg))

(defmacro brt-with-repo (&rest body)
  "Run BODY in a repo where main has f = a b c d and branch feat has
commit \"change b\" (b->B) and commit \"add e\" (append e)."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "brt" t)))
          (default-directory dir)
          (process-environment (cons "GIT_CONFIG_GLOBAL=/dev/null"
                                     process-environment)))
     (unwind-protect
         (progn
           (brt--git "init" "-q" "-b" "main")
           (brt--write "f" "a\nb\nc\nd\n")
           (brt--commit "base")
           (brt--git "switch" "-qc" "feat")
           (brt--write "f" "a\nB\nc\nd\n")
           (brt--commit "change b")
           (brt--write "f" "a\nB\nc\nd\ne\n")
           (brt--commit "add e")
           ,@body)
       (dolist (b (buffer-list))
         (when (and (buffer-file-name b)
                    (string-prefix-p dir (buffer-file-name b)))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(defun brt--blame-sync (file base &optional text)
  (let (result)
    (branch-review-git-blame
     default-directory file base
     (or text (with-temp-buffer (insert-file-contents file) (buffer-string)))
     'utf-8 (lambda (r) (setq result r)))
    (while (not result) (accept-process-output nil 0.05))
    result))

(defun brt--summary (chunks)
  "Branch CHUNKS as (BEG END LABEL)."
  (mapcar (lambda (c)
            (list (branch-review-chunk-beg c) (branch-review-chunk-end c)
                  (let ((o (branch-review-chunk-origin c)))
                    (if (symbolp o) o (branch-review-commit-summary o)))))
          (seq-filter #'branch-review-chunk-branch-p chunks)))

(defun brt--wait-for-mode ()
  (let ((deadline (+ (float-time) 5)))
    (while (and (or branch-review-blame--process (null branch-review-blame--overlays))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(ert-deftest branch-review-git-blame-cases ()
  (brt-with-repo
    (should (equal (brt--summary (cdr (brt--blame-sync "f" "main")))
                   '((2 2 "change b") (5 5 "add e"))))
    (should (equal (brt--summary (cdr (brt--blame-sync "f" "main" "new\na\nB\nc\nd\ne\n")))
                   '((1 1 uncommitted) (3 3 "change b") (6 6 "add e"))))
    (should (null (brt--summary (cdr (brt--blame-sync "f" "feat")))))
    (brt--write "new.txt" "x\ny\n")
    (should (equal (brt--summary (cdr (brt--blame-sync "new.txt" "main")))
                   '((1 2 uncommitted))))
    (should (eq (car (brt--blame-sync "f" "no-such-rev")) :error))))

(ert-deftest branch-review-default-base-prefers-candidates-in-order ()
  (brt-with-repo
    (let ((branch-review-base-candidates '("nope" "main")))
      (should (equal (branch-review-default-base) "main")))
    (let ((branch-review-base-candidates '("nope")))
      (should (null (branch-review-base-rev))))
    (should (= (branch-review-git-ahead-count "main") 2))
    (should (= (branch-review-git-ahead-count "feat") 0))
    (should (null (branch-review-git-ahead-count "no-such-rev")))))

(ert-deftest branch-review-default-base-reviews-merged-branch-as-landed ()
  (brt-with-repo
    (brt--git "switch" "-q" "main")
    (let ((before-merge (brt--git "rev-parse" "HEAD")))
      (brt--git "-c" "user.name=T" "-c" "user.email=t@t"
                "merge" "-q" "--no-ff" "-m" "Merge feat" "feat")
      (brt--git "switch" "-q" "feat")
      (let ((branch-review-base-candidates '("main")))
        (should (equal (brt--git "rev-parse" (branch-review-default-base))
                       before-merge))
        (let ((branch-review-use-pre-merge-base nil))
          (should (equal (branch-review-default-base) "main"))))
      ;; On the base branch itself nothing is "merged in".
      (brt--git "switch" "-q" "main")
      (let ((branch-review-base-candidates '("main")))
        (should (equal (branch-review-default-base) "main"))))))

(ert-deftest branch-review-default-base-uses-pullreq-upstream ()
  (brt-with-repo
    (brt--git "branch" "develop" "main")
    (brt--git "branch" "--set-upstream-to=develop" "feat")
    (let ((branch-review-base-candidates '("main")))
      ;; An ordinary branch's upstream is not its base.
      (should (equal (branch-review-default-base) "main"))
      (brt--git "config" "branch.feat.pullRequest" "7")
      ;; Without forge loaded, only git config is consulted.
      (should-not (featurep 'forge))
      (should-not (branch-review-forge-pullreq-info "feat"))
      (should (equal (branch-review-default-base) "develop")))))

(ert-deftest branch-review-default-base-prefers-forge-pullreq ()
  (brt-with-repo
    (brt--git "branch" "develop" "main")
    (brt--git "branch" "retarget" "main")
    (brt--git "branch" "--set-upstream-to=develop" "feat")
    (brt--git "config" "branch.feat.pullRequest" "7")
    (let* ((branch-review-base-candidates '("main"))
           (base-rev (brt--git "rev-parse" "main"))
           (info (cons "retarget" base-rev)))
      (cl-letf (((symbol-function 'branch-review-forge-pullreq-info)
                 (lambda (branch) (should (equal branch "feat")) info)))
        (should (equal (branch-review-default-base) "retarget"))
        ;; Once merged, forge's recorded base commit is used.
        (brt--git "switch" "-q" "retarget")
        (brt--git "-c" "user.name=T" "-c" "user.email=t@t"
                  "merge" "-q" "--no-ff" "-m" "Merge feat" "feat")
        (brt--git "switch" "-q" "feat")
        (should (equal (branch-review-default-base) base-rev))
        ;; A base ref that does not exist locally falls back to upstream.
        (setq info (cons "origin/gone" nil))
        (should (equal (branch-review-default-base) "develop"))))))

(ert-deftest branch-review-blame-mode-map-bindings ()
  (should (keymapp branch-review-blame-mode-map))
  (should (eq (keymap-lookup branch-review-blame-mode-map "C-x v n")
              #'branch-review-blame-next-chunk))
  (should (eq (keymap-lookup branch-review-blame-mode-map "C-x v p")
              #'branch-review-blame-previous-chunk))
  (should (eq (keymap-lookup branch-review-blame-mode-map "C-x v RET")
              #'branch-review-blame-show-commit)))

(ert-deftest branch-review-blame-mode-annotates-and-navigates ()
  (brt-with-repo
    (with-current-buffer (find-file-noselect "f")
      (let* ((branch-review-base "main")
             (updated nil)
             (branch-review-blame-update-functions
              (list (lambda (chunks) (setq updated (length chunks))))))
        (branch-review-blame-mode 1)
        (brt--wait-for-mode)
        (should (equal updated 2))
        (should-not buffer-read-only)
        (goto-char (point-min))
        (should-not (branch-review-blame-chunk-at))
        (branch-review-blame-next-chunk)
        (should (= (line-number-at-pos) 2))
        (should (equal (branch-review-chunk-description (branch-review-blame-chunk-at))
                       (branch-review-chunk-description (car (branch-review-blame-chunks)))))
        (branch-review-blame-next-chunk)
        (should (= (line-number-at-pos) 5))
        (should-error (branch-review-blame-next-chunk) :type 'user-error)
        (branch-review-blame-previous-chunk)
        (should (= (line-number-at-pos) 2))
        (branch-review-blame-mode -1)
        (should (null (overlays-in (point-min) (point-max))))))))

(ert-deftest branch-review-blame-mode-refreshes-after-save-and-commit ()
  (brt-with-repo
    (with-current-buffer (find-file-noselect "f")
      (let ((branch-review-base "main")
            (branch-review-blame-idle-delay nil))
        (branch-review-blame-mode 1)
        (brt--wait-for-mode)
        (goto-char (point-min))
        (insert "z\n")
        (save-buffer)
        (brt--wait-for-mode)
        (should (equal (brt--summary (branch-review-blame-chunks))
                       '((1 1 uncommitted) (3 3 "change b") (6 6 "add e"))))
        (brt--commit "add z")
        (revert-buffer t t)
        (brt--wait-for-mode)
        (should (equal (mapcar #'caddr (brt--summary (branch-review-blame-chunks)))
                       '("add z" "change b" "add e")))))))

(ert-deftest branch-review-blame-mode-requires-base ()
  (brt-with-repo
    (with-current-buffer (find-file-noselect "f")
      (let ((branch-review-base-candidates '("nope")))
        (should-error (branch-review-blame-mode 1) :type 'user-error)
        (should-not branch-review-blame-mode)))))

(provide 'branch-review-blame-test)
;;; branch-review-blame-test.el ends here
