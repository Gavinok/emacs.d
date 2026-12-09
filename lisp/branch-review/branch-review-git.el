;;; branch-review-git.el --- Git effects for branch-review  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools

;;; Commentary:

;; The effectful edge of branch-review: resolving the base revision
;; and running git.  Interpretation of git's output is delegated to the
;; pure functions in `branch-review-core'.

;;; Code:

(require 'branch-review-core)
(require 'project)

(defcustom branch-review-base nil
  "Base revision the current branch is compared against.
When nil, `branch-review-base-function' picks one.  Safe as a
directory-local variable, e.g.
  ((nil . ((branch-review-base . \"origin/develop\"))))"
  :type '(choice (const :tag "Automatic" nil) string)
  :safe #'string-or-null-p
  :local t
  :group 'branch-review)

(defcustom branch-review-base-function #'branch-review-default-base
  "Function of no arguments returning the base revision, or nil.
Called with `default-directory' inside the repository."
  :type 'function
  :group 'branch-review)

(defcustom branch-review-base-candidates
  '("origin/HEAD" "origin/main" "origin/master" "main" "master")
  "Revisions tried in order by `branch-review-default-base'."
  :type '(repeat string)
  :group 'branch-review)

(defcustom branch-review-use-pre-merge-base t
  "Whether to review an already merged branch as it landed.
When HEAD has no commits beyond the base because a merge commit
brought it in, compare against that merge's first parent instead."
  :type 'boolean
  :group 'branch-review)

(defvar branch-review-base-changed-hook nil
  "Hook run in each affected buffer after `branch-review-set-base'.")

(defun branch-review-git-string (&rest args)
  "Run git with ARGS and return its trimmed stdout, or nil on failure.
Uses `process-file', so it respects a remote `default-directory'."
  (with-temp-buffer
    (when (zerop (apply #'process-file "git" nil '(t nil) nil args))
      (string-trim (buffer-string)))))

(defun branch-review-git-ahead-count (base)
  "Return how many commits HEAD has beyond BASE, or nil on failure."
  (when-let* ((count (branch-review-git-string "rev-list" "--count"
                                               (concat base "..HEAD"))))
    (string-to-number count)))

(defun branch-review-git-pre-merge-base (base)
  "Return the revision of BASE just before it merged HEAD, or nil.
That is the first parent of the oldest merge in BASE whose second
side brought in HEAD."
  (seq-some (lambda (merge)
              (let ((parent (concat merge "^1")))
                (unless (branch-review-git-string
                         "merge-base" "--is-ancestor" "HEAD" parent)
                  parent)))
            (split-string (or (branch-review-git-string
                               "rev-list" "--ancestry-path" "--merges"
                               "--reverse" (concat "HEAD.." base))
                              "")
                          "\n" t)))

(defun branch-review-git-rev-p (rev)
  "Return non-nil if REV names a commit."
  (branch-review-git-string "rev-parse" "--verify" "--quiet"
                            (concat rev "^{commit}")))

(declare-function eieio-oref "eieio-core")
(declare-function forge-get-pullreq "forge-pullreq")
(declare-function forge--get-remote "forge-repo")

(defun branch-review-forge-pullreq-info (branch)
  "Return (BASE-REF . BASE-REV) of BRANCH's pull request per forge, or nil.
BASE-REF is qualified with forge's remote.  Nil unless forge is
loaded and knows the pull request."
  (when (featurep 'forge)
    (ignore-errors
      (when-let* ((pullreq (forge-get-pullreq :branch branch))
                  (ref (eieio-oref pullreq 'base-ref)))
        (cons (concat (forge--get-remote) "/" ref)
              (eieio-oref pullreq 'base-rev))))))

(defun branch-review-pullreq-base ()
  "Return the base of the pull request checked out at HEAD, or nil.
Only applies to branches checked out with forge, which records the
pull request in git config.  Prefers what forge's database says the
base is (it follows retargeted pull requests and knows the base of
merged ones), falling back to the branch's upstream, which forge
sets to the base when checking out."
  (when-let* ((branch (branch-review-git-string "symbolic-ref" "--short" "-q" "HEAD"))
              ((branch-review-git-string
                "config" (format "branch.%s.pullRequest" branch))))
    (let ((info (branch-review-forge-pullreq-info branch)))
      (or (and info
               (branch-review-git-rev-p (car info))
               (if (and (eql 0 (branch-review-git-ahead-count (car info)))
                        (cdr info)
                        (branch-review-git-rev-p (cdr info)))
                   (cdr info)
                 (car info)))
          (and (branch-review-git-rev-p "@{upstream}")
               (branch-review-git-string "rev-parse" "--abbrev-ref" "@{upstream}"))))))

(defun branch-review-default-base ()
  "Return the base revision for HEAD.
That is the pull request's base (see `branch-review-pullreq-base'),
else the first of `branch-review-base-candidates' that exists.  See
`branch-review-use-pre-merge-base' for merged branches."
  (when-let* ((base (or (branch-review-pullreq-base)
                        (seq-some
                         (lambda (rev)
                           (and (branch-review-git-rev-p rev)
                                (if (equal rev "origin/HEAD")
                                    (branch-review-git-string "rev-parse" "--abbrev-ref" rev)
                                  rev)))
                         branch-review-base-candidates))))
    (or (and branch-review-use-pre-merge-base
             (eql 0 (branch-review-git-ahead-count base))
             (branch-review-git-pre-merge-base base))
        base)))

(defun branch-review-base-rev ()
  "Return the base revision for the current buffer, or nil if none."
  (or branch-review-base (funcall branch-review-base-function)))

;;;###autoload
(defun branch-review-set-base (rev &optional project-wide)
  "Use REV as the base revision in the current buffer.
REV nil or empty means choose automatically again.  With prefix
argument PROJECT-WIDE, set it in every buffer of the current project."
  (interactive
   (let ((suggested (delete-dups
                     (delq nil (list (let ((branch-review-base nil))
                                       (branch-review-base-rev))
                                     (seq-some #'branch-review-git-pre-merge-base
                                               branch-review-base-candidates))))))
     (list (completing-read
            (format "Base revision (empty for automatic%s): "
                    (if branch-review-base (format ", now %s" branch-review-base) ""))
            (append suggested
                    (process-lines "git" "for-each-ref" "--format=%(refname:short)"
                                   "refs/heads" "refs/remotes")))
           current-prefix-arg)))
  (let ((rev (and rev (not (string-empty-p rev)) rev)))
    (dolist (buf (if-let* ((project-wide)
                           (project (project-current)))
                     (project-buffers project)
                   (list (current-buffer))))
      (with-current-buffer buf
        (setq-local branch-review-base rev)
        (run-hooks 'branch-review-base-changed-hook)))))

(defun branch-review-git-blame (dir file base text coding callback)
  "Blame TEXT as the contents of FILE in DIR against BASE.
Only commits in BASE..HEAD are attributed; older lines are `base'.
TEXT is encoded with CODING.  Asynchronously call CALLBACK with a
result (see `branch-review-classify-blame').  Return the process;
`branch-review-git-cancel' stops it without calling CALLBACK."
  (let* ((default-directory dir)
         (process-environment (cons "LC_ALL=C" process-environment))
         (out (generate-new-buffer " *branch-review-blame*"))
         (err (generate-new-buffer " *branch-review-blame-stderr*"))
         (line-count (branch-review-line-count text))
         (proc
          (make-process
           :name "branch-review-blame"
           :buffer out
           :stderr err
           :command (list "git" "--no-pager" "blame" "--porcelain"
                          "--contents" "-" (concat base "..") "--" file)
           :connection-type 'pipe
           :noquery t
           :file-handler t
           :sentinel
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal))
               (unwind-protect
                   (unless (process-get proc 'branch-review-cancelled)
                     (when-let* ((stderr-proc (get-buffer-process err)))
                       (accept-process-output stderr-proc 0.2))
                     (funcall callback
                              (branch-review-classify-blame
                               (process-exit-status proc)
                               (with-current-buffer out (buffer-string))
                               (with-current-buffer err (buffer-string))
                               line-count)))
                 (kill-buffer out)
                 (kill-buffer err)))))))
    (set-process-coding-system proc 'utf-8 coding)
    (process-send-string proc text)
    (process-send-eof proc)
    proc))

(defun branch-review-git-cancel (process)
  "Stop PROCESS from `branch-review-git-blame' without its callback."
  (when (process-live-p process)
    (process-put process 'branch-review-cancelled t)
    (delete-process process)))

(provide 'branch-review-git)
;;; branch-review-git.el ends here
