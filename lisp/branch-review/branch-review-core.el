;;; branch-review-core.el --- Pure data and logic for branch-review  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools

;;; Commentary:

;; The pure core of branch-review: data types and functions without
;; side effects.  Nothing here touches processes, files, timers,
;; overlays or user options, so it can be tested with plain values.
;;
;; Types:
;;
;;   commit  = (rev summary author time)
;;   origin  = `base' | `uncommitted' | commit
;;   chunk   = (beg end origin)      ; 1-based inclusive line range
;;   result  = (:ok . VALUE) | (:error . MESSAGE)
;;
;; Commits are shared between chunks, so origins compare with `eq'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup branch-review nil
  "Review the changes on a branch."
  :group 'vc
  :prefix "branch-review-")

;;;; Types

(cl-defstruct (branch-review-commit
               (:constructor branch-review-commit-create)
               (:copier nil))
  "A commit on the branch under review."
  rev summary author time)

(cl-defstruct (branch-review-chunk
               (:constructor branch-review-chunk-create)
               (:copier nil))
  "Lines BEG..END (1-based, inclusive) sharing one ORIGIN.
ORIGIN is the symbol `base', the symbol `uncommitted', or a
`branch-review-commit'."
  beg end origin)

(defun branch-review-chunk-branch-p (chunk)
  "Return non-nil if CHUNK was changed on the branch."
  (not (eq (branch-review-chunk-origin chunk) 'base)))

(defun branch-review-chunk-uncommitted-p (chunk)
  "Return non-nil if CHUNK has not been committed yet."
  (eq (branch-review-chunk-origin chunk) 'uncommitted))

(defun branch-review-chunk-commit (chunk)
  "Return CHUNK's `branch-review-commit', or nil."
  (let ((origin (branch-review-chunk-origin chunk)))
    (and (branch-review-commit-p origin) origin)))

(defun branch-review-ok (value)
  "Return a successful result holding VALUE."
  (cons :ok value))

(defun branch-review-error (message)
  "Return a failed result holding MESSAGE."
  (cons :error message))

;;;; Functions

(defun branch-review-line-count (text)
  "Return the number of lines in TEXT as git counts them."
  (let ((newlines (cl-count ?\n text)))
    (if (or (string-empty-p text) (string-suffix-p "\n" text))
        newlines
      (1+ newlines))))

(defun branch-review--porcelain-lines (porcelain)
  "Read `git blame --porcelain' output PORCELAIN.
Return (PROPS . LINE-REVS): a hash of rev to header plist, and an
alist of (LINE . REV) for every line."
  (let ((props (make-hash-table :test #'equal))
        (line-revs nil))
    (with-temp-buffer
      (insert porcelain)
      (goto-char (point-min))
      (while (looking-at "\\([0-9a-f]\\{40,\\}\\) [0-9]+ \\([0-9]+\\)")
        (let ((rev (match-string 1))
              (line (string-to-number (match-string 2))))
          (forward-line)
          (while (not (or (eobp) (eq (char-after) ?\t)))
            (when (looking-at "\\([^ \n]+\\)\\(?: \\(.*\\)\\)?$")
              (let ((value (match-string 2))
                    (key (pcase (match-string 1)
                           ("summary" :summary)
                           ("author" :author)
                           ("author-time" :time)
                           ("boundary" :boundary))))
                (when key
                  (puthash rev
                           (plist-put (gethash rev props) key
                                      (pcase key
                                        (:time (string-to-number value))
                                        (:boundary t)
                                        (_ value)))
                           props))))
            (forward-line))
          (forward-line)                ; the "\t<content>" line
          (push (cons line rev) line-revs))))
    (cons props line-revs)))

(defun branch-review--origin (rev props)
  "Return the origin for REV given its header PROPS."
  (cond ((plist-get props :boundary) 'base)
        ((string-match-p "\\`0+\\'" rev) 'uncommitted)
        (t (branch-review-commit-create
            :rev rev
            :summary (plist-get props :summary)
            :author (plist-get props :author)
            :time (plist-get props :time)))))

(defun branch-review-group-lines (line-origins)
  "Merge LINE-ORIGINS, an alist of (LINE . ORIGIN), into chunks.
Consecutive lines with an `eq' origin form one chunk."
  (nreverse
   (seq-reduce
    (lambda (acc line-origin)
      (pcase-let ((`(,line . ,origin) line-origin)
                  (prev (car acc)))
        (if (and prev
                 (eq (branch-review-chunk-origin prev) origin)
                 (= (1+ (branch-review-chunk-end prev)) line))
            (cons (branch-review-chunk-create
                   :beg (branch-review-chunk-beg prev) :end line :origin origin)
                  (cdr acc))
          (cons (branch-review-chunk-create :beg line :end line :origin origin)
                acc))))
    (sort line-origins (lambda (a b) (< (car a) (car b))))
    nil)))

(defun branch-review-parse-porcelain (porcelain)
  "Parse `git blame --porcelain' output PORCELAIN into chunks.
The chunks are ordered by line and cover every blamed line."
  (pcase-let* ((`(,props . ,line-revs) (branch-review--porcelain-lines porcelain))
               (origins (make-hash-table :test #'equal)))
    (maphash (lambda (rev p) (puthash rev (branch-review--origin rev p) origins))
             props)
    (branch-review-group-lines
     (mapcar (lambda (lr) (cons (car lr) (gethash (cdr lr) origins)))
             line-revs))))

(defun branch-review-classify-blame (exit stdout stderr line-count)
  "Turn a finished `git blame' into a result.
EXIT is the exit status, STDOUT and STDERR its output (in the C
locale) and LINE-COUNT the number of lines blamed.  A file missing
from HEAD is entirely uncommitted."
  (cond
   ((eql exit 0)
    (branch-review-ok (branch-review-parse-porcelain stdout)))
   ((string-match-p "no such path .* in HEAD" stderr)
    (branch-review-ok
     (and (> line-count 0)
          (list (branch-review-chunk-create
                 :beg 1 :end line-count :origin 'uncommitted)))))
   (t
    (let ((message (string-trim stderr)))
      (branch-review-error
       (if (string-empty-p message)
           (format "git blame exited with %s" exit)
         message))))))

(defun branch-review-chunk-description (chunk)
  "Return a one-line description of CHUNK's origin."
  (pcase (branch-review-chunk-origin chunk)
    ('base "base")
    ('uncommitted "uncommitted")
    ((cl-struct branch-review-commit rev summary author time)
     (format "%s %s (%s%s)" (substring rev 0 8) (or summary "")
             (or author "?")
             (if time (format-time-string ", %F" time) "")))))

(provide 'branch-review-core)
;;; branch-review-core.el ends here
