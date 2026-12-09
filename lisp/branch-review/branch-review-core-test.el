;;; branch-review-core-test.el --- Tests for branch-review-core  -*- lexical-binding: t; -*-

;; Pure tests: no git, no processes, no buffers beyond the parser's own.

;;; Code:

(require 'ert)
(require 'branch-review-core)

(defun brc--rev (c) (make-string 40 c))

(defun brc--porcelain (line-revs boundary)
  "Render LINE-REVS, a list of revs (one per line), as porcelain.
Revs in BOUNDARY are marked as boundary commits."
  (let ((seen nil))
    (mapconcat
     (lambda (i-rev)
       (pcase-let ((`(,i . ,rev) i-rev))
         (concat
          (format "%s %d %d 1\n" rev i i)
          (unless (member rev seen)
            (push rev seen)
            (concat (format "author A-%s\nauthor-time 100\nsummary S-%s\n"
                            (substring rev 0 1) (substring rev 0 1))
                    (if (member rev boundary) "boundary\n" "")
                    (format "previous %s f\n" (brc--rev ?f))))
          "filename f\n"
          (format "\tline %d\n" i))))
     (seq-map-indexed (lambda (rev i) (cons (1+ i) rev)) line-revs)
     "")))

(defun brc--label (origin)
  (if (symbolp origin) origin (branch-review-commit-summary origin)))

(defun brc--expand (chunks)
  "Expand CHUNKS back into one label per line."
  (mapcan (lambda (c)
            (make-list (1+ (- (branch-review-chunk-end c) (branch-review-chunk-beg c)))
                       (brc--label (branch-review-chunk-origin c))))
          chunks))

(ert-deftest branch-review-parse-groups-and-classifies ()
  (let* ((a (brc--rev ?a)) (b (brc--rev ?b)) (z (brc--rev ?0))
         (chunks (branch-review-parse-porcelain
                  (brc--porcelain (list a b b z a a) (list a)))))
    (should (equal (mapcar (lambda (c) (list (branch-review-chunk-beg c)
                                             (branch-review-chunk-end c)
                                             (brc--label (branch-review-chunk-origin c))))
                           chunks)
                   '((1 1 base) (2 3 "S-b") (4 4 uncommitted) (5 6 base))))
    (let ((commit (branch-review-chunk-commit (nth 1 chunks))))
      (should (equal (branch-review-commit-author commit) "A-b"))
      (should (equal (branch-review-commit-time commit) 100)))))

(ert-deftest branch-review-parse-shares-commits ()
  (let* ((a (brc--rev ?a)) (b (brc--rev ?b))
         (chunks (branch-review-parse-porcelain (brc--porcelain (list a b a) nil))))
    (should (eq (branch-review-chunk-origin (nth 0 chunks))
                (branch-review-chunk-origin (nth 2 chunks))))))

(ert-deftest branch-review-parse-round-trips-random-blames ()
  "Parsing loses nothing and chunks tile the file without gaps."
  (random "branch-review")
  (let ((revs (list (brc--rev ?a) (brc--rev ?b) (brc--rev ?c) (brc--rev ?0))))
    (dotimes (_ 200)
      (let* ((n (random 30))
             (line-revs (cl-loop repeat n collect (nth (random 4) revs)))
             (boundary (list (brc--rev ?c)))
             (chunks (branch-review-parse-porcelain (brc--porcelain line-revs boundary))))
        (should (equal (brc--expand chunks)
                       (mapcar (lambda (r)
                                 (cond ((member r boundary) 'base)
                                       ((equal r (brc--rev ?0)) 'uncommitted)
                                       (t (concat "S-" (substring r 0 1)))))
                               line-revs)))
        (cl-loop for (x y) on chunks while y
                 do (should (= (1+ (branch-review-chunk-end x)) (branch-review-chunk-beg y)))
                 do (should-not (eq (branch-review-chunk-origin x)
                                    (branch-review-chunk-origin y))))))))

(ert-deftest branch-review-parse-empty ()
  (should (null (branch-review-parse-porcelain ""))))

(ert-deftest branch-review-classify-blame-cases ()
  (should (equal (branch-review-classify-blame 0 "" "" 0) '(:ok)))
  (pcase (branch-review-classify-blame
          128 "" "fatal: no such path 'n.txt' in HEAD\n" 3)
    (`(:ok ,chunk)
     (should (equal (list (branch-review-chunk-beg chunk) (branch-review-chunk-end chunk)
                          (branch-review-chunk-origin chunk))
                    '(1 3 uncommitted))))
    (other (ert-fail other)))
  (should (equal (branch-review-classify-blame 128 "" "fatal: no such path 'n' in HEAD" 0)
                 '(:ok)))
  (should (equal (branch-review-classify-blame 128 "" "fatal: bad revision\n" 3)
                 '(:error . "fatal: bad revision")))
  (should (equal (branch-review-classify-blame 1 "" "" 3)
                 '(:error . "git blame exited with 1"))))

(ert-deftest branch-review-line-count-cases ()
  (should (= (branch-review-line-count "") 0))
  (should (= (branch-review-line-count "a") 1))
  (should (= (branch-review-line-count "a\n") 1))
  (should (= (branch-review-line-count "a\nb") 2)))

;;; branch-review-core-test.el ends here
