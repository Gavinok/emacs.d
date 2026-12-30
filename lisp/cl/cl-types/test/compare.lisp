;;;; compare.lisp: run test/cases.lisp through SBCL's compiler at safety 3
;;;; and through cl-types, and write a head-to-head report.
;;;;
;;;;   ccl --batch --load test/compare.lisp        ; writes test/out/ccl.sexp
;;;;   ecl --load test/compare.lisp, miser -l test/compare.lisp   ; likewise
;;;;   sbcl --non-interactive --load test/compare.lisp
;;;;       ; writes test/out/sbcl.sexp and test/out/sbcl-compiler.sexp, then
;;;;       ; test/COMPARISON.md from every .sexp there
;;;;
;;;; SBCL's positions come from its compiler error context, the same way
;;;; SLY's SBCL backend finds them: the source path of the form a condition
;;;; is about, followed into the forms our reader read, so both sides are
;;;; measured against the same text.  That part is SBCL internals, used by
;;;; this script only.

(defpackage #:cl-types/compare (:use #:cl))
(in-package #:cl-types/compare)

(defvar *here* (directory-namestring (or *load-truename* *compile-file-truename*)))
(load (merge-pathnames "../load.lisp" *here*))

(defvar *cases* (merge-pathnames "cases.lisp" *here*))
(defvar *out* (merge-pathnames "out/" *here*))
(ensure-directories-exist *out*)

(defun text () (cl-types::read-file-text *cases*))

(defun case-name (items pos)
  "The name of the case whose top-level form holds POS."
  (let ((it (find-if (lambda (it) (and (<= (second it) pos) (< pos (third it)))) items)))
    (when it
      (let ((f (first it)))
        (string-downcase
         (if (and (consp f) (consp (cdr f)) (symbolp (second f)))
             (symbol-name (second f))
             (format nil "form at ~d" (second it))))))))

(defun ours (client label)
  (let ((text (text)))
    (multiple-value-bind (items problems map) (cl-types:read-source text)
      (declare (ignore problems))
      (unwind-protect
           (let ((diags (cl-types:check-items items map text :client client)))
             (list label
                   (mapcar (lambda (d)
                             (list :case (case-name items (cl-types:diagnostic-start d))
                                   :severity (string-downcase (symbol-name (cl-types:diagnostic-severity d)))
                                   :start (cl-types:diagnostic-start d) :end (cl-types:diagnostic-end d)
                                   :span (subseq text (cl-types:diagnostic-start d) (cl-types:diagnostic-end d))
                                   :message (cl-types:diagnostic-message d)))
                           diags)))
        nil))))

(defun write-sexp (name data)
  (with-open-file (s (merge-pathnames name *out*) :direction :output :if-exists :supersede)
    (with-standard-io-syntax (let ((*print-readably* nil)) (prin1 data s)))))

;;; SBCL's compiler at safety 3

#+sbcl
(defun follow-path (form path)
  "The subform of FORM at the source PATH (indices into successive lists), and its parent."
  (let ((parent nil))
    (dolist (i path (values form parent))
      (if (and (listp form) (< i (length form)))
          (setf parent form form (nth i form))
          (return (values form parent))))))

#+sbcl
(defun sbcl-compiler ()
  (let* ((text (text)) (results '()))
    (multiple-value-bind (items problems map) (cl-types:read-source text)
      (declare (ignore problems))
      (flet ((note (c severity)
               (let* ((ctx (sb-c::find-error-context nil))
                      (path (and ctx (typep ctx 'sb-c::compiler-error-context)
                                 (reverse (sb-c::compiler-error-context-original-source-path ctx))))
                      (tlf (first path))
                      (item (and tlf (nth tlf items)))
                      (range (and item
                                  (multiple-value-bind (form parent) (follow-path (first item) (rest path))
                                    (cl-types::form-range form parent map text))))
                      (msg (let ((*print-pretty* nil))
                             (remove #\Newline (handler-case (princ-to-string c) (error () "?"))))))
                 (push (list :case (if range (case-name items (car range)) "compilation unit")
                             :severity severity
                             :start (car range) :end (cdr range)
                             :span (and range (subseq text (car range) (cdr range)))
                             :message (string-trim " " msg))
                       results))))
        (proclaim '(optimize (safety 3) (debug 2) (speed 0)))
        (let ((fasl (merge-pathnames "cases.fasl" *out*)))
          (handler-bind ((sb-ext:compiler-note (lambda (c) (note c "note") (muffle-warning c)))
                         (style-warning (lambda (c) (note c "style-warning") (muffle-warning c)))
                         (warning (lambda (c) (note c "warning") (muffle-warning c))))
            (let ((*error-output* (make-broadcast-stream)))
              (handler-case (compile-file *cases* :output-file fasl)
                (error (e) (format t "~&compile-file failed: ~a~%" e)))))
          (ignore-errors (delete-file fasl)))
        nil
        (list "SBCL compile-file, safety 3" (nreverse results))))))

;;; The report

(defun read-sexp (name)
  (let ((p (merge-pathnames name *out*)))
    (when (probe-file p) (with-open-file (s p) (with-standard-io-syntax (read s))))))

(defun case-names ()
  (let ((text (text)))
    (multiple-value-bind (items) (cl-types:read-source text)
      (prog1 (remove-duplicates
              (remove nil (mapcar (lambda (it)
                                    (let ((f (first it)))
                                      (and (consp f) (member (car f) '(defun defvar defmethod))
                                           (string-downcase (symbol-name (second f))))))
                                  items))
              :test #'string= :from-end t)
        nil))))

(defun cell (entries)
  (if (null entries)
      "—"
      (format nil "~{~a~^<br>~}"
              (mapcar (lambda (e)
                        (format nil "**~a** `~a`: ~a" (getf e :severity)
                                (substitute #\Space #\Newline (or (getf e :span) "?"))
                                (substitute #\/ #\| (getf e :message))))
                      entries))))

(defun type-severity-p (e)
  (member (getf e :severity) '("warning" "type-error" "type-warning") :test #'string=))

(defun write-report (runs)
  (let ((names (case-names))
        (sbcl (find "SBCL compile-file, safety 3" runs :key #'first :test #'string=)))
    (with-open-file (s (merge-pathnames "../COMPARISON.md" *out*) :direction :output :if-exists :supersede)
      (format s "# cl-types against SBCL's compiler at safety 3~%~%")
      (format s "Generated by test/compare.lisp from test/cases.lisp. Each cell lists what that ~
checker reported for the case: severity, the text it points at, and its message. ~
SBCL rows come from `compile-file` with `(optimize (safety 3))`; its full WARNINGs ~
are the ones that mean a call fails every time, like cl-types' type-error. SBCL's ~
compiler notes (\"deleting unreachable code\", which follows each of those warnings) ~
are left out. SBCL points at the whole call; cl-types points at the argument, so a ~
match is cl-types pointing inside SBCL's span.~%~%")
      ;; summary
      (format s "## Summary~%~%| Checker | Cases flagged | Cases where it points inside the form SBCL's full WARNING points at |~%|---|---|---|~%")
      (dolist (r runs)
        (let* ((flagged (remove-duplicates (mapcar (lambda (e) (getf e :case)) (remove-if-not #'type-severity-p (second r)))
                                           :test #'equal))
               (same (remove-duplicates
                      (loop for e in (second r)
                            when (and (type-severity-p e)
                                      (find-if (lambda (x) (and (string= (getf x :severity) "warning")
                                                                (equal (getf x :case) (getf e :case))
                                                                (getf x :start) (getf e :start)
                                                                (<= (getf x :start) (getf e :start))
                                                                (<= (getf e :end) (getf x :end))))
                                               (second sbcl)))
                              collect (getf e :case))
                      :test #'equal)))
          (format s "| ~a | ~d of ~d | ~d |~%" (first r) (length flagged) (length names) (length same))))
      (format s "~%## Per case~%~%| Case |~{ ~a |~}~%|---|~{~a~}~%" (mapcar #'first runs)
              (make-list (length runs) :initial-element "---|"))
      (dolist (n (append names '("compilation unit")))
        (let ((cells (mapcar (lambda (r)
                               (cell (remove-if-not (lambda (e) (and (equal (getf e :case) n)
                                                                     (not (string= (getf e :severity) "note"))))
                                                    (second r))))
                             runs)))
          (format s "| ~a |~{ ~a |~}~%" n cells))))))

#+sbcl
(progn
  (write-sexp "sbcl-compiler.sexp" (sbcl-compiler))
  (write-sexp "sbcl.sexp" (ours (make-instance 'cl-types::sbcl-client) "cl-types, SBCL client"))
  (write-sexp "portable.sexp" (ours (make-instance 'cl-types:portable-client) "cl-types, portable client (on SBCL)"))
  (write-report (remove nil (mapcar #'read-sexp '("sbcl-compiler.sexp" "sbcl.sexp" "portable.sexp" "ccl.sexp" "ecl.sexp" "miser.sexp"))))
  (format t "~&Wrote ~a~%" (merge-pathnames "../COMPARISON.md" *out*)))

#+ccl
(progn
  (write-sexp "ccl.sexp" (ours (make-instance 'cl-types::ccl-client) "cl-types, CCL client"))
  (format t "~&Wrote ~a~%" (merge-pathnames "ccl.sexp" *out*)))

#+ecl
(progn
  (write-sexp "ecl.sexp" (ours (make-instance 'cl-types:ecl-client) "cl-types, ECL client"))
  (format t "~&Wrote ~a~%" (merge-pathnames "ecl.sexp" *out*)))

#+miser
(progn
  (write-sexp "miser.sexp" (ours (make-instance 'cl-types:miser-client) "cl-types, Miser client"))
  (format t "~&Wrote ~a~%" (merge-pathnames "miser.sexp" *out*)))
