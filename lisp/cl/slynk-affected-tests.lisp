;;;; slynk-affected-tests.lisp --- the Lisp side of sly-affected-tests.el (SBCL only)
;;;;
;;;; Finds the tests that the definitions changed since the last run can reach, and
;;;; runs only those.  Two sources of "test T reaches definition D":
;;;;
;;;;   * SBCL's cross-reference data (who-calls, who-macroexpands, who-references,
;;;;     who-specializes), walked backwards from D until it reaches test bodies.
;;;;     It sees what the compiler saw: macros, inline functions, special
;;;;     variables, structure accessors, #'f arguments.
;;;;
;;;;   * A recording run: every test runs once with the watched packages' functions
;;;;     encapsulated, so we learn what it really called.  It sees what the
;;;;     compiler could not: FUNCALL of a computed name, functions kept in tables,
;;;;     and exactly which method of a generic function a test reached.
;;;;
;;;; "Changed" means the definition's code object is new AND its source text
;;;; differs from what it was at the last run, so C-c C-k of a file only counts the
;;;; forms that actually changed.
;;;;
;;;; Test frameworks plug in through a small adapter (FRAMEWORK below).  FiveAM is
;;;; the only one so far.  FiveAM need not be loaded when this file is compiled.

(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-introspect))

(defpackage #:slynk-affected-tests
  (:use #:cl)
  (:export #:plan #:execute #:run-all #:status #:forget
           #:*extra-packages* #:framework #:*framework*))
(in-package #:slynk-affected-tests)

(defvar *lock* (sb-thread:make-mutex :name "slynk-affected-tests")
  "Held while planning or running, so two requests never interleave.")

(defmacro ignoring ((&rest conditions) &body body)
  "Evaluate BODY, returning NIL if it signals one of CONDITIONS."
  `(handler-case (progn ,@body)
     ((or ,@conditions) () nil)))

(defun sname (object)
  "OBJECT printed so it reads back the same in any package."
  (let ((*package* (find-package "KEYWORD")) (*print-case* :upcase)
        (*print-pretty* nil) (*print-circle* nil) (*print-readably* nil))
    (prin1-to-string object)))

(defun read-name (string)
  "The symbol that SNAME printed as STRING, or NIL if it can't be read."
  (let ((*package* (find-package "KEYWORD")) (*read-eval* nil))
    (let ((object (ignoring (reader-error package-error end-of-file)
                            (read-from-string string))))
      (and (symbolp object) object))))

;;; ------------------------------------------------------------------ adapters

(defclass framework () ())
(defgeneric framework-loaded-p (fw))
(defgeneric all-tests (fw) (:documentation "Names of every test this framework knows."))
(defgeneric test-package (fw name) (:documentation "The package a test was defined in."))
(defgeneric test-body (fw name) (:documentation "An object that changes when the test is redefined."))
(defgeneric test-source (fw name)
  (:documentation "The sb-introspect definition source of a test, or NIL."))
(defgeneric run-one (fw name)
  (:documentation "Run one test.  Return :PASSED, :FAILED or :ERROR, and a list of reason strings."))
(defgeneric test-from-caller (fw xref-name)
  (:documentation "The test whose compiled body is the xref caller XREF-NAME, or NIL."))

(defclass fiveam (framework) ())

(defun fiv (name) (find-symbol name "IT.BESE.FIVEAM"))
(defun fiv-call (name &rest args) (apply (fiv name) args))

(defun fiveam-test-names ()
  (let ((fn (fiv "TEST-NAMES")) (table (fiv "*TEST*")))
    (cond ((and fn (fboundp fn)) (funcall fn))
          ((and table (boundp table) (hash-table-p (symbol-value table)))
           (loop for k being the hash-keys of (symbol-value table) collect k)))))

(defmethod framework-loaded-p ((fw fiveam)) (and (find-package "IT.BESE.FIVEAM") t))

(defmethod all-tests ((fw fiveam))
  (let ((out '()))
    (dolist (name (fiveam-test-names) (nreverse out))
      (let ((obj (fiv-call "GET-TEST" name)))
        (when (and (typep obj (fiv "TEST-CASE")) (symbolp name) (not (system-symbol-p name)))
          (push name out))))))

(defmethod test-package ((fw fiveam) name) (symbol-package name))

(defmethod test-body ((fw fiveam) name)
  (let ((obj (fiv-call "GET-TEST" name)))
    (and obj (slot-value obj (fiv "TEST-LAMBDA")))))

(defmethod run-one ((fw fiveam) name)
  (let ((results (let ((vars '(*standard-output*)) (vals (list (make-broadcast-stream))))
                   (loop for (var val) in `((,(fiv "*TEST-DRIBBLE*") ,(make-broadcast-stream))
                                            (,(fiv "*ON-ERROR*") nil)
                                            (,(fiv "*ON-FAILURE*") nil))
                         when var do (push var vars) (push val vals))
                   (progv vars vals (fiv-call "RUN" name))))
        (status :passed) (reasons '()))
    (dolist (r results)
      (cond ((typep r (fiv "TEST-PASSED")))
            ((typep r (fiv "TEST-SKIPPED")))
            (t (setf status (if (and (fiv "UNEXPECTED-TEST-FAILURE")
                                     (typep r (fiv "UNEXPECTED-TEST-FAILURE")))
                                :error
                                (if (eq status :error) :error :failed)))
               (push (let ((reason (ignoring (error) (slot-value r (fiv "REASON")))))
                       (squeeze (if reason (princ-to-string reason) (princ-to-string r))))
                     reasons))))
    (when (null results) (setf status :error reasons (list "The test did not run")))
    (values status (nreverse reasons))))

(defmethod test-source ((fw framework) name)
  (first-source name :function))

(defmethod test-source ((fw fiveam) name)
  ;; A FiveAM test is an entry in a table, not a function named NAME, so the
  ;; place to look is the compiled body.
  (let ((body (test-body fw name)))
    (or (and (functionp body) (ignoring (error) (sb-introspect:find-definition-source body)))
        (call-next-method))))

(defmethod test-from-caller ((fw fiveam) xref-name)
  ;; FiveAM compiles a test's body as (LABELS %TEST-name ...).
  (let ((name (if (consp xref-name) (second xref-name) xref-name)))
    (when (and (symbolp name) (> (length (symbol-name name)) 6)
               (string= "%TEST-" (symbol-name name) :end2 6))
      (let ((sym (find-symbol (subseq (symbol-name name) 6) (symbol-package name))))
        (and sym (fiv-call "GET-TEST" sym) sym)))))

(defvar *framework* (make-instance 'fiveam))

;;; ------------------------------------------------------------------ state

(defvar *extra-packages* '() "Package designators to watch besides the ones guessed from the tests.")
(defvar *map* (make-hash-table :test #'equal) "Definition key -> tests that reached it while recording.")
(defvar *recorded* nil "True once a recording run has filled *MAP*.")
(defvar *snapshot* nil "Definition key -> (object . text) at the last run.")
(defvar *current-test* nil)
(defvar *all-tests* '() "Every test the framework knew at the last look.")

(defun forget ()
  "Drop the recorded map and the snapshot, so the next run starts over."
  (clrhash *map*) (setf *recorded* nil *snapshot* nil) t)

;;; ------------------------------------------------------------------ packages

(defun system-package-p (p)
  (let ((n (package-name p)))
    (or (member n '("COMMON-LISP" "KEYWORD" "COMMON-LISP-USER" "ASDF" "UIOP")
                :test #'string=)
        (some (lambda (prefix) (and (>= (length n) (length prefix))
                                    (string= prefix n :end2 (length prefix))))
              '("SB-" "SLYNK" "SWANK" "IT.BESE." "ASDF/" "UIOP/" "QUICKLISP" "QL-"
                "SLYNK-AFFECTED-TESTS")))))

(defun system-symbol-p (s) (let ((p (symbol-package s))) (or (null p) (system-package-p p))))

(defun stem (name)
  "DEMO/TESTS, DEMO.TESTS, DEMO-TESTS, DEMO-TEST -> DEMO."
  (let ((cut (or (position-if (lambda (c) (member c '(#\/ #\.))) name)
                 (search "-TEST" name :from-end t))))
    (if cut (subseq name 0 cut) name)))

(defun watched-packages (tests)
  "Test packages, the packages they use, and packages that share their stem."
  (let ((out '()))
    (flet ((add (p) (when (and p (not (system-package-p p))) (pushnew p out))))
      (dolist (p *extra-packages*) (add (find-package p)))
      (dolist (tp (remove-duplicates (mapcar (lambda (n) (test-package *framework* n)) tests)))
        (add tp)
        (mapc #'add (package-use-list tp))
        (let ((stem (stem (package-name tp))))
          (dolist (p (list-all-packages))
            (when (string= stem (stem (package-name p))) (add p))))))
    out))

;;; ------------------------------------------------------------------ source text

(defvar *file-cache* nil)

(defun file-text (path)
  (let* ((date (ignoring (file-error) (file-write-date path)))
         (hit (assoc path *file-cache* :test #'equal)))
    (if (and hit (eql (second hit) date))
        (third hit)
        (let ((text (ignoring (file-error stream-error)
                              (with-open-file (s path :external-format :utf-8)
                                (let* ((str (make-string (file-length s)))
                                       (n (read-sequence str s)))
                                  (subseq str 0 n))))))
          (push (list path date text) *file-cache*)
          text))))

(defun form-end (text start)
  "Index just past the balanced form that starts at START, scanning strings,
comments, character literals and #| |# without reading."
  (let ((depth 0) (i start) (n (length text)))
    (loop while (< i n) do
      (let ((c (char text i)))
        (cond ((char= c #\;) (loop while (and (< i n) (char/= (char text i) #\Newline)) do (incf i)))
              ((char= c #\") (incf i)
               (loop while (and (< i n) (char/= (char text i) #\"))
                     do (when (char= (char text i) #\\) (incf i)) (incf i))
               (incf i))
              ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\\)) (incf i 3)
               (loop while (and (< i n) (alphanumericp (char text i))) do (incf i)))
              ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
               (let ((e (search "|#" text :start2 (+ i 2)))) (setf i (if e (+ e 2) n))))
              ((char= c #\|) (incf i)
               (loop while (and (< i n) (char/= (char text i) #\|)) do (incf i))
               (incf i))
              ((char= c #\() (incf depth) (incf i))
              ((char= c #\)) (decf depth) (incf i) (when (<= depth 0) (return-from form-end i)))
              (t (incf i)))))
    n))

(defun skip-blank (text i)
  "Skip whitespace and comments from I."
  (let ((n (length text)))
    (loop
      (cond ((>= i n) (return i))
            ((member (char text i) '(#\Space #\Tab #\Newline #\Return #\Page)) (incf i))
            ((char= (char text i) #\;)
             (loop while (and (< i n) (char/= (char text i) #\Newline)) do (incf i)))
            ((and (char= (char text i) #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
             (let ((e (search "|#" text :start2 (+ i 2)))) (setf i (if e (+ e 2) n))))
            (t (return i))))))

(defun datum-end (text i)
  "End of the datum at I: a list, a string, or a token."
  (let ((n (length text)))
    (cond ((>= i n) n)
          ((char= (char text i) #\() (form-end text i))
          ((member (char text i) '(#\' #\` #\,)) (datum-end text (skip-blank text (1+ i))))
          ((char= (char text i) #\")
           (let ((j (1+ i)))
             (loop while (and (< j n) (char/= (char text j) #\"))
                   do (when (char= (char text j) #\\) (incf j)) (incf j))
             (min n (1+ j))))
          ((and (char= (char text i) #\#) (< (1+ i) n) (member (char text (1+ i)) '(#\+ #\-)))
           ;; #+feature form: the feature expression and the form count as one
           (datum-end text (skip-blank text (datum-end text (+ i 2)))))
          ((and (char= (char text i) #\#) (< (1+ i) n) (char= (char text (1+ i)) #\())
           (form-end text (1+ i)))
          (t (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\( #\) #\;)))
                              text :start (1+ i))
                 n)))))

(defun nth-toplevel-start (text n)
  (let ((i (skip-blank text 0)))
    (loop repeat n while (< i (length text))
          do (setf i (skip-blank text (datum-end text i))))
    (and (< i (length text)) i)))

(defun squeeze (s)
  "Collapse whitespace so re-indenting a form doesn't count as a change."
  (with-output-to-string (o)
    (let ((space nil))
      (loop for c across s do
        (if (member c '(#\Space #\Tab #\Newline #\Return #\Page))
            (setf space t)
            (progn (when space (write-char #\Space o)) (setf space nil) (write-char c o)))))))

(defun source-text (source)
  "The text a definition was compiled from, or NIL when we can't know it: the file
was edited since (so its text no longer matches the image) or there is no source."
  (when source
    (let ((plist (sb-introspect:definition-source-plist source))
          (path (sb-introspect:definition-source-pathname source))
          (offset (sb-introspect:definition-source-character-offset source))
          (date (sb-introspect:definition-source-file-write-date source)))
      (cond ((getf plist :emacs-string)
             ;; C-c C-c sends the region to the end of the line, comments included
             (let* ((text (getf plist :emacs-string)) (start (skip-blank text 0)))
               (squeeze (subseq text start (datum-end text start)))))
            ((and path (probe-file path)
                  ;; a recorded date must still match the file; methods record none
                  (or (null date) (eql date (ignoring (file-error) (file-write-date path)))))
             (let* ((text (file-text path))
                    (form-number (first (sb-introspect:definition-source-form-path source)))
                    (start (and text
                                (if offset
                                    (position #\( text :start (min offset (length text)))
                                    (and form-number (nth-toplevel-start text form-number))))))
               (and start (squeeze (subseq text start (datum-end text start))))))))))

(defun first-source (name type)
  (first (ignoring (error) (sb-introspect:find-definition-sources-by-name name type))))

;;; ------------------------------------------------------------------ definitions

(defun specializer-name (s)
  (cond ((typep s 'class) (class-name s))
        ((typep s 'sb-mop:eql-specializer) `(eql ,(sb-mop:eql-specializer-object s)))
        (t s)))

(defun method-key (gf-name m)
  `(method ,gf-name ,@(method-qualifiers m) ,(mapcar #'specializer-name (sb-mop:method-specializers m))))

(defun inline-p (name) (eq (sb-int:info :function :inlinep name) 'inline))

(defun definitions (packages tests)
  "List of (key kind object source) for everything that can change."
  (let ((out '()))
    (dolist (p packages)
      (do-symbols (s p)
        (when (eq (symbol-package s) p)
          (cond ((macro-function s)
                 (push (list s :macro (macro-function s) (first-source s :macro)) out))
                ((and (fboundp s) (typep (fdefinition s) 'generic-function))
                 (dolist (m (sb-mop:generic-function-methods (fdefinition s)))
                   (push (list (method-key s m) :method (sb-mop:method-function m)
                               (ignoring (error) (sb-introspect:find-definition-source m)))
                         out)))
                ((and (fboundp s) (not (special-operator-p s)))
                 (push (list s (if (inline-p s) :inline :function) (fdefinition s)
                             (first-source s :function))
                       out)))
          (when (member (sb-int:info :variable :kind s) '(:special :constant))
            (let ((src (first-source s :variable)))
              (when src (push (list s :variable nil src) out))))
          (let ((c (find-class s nil)))
            (when c
              (let ((src (or (first-source s :structure) (first-source s :class))))
                (when src (push (list s :type nil src) out))))))))
    (dolist (tst tests)
      (push (list (list :test tst) :test (test-body *framework* tst) (test-source *framework* tst)) out))
    out))

(defun take-snapshot (defs)
  (let ((h (make-hash-table :test #'equal)) (*file-cache* nil))
    (dolist (d defs h)
      (destructuring-bind (key kind object source) d
        (declare (ignore kind))
        (setf (gethash key h) (cons object (source-text source)))))))

(defun changed-definitions (defs)
  "The (key kind) of each definition that differs from the snapshot."
  (let ((out '()) (*file-cache* nil))
    (dolist (d defs (nreverse out))
      (destructuring-bind (key kind object source) d
        (let ((old (gethash key *snapshot*)))
          (cond ((null old) (push (list key kind) out))        ; new since the last run
                ((and object (eq object (car old))))            ; same code object
                (t (let ((text (source-text source)))
                     (cond ((and text (equal text (cdr old))))       ; same text, recompiled
                           ((and (null object) (null text)))         ; can't tell; not recompiled
                           (t (push (list key kind) out)))))))))))

;;; ------------------------------------------------------------------ static walk

(defun xref-names (entries) (remove-duplicates (mapcar #'car entries) :test #'equal))

(defun callers-of (key kind)
  (let ((out '()))
    (flet ((add (entries) (setf out (append (xref-names entries) out))))
      (case kind
        (:macro (add (sb-introspect:who-macroexpands key)))
        (:variable (add (sb-introspect:who-references key))
         (add (sb-introspect:who-binds key))
         (add (sb-introspect:who-sets key)))
        (:type (add (sb-introspect:who-specializes-directly key))
         (let ((package (symbol-package key)))
           (when package
             (dolist (name (list (concatenate 'string "MAKE-" (symbol-name key))
                                 (concatenate 'string "COPY-" (symbol-name key))
                                 (concatenate 'string (symbol-name key) "-P")))
               (let ((f (find-symbol name package)))
                 (when (and f (fboundp f)) (push f out)))))))
        (:method (when (fboundp (second key)) (add (sb-introspect:who-calls (second key)))))
        (t (when (and (or (symbolp key) (consp key)) (ignoring (type-error) (fboundp key)))
             (add (sb-introspect:who-calls key))))))
    (remove-duplicates out :test #'equal)))

(defun kind-of (name)
  (cond ((and (symbolp name) (macro-function name)) :macro)
        ((and (symbolp name) (fboundp name) (typep (fdefinition name) 'generic-function)) :generic)
        (t :function)))

(defun static-tests (changes &key (max-depth 15))
  "Reverse walk over xref edges from CHANGES ((key kind) ...) to test bodies."
  (let ((seen (make-hash-table :test #'equal)) (tests '())
        (frontier (mapcar (lambda (c) (cons (first c) (second c))) changes)))
    (loop repeat max-depth while frontier do
      (let ((next '()))
        (loop for (name . kind) in frontier
              unless (gethash name seen) do
                (setf (gethash name seen) t)
                (let ((tst (test-from-caller *framework* name)))
                  (cond (tst (pushnew tst tests))
                        ;; a named test function (frameworks whose tests are defuns)
                        ((and (symbolp name) (member name *all-tests*)) (pushnew name tests))
                        ((and (consp name) (member (car name) '(labels flet lambda sb-c::top-level-form))))
                        (t (dolist (c (callers-of name kind))
                             (push (cons c (kind-of c)) next))))))
        (setf frontier next)))
    tests))


;;; ------------------------------------------------------------------ recording

(defvar *seen* nil "Keys already noted for the test now running, so hot calls cost one lookup.")

(defun note (key)
  (when (and *current-test* *seen* (not (gethash key *seen*)))
    (setf (gethash key *seen*) t)
    (pushnew *current-test* (gethash key *map*) :test #'equal)))

(defun wrap (name)
  (let ((gf (and (typep (fdefinition name) 'generic-function) (fdefinition name))))
    (sb-int:encapsulate
     name 'slynk-affected-tests
     (lambda (f &rest args)
       (when *current-test*
         (note name)
         (when gf
           (dolist (m (ignoring (error) (compute-applicable-methods gf args)))
             (note (method-key name m)))))
       (apply f args)))))

(defun recordable-functions (packages)
  (let ((out '()))
    (dolist (p packages out)
      (do-symbols (s p)
        (when (and (eq (symbol-package s) p) (fboundp s) (not (macro-function s))
                   (not (special-operator-p s)))
          (push s out))))))

(defun run-tests (tests &key record packages)
  "Run TESTS, recording what each reaches when RECORD.  Returns result plists."
  (let ((fns (and record (recordable-functions packages))) (results '()))
    (unwind-protect
         (progn
           (when record (mapc #'wrap fns))
           (dolist (tst tests)
             (when record                 ; forget what this test reached before
               (maphash (lambda (k v) (when (member tst v :test #'equal)
                                        (setf (gethash k *map*) (remove tst v :test #'equal))))
                        *map*))
             (multiple-value-bind (status reasons)
                 (let ((*current-test* (and record tst))
                       (*seen* (and record (make-hash-table :test #'equal))))
                   (handler-case (run-one *framework* tst)
                     (error (e) (values :error (list (princ-to-string e))))))
               (push (list :name (sname tst) :status status :reasons reasons
                           :location (test-location tst))
                     results))))
      (dolist (f fns) (sb-int:unencapsulate f 'slynk-affected-tests)))
    (when record (setf *recorded* t))
    (nreverse results)))

(defun recorded-tests (changes)
  (let ((out '()))
    (dolist (c changes out)
      (dolist (tst (gethash (first c) *map*)) (pushnew tst out)))))

;;; ------------------------------------------------------------------ for Emacs

(defun location (source)
  "A place Emacs can visit: (:file path :position n) or (:buffer name :position n)."
  (when source
    (let ((plist (sb-introspect:definition-source-plist source))
          (path (sb-introspect:definition-source-pathname source))
          (offset (sb-introspect:definition-source-character-offset source)))
      (cond ((getf plist :emacs-buffer)
             (list :buffer (getf plist :emacs-buffer)
                   :file (getf plist :emacs-filename)
                   :position (+ (or (getf plist :emacs-position) 1) (or offset 0))))
            ((and path offset) (list :file (namestring path) :position (1+ offset)))))))

(defun test-location (tst) (location (test-source *framework* tst)))

(defun caller-location (name)
  (let ((src (cond ((and (symbolp name) (fboundp name)) (first-source name :function))
                   ((and (consp name) (eq (car name) 'setf)) (first-source name :function)))))
    (when src
      (append (list :name (sname name)) (location src)))))

(defun stale-callers (changes)
  "Callers that still hold the old expansion of a changed macro or inline function."
  (let ((out '()))
    (dolist (c changes out)
      (destructuring-bind (key kind) c
        (let ((callers (case kind
                         (:macro (xref-names (sb-introspect:who-macroexpands key)))
                         (:inline (xref-names (sb-introspect:who-calls key))))))
          (dolist (caller callers)
            (let ((tst (test-from-caller *framework* caller)))
              (cond
                ;; a test's body holds the old expansion too: recompile its definition
                (tst (let ((loc (test-location tst)))
                       (when loc
                         (pushnew (append (list :name (sname tst)) loc) out :test #'equal))))
                ((and (consp caller) (member (car caller) '(labels flet lambda))))
                ;; already recompiled since the last run, so it has the new code
                ((let ((old (gethash caller *snapshot*)))
                   (and old (ignoring (type-error) (fboundp caller))
                        (not (eq (car old) (fdefinition caller))))))
                (t (let ((loc (caller-location caller)))
                     (when loc (pushnew loc out :test #'equal))))))))))))

(defun current-state ()
  (let* ((tests (all-tests *framework*))
         (packages (watched-packages tests)))
    (setf *all-tests* tests)
    (values tests packages (definitions packages tests))))

(defun need-framework ()
  (unless (framework-loaded-p *framework*)
    (error "~A isn't loaded in this Lisp" (string-capitalize (class-name (class-of *framework*))))))

(defun plan ()
  "What changed since the last run, the tests that reach it, and the callers to
recompile first.  Takes no snapshot, so calling it twice gives the same answer."
  (need-framework)
  (sb-thread:with-recursive-lock (*lock*)
    (multiple-value-bind (tests packages defs) (current-state)
      (cond ((null tests) (list :state :no-tests))
            ((or (null *snapshot*) (not *recorded*))
             (list :state :first-run :tests (length tests)
                   :packages (mapcar #'package-name packages)))
            (t
             (let* ((changes (changed-definitions defs))
                    (direct (loop for c in changes when (eq (second c) :test)
                                  collect (second (first c))))
                    (code (remove :test changes :key #'second))
                    (affected (union direct (union (static-tests code) (recorded-tests code)))))
               (list :state :ok
                     :changed (mapcar (lambda (c) (sname (if (eq (second c) :test)
                                                             (second (first c))
                                                             (first c))))
                                      changes)
                     :tests (mapcar #'sname
                                    (sort (remove-duplicates affected) #'string< :key #'symbol-name))
                     :stale (stale-callers code))))))))

(defun timed (fn)
  (let ((t0 (get-internal-real-time)))
    (let ((r (funcall fn)))
      (append r (list :ms (round (* 1000 (- (get-internal-real-time) t0))
                                 internal-time-units-per-second))))))

(defun execute (test-names)
  "Run the named tests (strings from PLAN), then take a new snapshot."
  (need-framework)
  (sb-thread:with-recursive-lock (*lock*)
    (timed (lambda ()
             (let* ((tests (loop for n in test-names
                                 for s = (read-name n)
                                 when s collect s))
                    (results (run-tests tests)))
               (multiple-value-bind (all packages defs) (current-state)
                 (declare (ignore all packages))
                 (setf *snapshot* (take-snapshot defs)))
               (list :results results))))))

(defun run-all ()
  "Run every test while recording what each reaches, then take a snapshot."
  (need-framework)
  (sb-thread:with-recursive-lock (*lock*)
    (timed (lambda ()
             (multiple-value-bind (tests packages) (current-state)
               (clrhash *map*)
               (let ((results (run-tests tests :record t :packages packages)))
                 (multiple-value-bind (all p defs) (current-state)
                   (declare (ignore all p))
                   (setf *snapshot* (take-snapshot defs)))
                 (list :results results :packages (mapcar #'package-name packages))))))))

(defun status ()
  (list :recorded *recorded* :tests (length *all-tests*)
        :entries (hash-table-count *map*)
        :snapshot (and *snapshot* (hash-table-count *snapshot*))))

;; Slynk module: `slynk-require' checks for this (see sly-cl-forms-require).
(provide :slynk-affected-tests)
