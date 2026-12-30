;;;; slynk-flymake.lisp: check a buffer with SBCL's compiler without running it.
;;;;
;;;; Prototype, SBCL only; its internals are used through slynk-internals.lisp.
;;;;
;;;; Entry point: (slynk-flymake:check-buffer TEXT PACKAGE-NAME &key buffer-id clear-cache hints)
;;;; returns (:diagnostics ((start end severity message data) ...) :hints (plist ...)
;;;;          :signals (plist ...) :stats (...))
;;;; with 0-based character offsets into TEXT.  :hints is there only when asked for.
;;;; For the plists see SLYNK-TYPES::HINT-ENTRY and SLYNK-CONDITIONS:SIGNAL-REPORTS.
;;;; :problems (string ...) is there when the type checker itself got an error, so
;;;; that what it didn't get to doesn't look clean.
;;;;
;;;; When slynk-types.lisp is loaded too, its type checker runs over the same
;;;; forms after SBCL, adding :type-error, :type-warning and :type-note
;;;; diagnostics, and the inlay hints.
;;;;
;;;; How it stays side-effect free:
;;;;  * Forms are read into a throwaway clone of their package, so new symbols
;;;;    are not interned into the user's packages.  #. is disabled.
;;;;  * Each top-level form is compiled inside (lambda () ...), so nothing is
;;;;    processed as a top-level form: DEFUN, DEFMACRO, DEFVAR, DECLAIM, DEFSTRUCT,
;;;;    EVAL-WHEN :COMPILE-TOPLEVEL and friends do nothing to the image, and the
;;;;    compiled function is never called.
;;;;  * What the rest of the buffer defines is supplied lexically instead:
;;;;    MACROLET for new macros, FLET stubs for new functions (so calls get
;;;;    argument-count checks), a local FTYPE for functions the image already has
;;;;    (so an edited lambda list beats the stale one), SPECIAL for new DEFVARs,
;;;;    SYMBOL-MACROLET for new constants, and buffer DECLAIMs as local declarations.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

;; Emacs sends or loads slynk-internals first.  By hand, LOAD finds it next to this file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SLYNK-INTERNALS")
    (load (merge-pathnames "slynk-internals.lisp" '#.(or *compile-file-truename* *load-truename* #p"")))))

(defpackage #:slynk-flymake
  (:use #:cl #:slynk-internals)
  (:export #:check-buffer #:clear-cache #:*report-notes* #:*use-typed-holes* #:*opaque-macros*
           #:*type-check* #:*type-strictness*
           #:sync-status #:loaded-source #:scan-system #:condition-tree))

(in-package #:slynk-flymake)

(defvar *report-notes* nil "Also report SBCL optimization notes.")
(defvar *use-typed-holes* t
  "Ask slynk-typed-holes:hole-info about each hole when that package is loaded.")
(defvar *type-check* t
  "Run slynk-types's checker too, when that package is loaded.")
(defvar *type-strictness* :relaxed
  "How much the type checker says: NIL for only calls that can never work,
:RELAXED for those plus likely mistakes, :PEDANTIC for every possible mismatch.")
(defvar *lock* (sb-thread:make-mutex :name "slynk-flymake"))
(defvar *cache* (make-hash-table :test 'equal) "buffer-id -> (time . table)")
(defparameter *cache-ttl* 1800 "Seconds a buffer's cache lives without a check.")
(defvar *opaque-macros* '()
  "Macros never expanded while checking (like rust-analyzer's procMacro.ignored).
For macros that are slow or have side effects.  A call to one checks as an
unknown value, so nothing inside it is checked.")
(defvar *macro-ids* (make-hash-table :test 'eq :weakness :key)
  "Macro function -> serial number, so cache keys change when a macro is redefined.")
(defvar *macro-counter* 0)

(declaim (notinline %opaque))
(defun %opaque (&rest args) (declare (ignore args)) nil)
(declaim (ftype (function (&rest t) (values t &optional)) %opaque))

;;;; ------------------------------------------------------------------
;;;; Holes

(defstruct (hole-marker (:constructor make-hole-marker (id))
                        (:print-object (lambda (o s) (format s "#<hole ~D>" (hole-marker-id o)))))
  id)

(defstruct hole id start end marker symbol locals needed found)

(defvar *holes*)
(defvar *hole-counter*)

(defmacro %hole (id &environment env)
  (let ((h (gethash id *holes*)))
    (cond (h (setf (hole-found h) t
                   (hole-locals h) (local-variable-types env))
             `',(hole-marker h))
          (t nil))))

;;;; ------------------------------------------------------------------
;;;; Reading with positions

(defmacro as-written (form &optional default)
  "The value of FORM, which takes apart what the user wrote, or DEFAULT if that is
malformed.  Any other error is ours, and must not be hidden: see SYNC-STATUS."
  `(handler-case ,form (error () ,default)))

(defun whitespacep (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun delimiterp (char rt)
  (or (whitespacep char)
      (multiple-value-bind (fn non-term) (get-macro-character char rt)
        (and fn (not non-term)))))

(defun wrap-reader (fn map)
  (lambda (stream char &rest more)
    (let* ((start (1- (file-position stream)))
           (values (multiple-value-list (apply fn stream char more))))
      (when (and values (consp (car values)) (not (gethash (car values) map)))
        (setf (gethash (car values) map) (cons start (file-position stream))))
      (values-list values))))

(defun make-hole-reader (base)
  "`_' alone reads as a fresh uninterned symbol named \"_\".  Each one is bound by a
SYMBOL-MACROLET around the form, so only `_'s in evaluated positions become holes;
`_' used as a variable name (destructuring, LAMBDA lists, pattern matchers that look
for a symbol named \"_\") keeps working."
  (lambda (stream char)
    (declare (ignore char))
    (let ((start (1- (file-position stream)))
          (next (peek-char nil stream nil nil)))
      (cond ((or (null next) (delimiterp next base))
             (if *read-suppress*
                 nil
                 (let* ((id (incf *hole-counter*))
                        (sym (make-symbol "_")))
                   (setf (gethash id *holes*)
                         (make-hole :id id :start start :end (1+ start) :marker (make-hole-marker id)
                                    :symbol sym))
                   sym)))
            (t ;; _foo: an ordinary symbol
             (let ((chars (list #\_)))
               (loop for c = (peek-char nil stream nil nil)
                     while (and c (not (delimiterp c base)))
                     do (push (read-char stream) chars))
               (if *read-suppress*
                   nil
                   (let ((*readtable* base))
                     (values (read-from-string (coerce (nreverse chars) 'string)))))))))))

(defvar *read-eval-mode* :placeholder
  "What #. does while checking: :PLACEHOLDER reads the form and stands in an unknown
value without running it; T really evaluates it (as C-c C-c would); NIL is a read error.")

(defvar *in-feature-expression* nil)

(defvar *read-evals* '() "Positions of #. forms that were not evaluated.")

(defun read-eval-placeholder (stream subchar arg)
  (declare (ignore subchar arg))
  (unless *read-suppress* (push (- (file-position stream) 2) *read-evals*))
  (let ((form (read stream t nil t)))
    (cond (*read-suppress* nil)
          ((eq *read-eval-mode* t) (eval form))
          ;; #+#.(...) : without running it we can't know, so treat the feature as absent.
          (*in-feature-expression* '(:or))
          (t '(%opaque)))))

(defun sharp-plus-minus (stream subchar arg)
  (declare (ignore arg))
  (if *read-suppress*
      (progn (read stream t nil t) (read stream t nil t) (values))
      (let ((feature (let ((*package* (find-package :keyword))
                           (*in-feature-expression* t))
                       (read stream t nil t))))
        (if (eq (feature-expression-true-p feature) (char= subchar #\+))
            (read stream t nil t)
            (let ((*read-suppress* t)) (read stream t nil t) (values))))))

(defun make-source-readtable (map &optional (source *readtable*))
  "A copy of SOURCE that records where each form starts in MAP.
SOURCE defaults to the readtable in effect: inside a SLY request that is the
one SLY picked for the buffer (`slynk:*readtable-alist*', sly-named-readtables)."
  (let* ((base (copy-readtable source))
         (rt (copy-readtable source)))
    (when (eq *read-eval-mode* :placeholder)
      (set-dispatch-macro-character #\# #\. #'read-eval-placeholder rt)
      (set-dispatch-macro-character #\# #\. #'read-eval-placeholder base))
    (dolist (r (list rt base))
      (set-dispatch-macro-character #\# #\+ #'sharp-plus-minus r)
      (set-dispatch-macro-character #\# #\- #'sharp-plus-minus r))
    (loop for code below 256
          for char = (code-char code)
          do (multiple-value-bind (fn non-term) (get-macro-character char base)
               (when fn (set-macro-character char (wrap-reader fn map) non-term rt))))
    (set-macro-character #\_ (make-hole-reader base) t rt)
    rt))

(defun form-start (text pos)
  "First character at or after POS that is not whitespace or a comment."
  (let ((n (length text)))
    (loop
      (cond ((>= pos n) (return (max 0 (1- n))))
            ((whitespacep (char text pos)) (incf pos))
            ((char= (char text pos) #\;)
             (setf pos (or (position #\Newline text :start pos) n)))
            ((and (char= (char text pos) #\#) (< (1+ pos) n) (char= (char text (1+ pos)) #\|))
             (setf pos (let ((e (search "|#" text :start2 (+ pos 2)))) (if e (+ e 2) n))))
            (t (return pos))))))

;;;; Scratch packages: clones of the user's packages, deleted after the check.

(defvar *scratch-counter* 0)

(defun make-scratch-package (target)
  (let* ((name (format nil "SLYNK-FLYMAKE-SCRATCH-~D" (incf *scratch-counter*)))
         (p (make-package name :use '())))
    ;; Shadowing first: it is what lets TARGET use packages that conflict.
    (let ((shadows (package-shadowing-symbols target)))
      (when shadows (shadowing-import shadows p)))
    (use-package (package-use-list target) p)
    (do-symbols (s target)
      (multiple-value-bind (sym status) (find-symbol (symbol-name s) target)
        (when (and (member status '(:internal :external)) (eq sym s))
          (multiple-value-bind (have hstatus) (find-symbol (symbol-name s) p)
            (unless (and hstatus (eq have s))
              (handler-case (import (list s) p)
                (error () (shadowing-import (list s) p))))))))
    (loop for (nick . pkg) in (sb-ext:package-local-nicknames target)
          do (sb-ext:add-package-local-nickname nick pkg p))
    p))

(defstruct tl form start end target scratch)

(defvar *defpackage-names* (make-hash-table :test 'eq :weakness :key))

;;; Packages that aren't loaded.  What comes from one can't be checked, so it is
;;; said once that the package isn't there, not for each symbol from it.
;;;  * foo:bar is read as a symbol of a stand-in for FOO.  Only our own packages
;;;    know that one as FOO, by a local nickname: the image has no new package.
;;;  * After (:use foo) any symbol may be FOO's, unless the buffer defines it.

(defvar *stand-ins* (make-hash-table :test 'eq :weakness :key)
  "Stand-in package -> the name of the package that isn't loaded.")
(defvar *incomplete* (make-hash-table :test 'eq :weakness :key)
  "Package for a DEFPACKAGE -> (:USES bool :SYMBOLS symbols), what it needs from packages
that aren't loaded: any symbol, or these.")
(defvar *defpackages* '()
  "While reading: the buffer's own DEFPACKAGEs so far, an alist name -> options.")

(defun package-designator-p (x) (typep x '(or string symbol character)))

(defun loaded-package (name)
  "The package NAME names, but not a stand-in: *PACKAGE* may know some by a nickname."
  (let ((p (find-package name)))
    (and p (not (gethash p *stand-ins*)) p)))

(defun make-stand-ins (text)
  "An alist name -> new package, for what looks like a prefix of a symbol in TEXT but
is no package.  Some are only in a comment or string; nothing is read into those."
  (let ((out '()))
    (loop for colon = (position #\: text) then (position #\: text :start (1+ colon))
          while colon
          do (let* ((start (1+ (or (position-if-not #'token-char-p text :end colon :from-end t) -1)))
                    (name (string-upcase (subseq text start colon))))
               (unless (or (= start colon) (find-if (lambda (c) (find c "#|\\:")) name)
                           (find-package name) (assoc name out :test #'string=))
                 (let ((p (make-package (format nil "SLYNK-FLYMAKE-SCRATCH-~D" (incf *scratch-counter*)) :use '())))
                   (setf (gethash p *stand-ins*) name)
                   (push (cons name p) out)))))
    out))

(defun from-missing-package-p (symbol)
  "Could SYMBOL be from a package that isn't loaded?"
  (let* ((package (symbol-package symbol)) (missing (and package (gethash package *incomplete*))))
    (and package
         (or (gethash package *stand-ins*)
             (getf missing :uses)
             (member symbol (getf missing :symbols)))
         t)))

(defun missing-packages (tls defined text)
  "Diagnostics for the packages that TLS need and that aren't loaded, one for each.
DEFINED: the names of those that the buffer itself has a DEFPACKAGE for."
  (let ((said (copy-list defined)) (out '()))
    (flet ((say (name tl prefixp)
             (unless (member name said :test #'string=)
               (push name said)
               (let* ((start (tl-start tl)) (end (min (length text) (tl-end tl)))
                      (pos (search (if prefixp (concatenate 'string name ":") name) text
                                   :start2 start :end2 end :test #'char-equal)))
                 (push (list (or pos start) (if pos (+ pos (length name)) (1+ start)) :warning
                             (format nil "Package ~A isn't loaded, so calls to what it defines aren't checked; load the system that defines it"
                                     name)
                             nil)
                       out)))))
      (dolist (tl tls)
        (let ((form (tl-form tl)))
          (when (and (consp form) (eq (car form) 'defpackage))
            (dolist (name (missing-in-defpackage (as-written (cddr form)))) (say name tl nil))))
        (loop for s being the hash-keys of (symbols-in (tl-form tl))
              for name = (and (symbolp s) (symbol-package s) (gethash (symbol-package s) *stand-ins*))
              when name do (say name tl t))))
    (nreverse out)))

(defun missing-in-defpackage (options)
  "The names of the packages in OPTIONS, a DEFPACKAGE's, that aren't loaded."
  (let ((out '()))
    (flet ((consider (x)
             (when (and (package-designator-p x) (not (loaded-package x)))
               (pushnew (string x) out :test #'string=))))
      (as-written
       (dolist (o options)
         (when (consp o)
           (case (car o)
             (:use (mapc #'consider (cdr o)))
             ((:import-from :shadowing-import-from) (consider (second o)))
             (:local-nicknames (dolist (pair (cdr o)) (consider (second pair)))))))))
    (nreverse out)))

(defun buffer-exports (name)
  "What the buffer's own DEFPACKAGE of NAME, which isn't loaded, exports."
  (loop for o in (cdr (assoc (string name) *defpackages* :test #'string=))
        when (and (consp o) (eq (car o) :export)) append (cdr o)))

(defun package-from-defpackage (name options)
  "A scratch package standing in for a DEFPACKAGE that the image has not loaded.
It is its own target, so its scratch clone is itself."
  (let* ((use (or (loop for o in options when (and (consp o) (eq (car o) :use))
                          append (remove nil (mapcar #'loaded-package (cdr o))))
                  (list (find-package :cl))))
         (p (make-package (format nil "SLYNK-FLYMAKE-SCRATCH-~D" (incf *scratch-counter*)) :use '())))
    ;; In DEFPACKAGE's order: shadowing comes before :USE, and settles its conflicts.
    (dolist (o options)
      (when (consp o)
        (as-written
         (case (car o)
           (:shadow (dolist (n (cdr o)) (shadow (string n) p)))
           (:shadowing-import-from
            (let ((from (loaded-package (second o))))
              (dolist (n (cddr o))
                (let ((s (and from (find-symbol (string n) from))))
                  ;; Not loaded: at least it isn't the symbol of a used package.
                  (if s (shadowing-import (list s) p) (shadow (string n) p))))))))))
    (use-package use p)
    (setf (gethash p *defpackage-names*) (string-upcase name)
          (gethash p *incomplete*)
          (list :uses (some (lambda (name) (not (assoc name *defpackages* :test #'string=)))
                            (missing-in-defpackage (remove :use options :key (lambda (o) (and (consp o) (car o)))
                                                                        :test-not #'eq)))
                :symbols (loop for o in options
                               for names = (and (consp o)
                                                (as-written
                                                 (case (car o)
                                                   (:use (mapcan #'buffer-exports (remove-if #'loaded-package (cdr o))))
                                                   ((:import-from :shadowing-import-from)
                                                    (unless (loaded-package (second o)) (copy-list (cddr o)))))))
                               append (as-written (mapcar (lambda (n) (intern (string n) p)) names)))))
    (dolist (o options p)
      (when (consp o)
        (ignore-errors
         (case (car o)
           (:import-from
            (let ((from (loaded-package (second o))))
              (when from (dolist (n (cddr o))
                           (let ((s (find-symbol (string n) from))) (when s (import (list s) p)))))))
           (:local-nicknames
            (dolist (pair (cdr o))
              (let ((real (loaded-package (second pair))))
                (when real (sb-ext:add-package-local-nickname (string (first pair)) real p)))))))))))

(defun clean-package-name (name)
  "NAME as Emacs sends it (\"foo\", \":foo\", \"#:foo\") without the decoration."
  (let ((s (string-trim " \"" (or name ""))))
    (when (and (> (length s) 1) (string= "#:" s :end2 2)) (setf s (subseq s 2)))
    (when (and (> (length s) 0) (char= (char s 0) #\:)) (setf s (subseq s 1)))
    s))

(defun resolve-package (name)
  "The package NAME names.
Second value is true when no such package exists and CL-USER is used instead."
  (let ((s (clean-package-name name)))
    (let ((p (and (plusp (length s)) (or (find-package s) (find-package (string-upcase s))))))
      (if p
          (values p nil)
          (values (find-package "CL-USER") (plusp (length s)))))))

(defun guess-package (name)
  (values (resolve-package name)))

(defun in-readtable-form-p (form)
  "True for (IN-READTABLE NAME), whichever package IN-READTABLE was read into."
  (and (consp form) (symbolp (car form)) (consp (cdr form))
       (string= (symbol-name (car form)) "IN-READTABLE")))

(defun find-named-readtable (name)
  "The readtable named-readtables knows as NAME, or NIL.
NIL too when named-readtables isn't loaded: we never load it ourselves."
  (loop for pkg in '("EDITOR-HINTS.NAMED-READTABLES" "NAMED-READTABLES")
        for f = (and (find-package pkg) (find-symbol "FIND-READTABLE" pkg))
        when (and f (fboundp f))
          return (ignore-errors (funcall f name))))

(defun read-toplevel-forms (text initial map)
  "Returns (values tls diags scratch-packages)."
  (let ((rt (make-source-readtable map))
        (stand-ins (make-stand-ins text))
        (scratch (make-hash-table))
        (tls '()) (diags '()) (*defpackages* '()))
    (flet ((scratch-for (pkg)
             (or (gethash pkg scratch)
                 (let ((p (if (search "SLYNK-FLYMAKE-SCRATCH-" (package-name pkg)) pkg (make-scratch-package pkg))))
                   (loop with own = (gethash p *defpackage-names*)
                         for (name . stand-in) in stand-ins
                         unless (let ((*package* p)) (find-package name)) ; one of its own nicknames
                           do (sb-ext:add-package-local-nickname name (if (equal name own) p stand-in) p))
                   (setf (gethash pkg scratch) p))))
           (err (start end fmt &rest args)
             (push (list start (max end (1+ start)) :error (apply #'format nil fmt args) nil) diags)))
      (let ((target initial))
        (with-input-from-string (s text)
          (let ((*readtable* rt) (*read-eval* (eq *read-eval-mode* t))
                (*package* (scratch-for initial)))
            (loop
             (tagbody
              (let ((before (file-position s)) form)
                (handler-case
                    (handler-bind
                        ((package-error        ; foo:bar, but ours export nothing
                           (lambda (e)
                             (let ((p (package-error-package e)))
                               (when (and (packagep p)
                                          (or (gethash p *stand-ins*) (gethash p *defpackage-names*))
                                          (find-restart 'continue e))
                                 (continue e))))))
                      (setf form (read-preserving-whitespace s nil s)))
                  (end-of-file ()
                    (let ((p (form-start text before)))
                      (err p (1+ p) "Unfinished form: the reader reached the end of the buffer"))
                    (return))
                  (error (e)
                    (let ((p (min (max 0 (1- (file-position s))) (max 0 (1- (length text))))))
                      (err p (1+ p) "Read error: ~A" (condition-message e))
                      ;; Carry on from the next line that starts with an open paren.
                      (let ((next (search (format nil "~%(") text :start2 (max p before))))
                        (if next (file-position s (1+ next)) (return))))
                    (setf form :skip)))
                (when (eq form s) (return))
                (when (eq form :skip) (go next))
                (let* ((range (and (consp form) (gethash form map)))
                       (start (if range (car range) (form-start text before)))
                       (end (file-position s)))
                  (push (make-tl :form form :start start :end end :target target :scratch *package*) tls)
                  (when (and (consp form) (eq (car form) 'defpackage) (consp (cdr form))
                             (package-designator-p (second form)))
                    (push (cons (string (second form)) (cddr form)) *defpackages*))
                  (when (and (consp form) (eq (car form) 'in-package) (consp (cdr form)))
                    (let ((pkg (and (package-designator-p (second form))
                                    (or (loaded-package (second form))
                                        (let ((d (assoc (string (second form)) *defpackages* :test #'string-equal)))
                                          (and d (setf (gethash d scratch) (package-from-defpackage (car d) (cdr d)))))))))
                      (cond (pkg (setf target pkg *package* (scratch-for pkg)))
                            (t (err start end "Package ~A does not exist in the Lisp image yet; load its DEFPACKAGE to check the rest of this buffer"
                                    (second form))
                               (return)))))
                  ;; Like IN-PACKAGE: the rest of the buffer reads with that readtable.
                  (when (in-readtable-form-p form)
                    (let ((named (find-named-readtable (second form))))
                      (cond (named (setf *readtable* (make-source-readtable map named)))
                            (t (err start end "Readtable ~A is not known to the Lisp image; load the system that defines it (and named-readtables) to check the rest of this buffer"
                                    (second form))
                               (return)))))))
              next))))
        (setf tls (nreverse tls))
        (values tls
                (append (missing-packages tls (mapcar #'car *defpackages*) text) (nreverse diags))
                (append (loop for (name . p) in stand-ins collect (cons (list name) p))
                        (loop for k being the hash-keys of scratch using (hash-value v) collect (cons k v))))))))

;;;; ------------------------------------------------------------------
;;;; What the buffer defines

(defstruct ctx
  (macros '()) (funs '()) (ftypes '()) (specials '()) (consts '()) (declares '()) (types '()))

(defun arg-var (i) (intern (format nil "ARG~D" i) '#:slynk-flymake))

(defun parse-lambda-list (ll &key method)
  "Returns (values stub-lambda-list ftype-arg-list)."
  (let ((stub '()) (types '()) (state :req) (i 0) (keys nil) (aok nil))
    (loop for tail = ll then (cdr tail)
          while (consp tail)
          for x = (car tail)
          do (cond ((member x '(&optional &rest &body &key &allow-other-keys))
                    (let ((kw (if (eq x '&body) '&rest x)))
                      (when (eq kw '&key) (setf keys t))
                      (when (eq kw '&allow-other-keys) (setf aok t))
                      (push kw stub) (push kw types) (setf state kw)))
                   ((member x '(&aux &environment &whole)) (loop-finish))
                   (t (let ((v (arg-var (incf i))))
                        (case state
                          ((:req &optional &rest) (push v stub) (push t types))
                          (&key (let ((key (cond ((symbolp x) (intern (symbol-name x) :keyword))
                                                 ((consp (car x)) (caar x))
                                                 (t (intern (symbol-name (car x)) :keyword)))))
                                  (push `((,key ,v)) stub)
                                  (push `(,key t) types)))
                          (t nil))))))
    (when (and method keys (not aok))
      (push '&allow-other-keys stub) (push '&allow-other-keys types))
    (values (nreverse stub) (nreverse types))))

(defun defined-function-p (name)
  (and (ignore-errors (fboundp name))
       (not (and (symbolp name) (or (macro-function name) (special-operator-p name))))))

(defun add-fun (ctx name ll &key method kind)
  (when (or (symbolp name) (and (consp name) (eq (car name) 'setf)))
    (unless (assoc name (ctx-funs ctx) :test #'equal)
      (push (list name ll method kind) (ctx-funs ctx)))))

(defun struct-functions (ctx form)
  (destructuring-bind (name-opts &rest slots) (cdr form)
    (let* ((name (if (consp name-opts) (car name-opts) name-opts))
           (opts (if (consp name-opts) (cdr name-opts) nil))
           (sname (symbol-name name))
           (conc (format nil "~A-" sname))
           (ctors '()) (default-ctor t)
           (pred (format nil "~A-P" sname))
           (copier (format nil "COPY-~A" sname)))
      (push name (ctx-types ctx))
      (dolist (o opts)
        (let ((k (if (consp o) (car o) o)) (args (if (consp o) (cdr o) nil)))
          (case k
            (:conc-name (setf conc (if (and args (car args)) (string (car args)) "")))
            (:constructor (cond ((null args))
                                ((null (car args)) (setf default-ctor nil))
                                (t (setf default-ctor nil)
                                   (push (if (cdr args) (cons (car args) (cadr args)) (cons (car args) :keys)) ctors))))
            (:predicate (setf pred (and args (car args) (string (car args)))))
            (:copier (setf copier (and args (car args) (string (car args))))))))
      (when default-ctor (push (cons (format nil "MAKE-~A" sname) :keys) ctors))
      (dolist (c ctors)
        (let ((cname (if (stringp (car c)) (intern (car c)) (car c))))
          (add-fun ctx cname (if (eq (cdr c) :keys) '(&key &allow-other-keys) (cdr c)) :kind :struct)))
      (when pred (add-fun ctx (intern pred) '(x) :kind :struct))
      (when copier (add-fun ctx (intern copier) '(x) :kind :struct))
      (dolist (slot (if (stringp (car slots)) (cdr slots) slots))
        (let* ((sn (if (consp slot) (car slot) slot))
               (acc (intern (concatenate 'string conc (symbol-name sn)))))
          (add-fun ctx acc '(x) :kind :struct)
          (add-fun ctx `(setf ,acc) '(v x) :kind :struct))))))

(defun class-functions (ctx form)
  (destructuring-bind (name supers &optional slots &rest options) (cdr form)
    (declare (ignore supers options))
    (push name (ctx-types ctx))
    (dolist (slot slots)
      (when (consp slot)
        (loop for (k v) on (cdr slot) by #'cddr
              do (case k
                   (:reader (add-fun ctx v '(x) :method t :kind :class))
                   (:writer (add-fun ctx v '(v x) :method t :kind :class))
                   (:accessor (add-fun ctx v '(x) :method t :kind :class)
                    (add-fun ctx `(setf ,v) '(v x) :method t :kind :class))))))))

(defun expand-user-macro (form)
  "Expand FORM once if it calls a macro from the image that isn't one of CL's.
Returns (values expansion expanded-p); not expanded if the macro fails."
  (let ((name (car form)))
    (when (and (symbolp name) (macro-function name)
               (not (eq (symbol-package name) (find-package '#:cl)))
               (not (member name *opaque-macros*)))
      (handler-bind ((warning #'muffle-warning))
        (let ((*error-output* (make-broadcast-stream))
              (*standard-output* (make-broadcast-stream)))
          (ignore-errors (macroexpand-1 form)))))))

(defun collect-form (ctx form)
  (when (consp form)
    (ignore-errors
     (case (car form)
       ((progn locally) (dolist (f (cdr form)) (collect-form ctx f)))
       (eval-when (dolist (f (cddr form)) (collect-form ctx f)))
       ((defun defgeneric) (add-fun ctx (second form) (third form) :kind (car form)))
       (defmethod (let ((rest (cddr form)))
                    (loop while (and rest (atom (car rest))) do (pop rest))
                    (add-fun ctx (second form) (car rest) :method t :kind :method)))
       (defmacro (unless (and (symbolp (second form)) (macro-function (second form)))
                   (push (cdr form) (ctx-macros ctx))))
       ((defvar defparameter)
        (let ((n (second form)))
          (unless (eq (variable-kind n) :special)
            (pushnew n (ctx-specials ctx)))))
       (defconstant (unless (boundp (second form))
                      (push (list (second form) '(%opaque)) (ctx-consts ctx))))
       (defstruct (struct-functions ctx form))
       ((defclass define-condition) (class-functions ctx form))
       (deftype (push (second form) (ctx-types ctx)))
       (declaim (dolist (spec (cdr form))
                  (when (consp spec)
                    (case (car spec)
                      (special (dolist (n (cdr spec))
                                 (unless (eq (variable-kind n) :special)
                                   (pushnew n (ctx-specials ctx)))))
                      ((ftype type optimize)
                       (push spec (ctx-declares ctx)))))))
       ;; A macro that defines things, such as one that expands to a DEFSTRUCT.
       (t (multiple-value-bind (expansion expanded) (expand-user-macro form)
            (when expanded (collect-form ctx expansion))))))))

(defun collect-definitions (tls)
  (let ((ctx (make-ctx)))
    (dolist (tl tls)
      (let ((*package* (tl-scratch tl)))
        (collect-form ctx (tl-form tl))))
    ;; As the DEFVAR would.  A declaration around the form isn't enough: a LET in it
    ;; would still bind a lexical variable.  Only for symbols of our own, not to
    ;; change the image; see COMPILE-FORM for others.
    (dolist (s (ctx-specials ctx))
      (when (and (symbolp s) (symbol-package s) (scratch-symbol-p s))
        (ignore-errors (proclaim `(special ,s)))))
    ctx))

;;;; Per-form wrapper: only the definitions this form mentions.

(defun flatten (x)
  (cond ((null x) nil) ((atom x) (list x)) (t (append (flatten (car x)) (flatten (cdr x))))))

(defun symbols-in (tree &optional (table (make-hash-table :test 'eq)))
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (cond ((symbolp x) (setf (gethash x table) t))
                     ;; SBCL reads the , in a backquote as an object, not a list.
                     ((comma-p x) (walk (comma-expr x)))
                     ((consp x) (unless (gethash x seen)
                                  (setf (gethash x seen) t)
                                  (walk (car x)) (walk (cdr x)))))))
      (walk tree))
    table))

(defun fun-name-symbol (name) (if (consp name) (second name) name))

(defun form-context (form ctx)
  "Returns (values macros consts stubs stub-names declares)."
  (let* ((syms (symbols-in form))
         (mentioned (lambda (s) (gethash s syms)))
         (macros (remove-if-not mentioned (ctx-macros ctx) :key #'car)))
    ;; Names used inside the expansions of buffer macros count too.
    (dolist (m macros) (symbols-in (cddr m) syms))
    (dolist (name *opaque-macros*)
      (when (and (funcall mentioned name) (not (assoc name macros)))
        (push `(,name (&rest args) (declare (ignore args)) '(%opaque)) macros)))
    (let ((stubs '()) (stub-names '()) (ftypes '())
          (declared-ftype (make-hash-table :test 'equal)))
      (dolist (d (ctx-declares ctx))
        (when (eq (car d) 'ftype) (dolist (n (cddr d)) (setf (gethash n declared-ftype) t))))
      (dolist (f (ctx-funs ctx))
        (destructuring-bind (name ll method kind) f
          (when (funcall mentioned (fun-name-symbol name))
            (multiple-value-bind (stub-ll types) (parse-lambda-list ll :method method)
              (cond ((not (defined-function-p name))
                     (push `(,name ,stub-ll
                                   (declare (ignorable ,@(remove-if (lambda (x) (or (not (symbolp x)) (keywordp x) (member x lambda-list-keywords)))
                                                                     (flatten stub-ll))))
                                   (%opaque))
                           stubs)
                     (push name stub-names))
                    ((and (member kind '(defun defgeneric)) (not (gethash name declared-ftype)))
                     (push `(ftype (function ,types *) ,name) ftypes)))))))
      (values macros
              (remove-if-not mentioned (ctx-consts ctx) :key #'car)
              (nreverse stubs) stub-names
              (append (let ((sp (remove-if-not mentioned (ctx-specials ctx))))
                        (and sp `((special ,@sp))))
                      ftypes
                      (remove-if-not (lambda (d)
                                       (or (eq (car d) 'optimize)
                                           (some mentioned (if (member (car d) '(ftype type)) (cddr d) (cdr d)))))
                                     (ctx-declares ctx)))))))

(defparameter *form-path* '(0 2 2 2 3 2 2)
  "Source path from the wrapper lambda to the user's form.")

(defun wrap-form (form macros consts stubs stub-names declares holes)
  `(lambda ()
     (macrolet ,macros
       (symbol-macrolet ,consts
         (flet ,stubs
           (declare (notinline ,@stub-names))
           (locally (declare ,@declares)
             (symbol-macrolet ,(mapcar (lambda (h) `(,(hole-symbol h) (%hole ,(hole-id h)))) holes)
               ,form)))))))

;;;; ------------------------------------------------------------------
;;;; Conditions -> diagnostics

(defvar *scratch-names* '() "List of (scratch-name . real-name) for message cleanup.")

(defun collapse (s)
  (with-output-to-string (out)
    (let ((space nil) (started nil))
      (loop for c across s
            do (if (whitespacep c)
                   (setf space t)
                   (progn (when (and space started) (write-char #\Space out))
                          (setf space nil started t)
                          (write-char c out)))))))

(defun replace-all (s old new)
  (with-output-to-string (out)
    (loop with start = 0
          for pos = (search old s :start2 start)
          do (write-string s out :start start :end (or pos (length s)))
             (if pos (progn (write-string new out) (setf start (+ pos (length old)))) (return)))))

(defun condition-message (c)
  (let ((s (handler-case
               (let ((*print-right-margin* most-positive-fixnum))
                 (message-without-references c))
             (error () (format nil "~A" (type-of c))))))
    (setf s (replace-all (collapse s) " Use *BREAK-ON-SIGNALS* to intercept." ""))
    (let ((stream (search " Stream: #<" s)))  ; a reader error's: our own string
      (when stream (setf s (subseq s 0 stream))))
    ;; Slynk has the printer write symbols in lower case.
    (clean-scratch-names s)))

(defun locate (form map default &optional errorp)
  "Range (start . end) for the current compiler context, or DEFAULT."
  (multiple-value-bind (path direct) (compiler-position errorp)
    (cond (direct (or (gethash direct map) default))
          ((and path (>= (length path) (length *form-path*))
                (equal (subseq path 0 (length *form-path*)) *form-path*))
           (let ((cur form) (best (gethash form map)))
             (dolist (i (nthcdr (length *form-path*) path))
               (setf cur (and (consp cur) (ignore-errors (nth i cur))))
               (let ((r (and (consp cur) (gethash cur map))))
                 (when r (setf best r))))
             (or best default)))
          (t default))))

(defun tree-contains-p (tree x)
  (or (eq tree x)
      (and (consp tree) (or (tree-contains-p (car tree) x) (tree-contains-p (cdr tree) x)))))

(defun normalize-arg (a)
  (if (typep a 'type-object) (ignore-errors (unparse-type a)) a))

(defun hole-of-condition (c)
  "If C is a type conflict caused by a hole's marker, return (values hole needed-type)."
  (when (typep c 'simple-condition)
    (let ((args (mapcar #'normalize-arg (ignore-errors (simple-condition-format-arguments c)))))
      (loop for h being the hash-values of *holes*
            when (some (lambda (a) (tree-contains-p a (hole-marker h))) args)
              return (values h
                             (car (last (remove-if-not
                                         (lambda (a)
                                           (and (or (symbolp a) (consp a)) a
                                                (not (tree-contains-p a (hole-marker h)))
                                                (ignore-errors (sb-ext:valid-type-specifier-p a))))
                                         args))))))))

(defvar *text* "")



(defun token-char-p (c)
  (not (or (whitespacep c) (member c '(#\( #\) #\' #\` #\, #\" #\;)))))

(defun macro-call-range (msg range)
  "For \"during macroexpansion of (FOO ...)\", the range of the first (foo in RANGE."
  (let ((p (and msg (search "during macroexpansion of (" msg))))
    (when p
      (let* ((start (+ p (length "during macroexpansion of ")))
             (end (or (position-if (lambda (ch) (member ch '(#\Space #\Newline #\)))) msg :start (1+ start))
                      (length msg)))
             (head (subseq msg start end))
             (pos (search head *text* :start2 (car range) :end2 (cdr range) :test #'char-equal)))
        (when pos (cons pos (+ pos (length head))))))))

(defun narrow (range c tl)
  "When RANGE is a whole top-level or DEFUN-sized form, point at something smaller:
the macro call for a macroexpansion error, or the first appearance of the symbol the
condition names."
  (let ((text *text*)
        (range (if (and (= (car range) (tl-start tl)) (<= (cdr range) (1+ (tl-start tl))))
                   (cons (tl-start tl) (tl-end tl))
                   range)))
    (or (macro-call-range (ignore-errors (princ-to-string c)) range)
        (and (or (> (- (cdr range) (car range)) 40) (= (car range) (tl-start tl)))
             (typep c 'simple-condition)
             (let ((sym (find-if (lambda (a) (and (symbolp a) a (not (keywordp a))))
                                 (ignore-errors (simple-condition-format-arguments c)))))
               (when sym
                 (let ((name (symbol-name sym)) (start (max (car range) (tl-start tl))))
                   (loop for pos = (search name text :start2 (1+ start) :end2 (cdr range) :test #'char-equal)
                           then (search name text :start2 (1+ pos) :end2 (cdr range) :test #'char-equal)
                         while pos
                         when (and (not (token-char-p (char text (1- pos))))
                                   (or (>= (+ pos (length name)) (length text))
                                       (not (token-char-p (char text (+ pos (length name)))))))
                           return (cons pos (+ pos (length name))))))))
        range)))

(defun tl-holes (tl)
  (loop for h being the hash-values of *holes*
        when (and (>= (hole-start h) (tl-start tl)) (< (hole-start h) (tl-end tl)))
          collect h))

(defun mentions-hole-symbol-p (c)
  "True for warnings about a `_' that is only a variable name (unused, ignored...)."
  (and (typep c 'simple-condition)
       (some (lambda (a) (and (symbolp a) a (null (symbol-package a)) (string= (symbol-name a) "_")))
             (ignore-errors (simple-condition-format-arguments c)))))

(defun about-symbols (c)
  "The symbols that the compiler's condition C names."
  (and (typep c 'simple-condition)
       (loop for name in (as-written (simple-condition-format-arguments c))
             for s = (if (consp name) (as-written (fun-name-symbol name)) name)
             when (and s (symbolp s)) collect s)))

(defun not-its-fault-p (msg symbols ctx)
  "Is the warning MSG, about SYMBOLS, only due to what the image doesn't have?"
  (flet ((starred-p (s) (let ((n (symbol-name s))) (and (> (length n) 2) (char= #\* (char n 0))))))
    (cond ((or (eql 0 (search "undefined " msg)) (search " of undefined " msg) ; "2 more uses of ..."
               (search "Cannot find type for specializer" msg))
           (or (some #'from-missing-package-p symbols)
               (and (or (search "undefined type" msg) (search "Cannot find type for specializer" msg))
                    (some (lambda (s) (member s (ctx-types ctx))) symbols))))
          ;; Special in the buffer, but not a symbol we could make so; or perhaps
          ;; special in the package that isn't there.
          ((or (search "using the lexical binding" msg) (search "never used" msg))
           (some (lambda (s) (or (member s (ctx-specials ctx))
                                 (and (starred-p s) (from-missing-package-p s))))
                 symbols)))))

(defun calls-of (names form)
  "The lists in FORM that start with one of the symbols NAMES."
  (let ((out '()) (seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (loop while (and (consp x) (not (gethash x seen)))
                     do (setf (gethash x seen) t)
                        (when (member (car x) names) (push x out))
                        (walk (car x))
                        (setf x (cdr x)))))
      (when names (walk form)))
    out))

(defun within-any-p (start end ranges)
  "Is START to END inside one of RANGES, but not the whole of it?"
  (some (lambda (r) (and (<= (car r) start) (<= end (cdr r)) (not (and (= (car r) start) (= end (cdr r))))))
        ranges))

(defun drop-in-calls (diags calls ranges)
  "DIAGS, a list of (diagnostic . symbols), less those about something in CALLS,
which are at RANGES.  Those are of operators from packages that aren't loaded.
Each may be a macro, and then what is in it need not be code."
  (let ((symbols (make-hash-table :test 'eq)))
    (dolist (call calls) (symbols-in (cdr call) symbols))
    (remove-if (lambda (d)
                 (destructuring-bind ((start end severity msg &rest more) . about) d
                   (declare (ignore severity more))
                   (or (and (search "undefined" msg)
                            (some (lambda (s) (gethash s symbols)) about))
                       (within-any-p start end ranges))))
               diags)))

(defun compile-form (tl ctx map)
  "Compile one top-level form.  Returns a list of diagnostics, and the ranges of the
calls in it to what a package that isn't loaded defines."
  (let* ((form (tl-form tl))
         (default (cons (tl-start tl) (min (tl-end tl) (+ (tl-start tl) 1))))
         (diags '())                    ; (diagnostic . symbols)
         (missing '())                  ; functions from packages that aren't loaded
         (ranges '())
         (has-hole (tl-holes tl)))
    (when (or (atom form) (eq (car form) 'declaim)) (return-from compile-form nil))
    (multiple-value-bind (macros consts stubs stub-names declares) (form-context form ctx)
      (let ((wrapper (wrap-form form macros consts stubs stub-names declares (tl-holes tl))))
        (flet ((add (severity c)
                 (let ((range (narrow (locate form map default (eq severity :error)) c tl))
                       (msg (condition-message c))
                       (symbols (about-symbols c)))
                   (when (search "undefined function" msg)
                     (setf missing (append (remove-if-not #'from-missing-package-p symbols) missing)))
                   (unless (or (and has-hole (search "never used" msg))
                               (not-its-fault-p msg symbols ctx))
                     (pushnew (cons (list (car range) (cdr range) severity msg nil) symbols) diags
                              :test #'equal :key #'car)))))
          (handler-bind
              ((sb-ext:compiler-note
                 (lambda (c)
                   (when (and *report-notes* (not (typep c 'sb-ext:code-deletion-note))) (add :note c))
                   (muffle-warning c)))
               (compiler-error (lambda (c) (add :error c)))
               (warning
                 (lambda (c)
                   (multiple-value-bind (h needed) (hole-of-condition c)
                     (cond (h (unless (hole-needed h) (setf (hole-needed h) (or needed t))))
                           ((mentions-hole-symbol-p c))
                           ((search "DECLAIM where DECLARE" (ignore-errors (princ-to-string c)))) ; our wrapper's doing
                           (t (add (if (typep c 'style-warning) :style-warning :warning) c))))
                   (muffle-warning c))))
            (handler-case
                (let ((*error-output* (make-broadcast-stream))
                      (*standard-output* (make-broadcast-stream))
                      (*package* (tl-scratch tl)))
                  (call-keeping-assumed-types
                   (loop for sym being the hash-keys of (symbols-in form)
                         when (and sym (not (fboundp sym))) collect sym)
                   (lambda ()
                     (with-compilation-unit (:override t)
                       (compile nil wrapper)))))
              (error (e)
                (push (list (list (car default) (cdr default) :error (collapse (princ-to-string e)) nil)) diags)))))))
    (let ((calls (calls-of missing form)))
      (setf ranges (loop for call in calls for range = (gethash call map) when range collect range)
            diags (mapcar #'car (if calls (drop-in-calls diags calls ranges) diags))))
    (when (find :error diags :key #'third)
      (setf diags (remove-if (lambda (d) (search "never used" (fourth d))) diags)))
    (values (nreverse diags) ranges)))

;;;; Hole diagnostics

(defun fun-return-ctype (name)
  (let ((ft (global-function-type name)))
    (and ft (ignore-errors (first-value-type (function-type-result ft))))))

(defun fallback-globals (needed target limit)
  (let ((ntype (ignore-errors (ct needed)))
        (out '()))
    (when (and ntype (not (eq needed t)))
      (flet ((consider (s)
               (when (and (defined-function-p s) (not (member s out)))
                 (let ((rt (fun-return-ctype s)))
                   (when (and rt (not (eq rt +nothing+))
                              (subtype-p rt ntype))
                     (push s out))))))
        (do-symbols (s target)
          (when (eq (symbol-package s) target) (consider s)))
        (let ((own (sort (copy-list out) #'string< :key #'symbol-name)))
          (setf out '())
          (do-external-symbols (s :cl) (consider s))
          (setf out (append own (sort out #'string< :key #'symbol-name))))))
    (subseq out 0 (min limit (length out)))))

(defun typed-holes-query ()
  (and *use-typed-holes*
       (let ((p (find-package "SLYNK-TYPED-HOLES")))
         (and p (let ((s (find-symbol "HOLE-INFO" p))) (and s (fboundp s) s))))))

(defun hole-diagnostic (h tl text)
  (let* ((q (typed-holes-query))
         (info (and q (ignore-errors
                       (funcall q (subseq text (tl-start tl) (tl-end tl))
                                (- (hole-start h) (tl-start tl)) (- (hole-end h) (tl-start tl))
                                :package (package-name (tl-target tl)) :limit 8)))))
    (let ((*package* (tl-scratch tl)))
      (if (and info (getf info :found))
          (let* ((need (getf info :need))
                 (locals (loop for l in (getf info :locals)
                               unless (eq (getf l :fit) :no) collect (string-downcase (princ-to-string (getf l :name)))))
                 (globals (loop for g in (getf info :globals)
                                collect (let ((n (string-downcase (princ-to-string (getf g :name)))))
                                          (if (eq (getf g :kind) :function) (format nil "(~A ...)" n) n)))))
            (list (hole-start h) (hole-end h) :hole
                  (format nil "Hole needs ~A~@[ (~A)~]~@[; locals: ~{~A~^, ~}~]~@[; functions: ~{~A~^, ~}~]"
                          need (getf info :why) (subseq locals 0 (min 6 (length locals)))
                          (subseq globals 0 (min 6 (length globals))))
                  (list :needed need :candidates (append locals globals) :source "slynk-typed-holes")))
          (let* ((needed (or (hole-needed h) t))
                 (need (string-downcase (prin1-to-string needed)))
                 (ntype (ignore-errors (ct needed)))
                 (fits '()) (maybe '()))
            (dolist (l (hole-locals h))
              (let ((lt (ignore-errors (ct (cdr l))))
                    (name (string-downcase (princ-to-string (car l)))))
                (cond ((or (eq needed t) (null ntype)) (push name fits))
                      ((eq (cdr l) t) (push name maybe))
                      ((and lt (subtype-p lt ntype)) (push name fits)))))
            (let ((globals (mapcar (lambda (s) (format nil "(~(~A~) ...)" s))
                                   (fallback-globals needed (tl-target tl) 6))))
              (list (hole-start h) (hole-end h) :hole
                    (if (hole-found h)
                        (format nil "Hole needs ~A~@[; locals: ~{~A~^, ~}~]~@[; untyped locals: ~{~A~^, ~}~]~@[; functions: ~{~A~^, ~}~]"
                                need (reverse fits) (reverse maybe) globals)
                        "Hole is not in an evaluated position (or its code is unreachable)")
                    (list :needed need :candidates (append (reverse fits) (reverse maybe) globals)
                          :source "built-in"))))))))

;;;; ------------------------------------------------------------------
;;;; The type checker (slynk-types.lisp), when it is loaded

(defun types-function (name)
  (and *type-check*
       (let ((p (find-package "SLYNK-TYPES")))
         (and p (let ((s (find-symbol name p))) (and s (fboundp s) s))))))

(defun buffer-macro-env (ctx)
  "A lexical environment holding the buffer's own DEFMACROs, so the type
checker expands them as the compile step does.  NIL if they don't compile."
  (let ((macros (ctx-macros ctx)))
    (when macros
      (ignore-errors
       (let ((*error-output* (make-broadcast-stream)))
         (funcall (compile nil `(lambda ()
                                  (macrolet (,@macros
                                             (%grab-env (&environment e) `',e))
                                    (%grab-env))))))))))

(defun clean-scratch-names (s)
  (loop for (scratch . real) in *scratch-names*
        do (setf s (replace-all s (concatenate 'string (string-downcase scratch) "::") "")
                 s (replace-all s (concatenate 'string scratch "::") "")
                 s (replace-all s (string-downcase scratch) (string-downcase real))
                 s (replace-all s scratch real)))
  s)

(defun clean-names-in (tree)
  "TREE, nested lists, with CLEAN-SCRATCH-NAMES done to every string."
  (cond ((stringp tree) (clean-scratch-names tree))
        ((consp tree) (cons (clean-names-in (car tree)) (clean-names-in (cdr tree))))
        (t tree)))

(defun overlapsp (a b)
  (and (< (first a) (second b)) (< (first b) (second a))))

(defun sbcl-says-the-same-p (d sbcl-diags)
  "True when SBCL already reported this type problem at the same place."
  (some (lambda (s)
          (and (member (third s) '(:warning :error :style-warning))
               (overlapsp d s)
               (or (and (= (first d) (first s)) (= (second d) (second s)))
                   (some (lambda (phrase) (search phrase (fourth s)))
                         '("conflicts with" "is called with" "not a known argument keyword"
                           "conflicting with")))))
        sbcl-diags))

(defun type-check-tls (tls ctx map text hints &optional boundaries)
  "Returns (values diagnostics hints signals problems) from slynk-types,
positions in TEXT."
  (let ((check (types-function "CHECK-TOPLEVELS")))
    (when check
      (multiple-value-bind (diags hs signals problems)
          (funcall check
                   (mapcar (lambda (tl) (list (tl-form tl) (tl-start tl) (tl-end tl) (tl-scratch tl)))
                           tls)
                   :range-fn (lambda (cons) (gethash cons map))
                   :text text
                   :macro-env (buffer-macro-env ctx)
                   :opaque-macros *opaque-macros*
                   :strict *type-strictness*
                   :collect hints
                   :boundaries boundaries)
        (values (mapcar (lambda (d)
                          (list (first d) (second d) (third d) (clean-scratch-names (fourth d))
                                (list :source "slynk-types")))
                        diags)
                (clean-names-in hs)
                (clean-names-in signals)
                problems)))))

(defun problem-messages (problems diags)
  "What to tell the user of PROBLEMS, (start end name condition), errors inside
the type checker: strings, forms with the same error together.
Code that is wrong itself can trip it up too.  SBCL then has an error in DIAGS
for that form, and that is all there is to say; nor is anything expected of
forms with a #. in them, which aren't read as they will be."
  (let ((by-message '()))
    (loop for (start end name c) in problems
          unless (and start
                      (or (some (lambda (d) (and (eq (third d) :error) (overlapsp d (list start end)))) diags)
                          (some (lambda (p) (and (<= start p) (< p end))) *read-evals*)))
            do (let* ((message (format nil "~(~a~): ~a" (type-of c) (condition-message c)))
                      (entry (or (assoc message by-message :test #'string=)
                                 (first (push (list message) by-message)))))
                 (when name (push (clean-scratch-names name) (cdr entry)))))
    (loop for (message . names) in (reverse by-message)
          for forms = (reverse names)
          collect (format nil "~a~@[ (in ~{~a~^, ~}~]~@[ and ~d more~]~:[~;)~]"
                          message
                          (subseq forms 0 (min 3 (length forms)))
                          (and (> (length forms) 3) (- (length forms) 3))
                          forms))))

;;;; ------------------------------------------------------------------
;;;; Entry point

(defun target-name (pkg)
  (or (gethash pkg *defpackage-names*) (package-name pkg)))

(defun clear-cache (&optional buffer-id)
  (sb-thread:with-recursive-lock (*lock*)
    (if buffer-id (remhash buffer-id *cache*) (clrhash *cache*)))
  t)

(defun context-key (tl macros consts stubs declares)
  (let ((*package* (tl-scratch tl)) (*print-pretty* nil) (*print-circle* t) (*print-readably* nil))
    (prin1-to-string (list (target-name (tl-target tl)) macros consts
                           (mapcar (lambda (s) (list (first s) (second s))) stubs) declares
                           ;; What is missing: recheck when its package is loaded.
                           (loop for s being the hash-keys of (symbols-in (tl-form tl))
                                 when (from-missing-package-p s) collect (symbol-name s))
                           ;; Macros from the image: recheck when one is redefined.
                           (loop for s being the hash-keys of (symbols-in (tl-form tl))
                                 for fn = (macro-function s)
                                 when fn
                                   collect (cons s (or (gethash fn *macro-ids*)
                                                       (setf (gethash fn *macro-ids*)
                                                             (incf *macro-counter*)))))))))

(defun check-buffer (text package-name &key buffer-id clear-cache repl hints (types :default) boundaries)
  "BOUNDARIES: names of functions that should handle every error.
TYPES: :OFF, :CERTAIN, :RELAXED or :PEDANTIC for the type checker;
:DEFAULT goes by *TYPE-CHECK* and *TYPE-STRICTNESS*."
  (sb-thread:with-recursive-lock (*lock*)
    (let* ((*type-check* (if (eq types :default) *type-check* (not (eq types :off))))
           (*type-strictness* (case types
                                (:certain nil) (:relaxed :relaxed) (:pedantic :pedantic)
                                (t *type-strictness*)))
           (t0 (get-internal-real-time))
           (map (make-hash-table :test 'eq))
           (*holes* (make-hash-table))
           (*hole-counter* 0)
           (*text* text)
           (*read-evals* '())
           (now (get-universal-time))
           (old (let ((e (and buffer-id (gethash buffer-id *cache*))))
                  (if (and e (not clear-cache) (< (- now (car e)) *cache-ttl*)) (cdr e) (make-hash-table :test 'equal))))
           (new (make-hash-table :test 'equal))
           (diags '()) (compiled 0) (cached 0) (scratch '()) (ntls 0)
           (type-hints '()) (signals '()) (unscanned '()) (type-ms nil) (problems '())
           (missing-calls '()))         ; ranges of calls to what a missing package defines
      (unwind-protect
           (multiple-value-bind (tls read-diags scratch-alist)
               (read-toplevel-forms text (guess-package package-name) map)
             (setf scratch scratch-alist ntls (length tls))
             (when (and (nth-value 1 (resolve-package package-name))
                        ;; If the buffer's own DEFPACKAGE or IN-PACKAGE names it, the
                        ;; reader already handles it (or reports it at the IN-PACKAGE).
                        (notany (lambda (tl)
                                  (let ((f (tl-form tl)))
                                    (and (consp f) (member (car f) '(in-package defpackage))
                                         (consp (cdr f))
                                         (typep (second f) '(or symbol string))
                                         (string-equal (string (second f))
                                                       (clean-package-name package-name)))))
                                tls))
               ;; Otherwise a buffer checked in the wrong package just looks clean, or
               ;; full of confusing undefined-symbol warnings.
               (let ((p (form-start text 0)))
                 (push (list p (1+ p) :note
                             (format nil "Package ~A is not in the Lisp image, so this buffer was checked in CL-USER; load its DEFPACKAGE first"
                                     package-name)
                             nil)
                       read-diags)))
             (let ((*scratch-names* (mapcar (lambda (e)
                                              (cons (package-name (cdr e))
                                                    (if (consp (car e)) (string-upcase (caar e)) (package-name (car e)))))
                                            scratch-alist))
                   (ctx (collect-definitions tls)))
               (dolist (tl tls)
                 (let* ((form (tl-form tl))
                        (key (multiple-value-bind (macros consts stubs stub-names declares)
                                 (let ((*package* (tl-scratch tl))) (form-context form ctx))
                               (declare (ignore stub-names))
                               (concatenate 'string (subseq text (tl-start tl) (tl-end tl))
                                            (string (code-char 0))
                                            (context-key tl macros consts stubs declares))))
                        (hit (nth-value 1 (gethash key old)))
                        ;; (diagnostics . ranges), with positions from the form's start.
                        (entry (if hit
                                   (gethash key old)
                                   (multiple-value-bind (ds ranges) (compile-form tl ctx map)
                                     (incf compiled)
                                     (cons (mapcar (lambda (d)
                                                     (list* (- (first d) (tl-start tl)) (- (second d) (tl-start tl)) (cddr d)))
                                                   (append ds (loop for h in (tl-holes tl)
                                                                    when (hole-found h)
                                                                      collect (hole-diagnostic h tl text))))
                                           (loop for (start . end) in ranges
                                                 collect (cons (- start (tl-start tl)) (- end (tl-start tl))))))))
                        (rel (car entry)))
                   (loop for (start . end) in (cdr entry)
                         do (push (cons (+ start (tl-start tl)) (+ end (tl-start tl))) missing-calls))
                   (let ((re (find-if (lambda (p) (and (>= p (tl-start tl)) (< p (tl-end tl)))) *read-evals*)))
                     (when re
                       ;; Code read through #. was not evaluated, so what the compiler says
                       ;; here is unreliable: keep holes only, and say why.
                       (setf rel (cons (list (- re (tl-start tl)) (- (+ re 2) (tl-start tl)) :note
                                             "Not checked: this form uses #., which is not evaluated while checking" nil)
                                       (remove-if-not (lambda (d) (eq (third d) :hole)) rel)))))
                   (when hit (incf cached))
                   (setf (gethash key new) (cons rel (cdr entry)))
                   (dolist (d rel)
                     (push (list* (+ (first d) (tl-start tl)) (+ (second d) (tl-start tl)) (cddr d)) diags))))
               ;; The type checker sees every form each time: what it says about
               ;; one depends on the others, so its results aren't cached.
               (let ((t1 (get-internal-real-time)))
                 (multiple-value-bind (tdiags ths sigs probs)
                     (handler-case (type-check-tls tls ctx map text hints boundaries)
                       (error (c) (values nil nil nil (list (list nil nil nil c)))))
                   ;; Before the checker's own diagnostics join SBCL's.
                   (setf problems (problem-messages
                                   (remove-if (lambda (p)
                                                (and (first p)
                                                     (some (lambda (r) (overlapsp p (list (car r) (cdr r)))) missing-calls)))
                                              probs)
                                   diags)
                         tdiags (remove-if (lambda (d) (within-any-p (first d) (second d) missing-calls)) tdiags))
                   (when (types-function "CHECK-TOPLEVELS")
                     ;; (reveal-type x) is the checker's, not an undefined function.
                     (setf diags (remove-if (lambda (d)
                                              (and (eq (third d) :style-warning)
                                                   (search "undefined function" (fourth d) :test #'char-equal)
                                                   (search "reveal-type" (fourth d) :test #'char-equal)))
                                            diags)))
                   (dolist (d tdiags)
                     (unless (and (member (third d) '(:type-error :type-warning))
                                  (sbcl-says-the-same-p d diags))
                       (push d diags)))
                   (setf type-hints ths signals sigs
                         unscanned (ignore-errors (unscanned-systems)))
                   (when (types-function "CHECK-TOPLEVELS")
                     (setf type-ms (round (* 1000 (- (get-internal-real-time) t1))
                                          internal-time-units-per-second)))))
               ;; At a REPL prompt the input is usually unfinished while you type.
               (when repl
                 (setf read-diags (remove-if (lambda (d) (search "Unfinished form" (fourth d))) read-diags)))
               (setf diags (append (mapcar (lambda (d) (list* (first d) (second d) (third d)
                                                             (let ((m (fourth d)))
                                                               (loop for (scr . real) in *scratch-names*
                                                                     do (setf m (replace-all m scr real)))
                                                               m)
                                                             (cddddr d)))
                                           read-diags)
                                   (nreverse diags)))))
        (dolist (e scratch) (ignore-errors (delete-package (cdr e)))))
      (when buffer-id (setf (gethash buffer-id *cache*) (cons now new)))
      ;; Forget buffers not checked lately (closed, or idle), so the cache
      ;; doesn't grow for as long as the image lives.
      (loop for k being the hash-keys of *cache* using (hash-value e)
            when (>= (- now (car e)) *cache-ttl*) collect k into stale
            finally (dolist (k stale) (remhash k *cache*)))
      (list* :diagnostics diags
             :stats (list* :forms ntls :compiled compiled :cached cached
                           (append (and type-ms (list :type-ms type-ms))
                                   (list :ms (round (* 1000 (- (get-internal-real-time) t0))
                                                    internal-time-units-per-second))))
             (append (and problems (list :problems problems))
                     (and signals (list :signals signals))
                     (and unscanned (list :unscanned unscanned))
                     (and hints (list :hints type-hints)))))))


;;;; ------------------------------------------------------------------
;;;; Libraries: what can their functions signal?

(defun asdf-call (name &rest args)
  "Call ASDF's function NAME. ASDF may not be loaded, and we don't load it."
  (let ((f (and (find-package "ASDF") (find-symbol name "ASDF"))))
    (unless (and f (fboundp f)) (error "ASDF is not loaded"))
    (apply f args)))

(defun system-source-files (system dependencies)
  "The Lisp files of the ASDF system SYSTEM as built here, in load order;
those of what it depends on too, if DEPENDENCIES."
  (let ((source-file (find-symbol "CL-SOURCE-FILE" "ASDF")))
    (loop for c in (asdf-call "REQUIRED-COMPONENTS" (asdf-call "FIND-SYSTEM" system)
                              :other-systems dependencies)
          when (typep c source-file)
            collect (asdf-call "COMPONENT-PATHNAME" c))))

(defvar *scanned-systems* (make-hash-table :test 'equal)
  "Systems SCAN-SYSTEM has done, or tried to.")
(defvar *package-systems* (make-hash-table :test 'equal)
  "Package name -> name of the ASDF system it is from, or NIL.")

(defun function-system (name)
  "The loaded ASDF system whose directory has the source of the function NAME."
  (let ((path (ignore-errors
               (sb-introspect:definition-source-pathname
                (sb-introspect:find-definition-source (fdefinition name)))))
        (best nil) (length 0))
    (when path
      (let ((file (namestring (or (ignore-errors (truename path)) path))))
        (dolist (system (asdf-call "ALREADY-LOADED-SYSTEMS"))
          (let ((dir (ignore-errors
                      (namestring (truename (asdf-call "SYSTEM-SOURCE-DIRECTORY" system))))))
            ;; Systems can share a directory (conc, conc/net): the main one
            ;; has the shortest name.
            (when (and dir (eql (mismatch dir file) (length dir))
                       (or (> (length dir) length)
                           (and (= (length dir) length) best (< (length system) (length best)))))
              (setf best system length (length dir)))))))
    best))

(defun unscanned-systems ()
  "Loaded systems that the last check's buffer calls into, and that
SCAN-SYSTEM hasn't done."
  (let ((unknown (types-function "UNKNOWN-CALLEES")) (out '()))
    (when (and unknown (find-package "ASDF"))
      (dolist (name (funcall unknown) out)
        (let* ((package (symbol-package name)) (key (and package (package-name package))))
          (when (and key (not (sb-ext:package-locked-p package)))
            (multiple-value-bind (system known) (gethash key *package-systems*)
              (unless known
                (setf system (ignore-errors (function-system name))
                      (gethash key *package-systems*) system))
              (when (and system (not (gethash system *scanned-systems*)))
                (pushnew system out :test #'equal)))))))))

(defun condition-tree (names package-name operators)
  "SLYNK-CONDITIONS:CONDITION-TREE, for Emacs."
  (funcall (or (types-function "CONDITION-TREE")
               (error "The type checker, slynk-types, is not loaded"))
           names (guess-package package-name) operators))

(defun read-source-file (file)
  (flet ((try (format)
           (with-open-file (s file :external-format format)
             (let* ((text (make-string (file-length s))) (n (read-sequence text s)))
               (subseq text 0 n)))))
    (handler-case (try :utf-8) (error () (try :latin-1)))))

(defun scan-system (system &key (dependencies t))
  "Read the sources of the loaded ASDF system SYSTEM and what it depends on,
and work out what their functions can signal. Nothing is compiled or run,
except for macros being expanded.  Later checks use the result."
  (let ((scan (types-function "SCAN-TOPLEVELS")) (t0 (get-internal-real-time))
        (scratch '()) (items '()) (skipped '())
        (files (system-source-files system dependencies)))
    (unless scan (error "The type checker, slynk-types, is not loaded"))
    (setf (gethash system *scanned-systems*) t)
    (when dependencies
      (dolist (c (asdf-call "REQUIRED-COMPONENTS" (asdf-call "FIND-SYSTEM" system)
                            :other-systems t :component-type (find-symbol "SYSTEM" "ASDF")))
        (setf (gethash (asdf-call "COMPONENT-NAME" c) *scanned-systems*) t)))
    (sb-thread:with-recursive-lock (*lock*)
      (unwind-protect
           (let ((*error-output* (make-broadcast-stream)) (*holes* (make-hash-table)) (*hole-counter* 0))
             (dolist (file files)
               (handler-case
                   (multiple-value-bind (tls diags packages)
                       (read-toplevel-forms (read-source-file file) (find-package "CL-USER")
                                            (make-hash-table :test 'eq))
                     (setf scratch (append packages scratch))
                     (when diags (push (cons (namestring file) (fourth (first diags))) skipped))
                     (dolist (tl tls)
                       (push (list (tl-form tl) (tl-start tl) (tl-end tl) (tl-scratch tl)) items)))
                 (error (e) (push (cons (namestring file) (condition-message e)) skipped))))
             (multiple-value-bind (functions signalling problems)
                 (funcall scan (nreverse items) :opaque-macros *opaque-macros*)
               (list :files (length files) :functions functions :signalling signalling
                     :problems problems
                     ;; files read only up to a problem, with the problem
                     :incomplete (nreverse skipped)
                     :ms (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))
        (dolist (e scratch) (ignore-errors (delete-package (cdr e))))))))

;;;; ------------------------------------------------------------------
;;;; Out-of-sync marks: is what this buffer defines what the image is running?
;;;;
;;;; For each top-level definition the answer comes from the image alone:
;;;;  * not defined at all                               -> :missing
;;;;  * defined from another file, or evaluated directly -> :elsewhere
;;;;  * compiled with C-c C-c: SBCL keeps the exact text
;;;;    it compiled, so compare with the buffer's form    -> :synced / :edited
;;;;  * loaded from this file (C-c C-k, ASDF): if the file
;;;;    on disk is the one that was loaded, compare with it -> :synced / :edited
;;;;    if the file was saved after loading              -> :file-saved
;;;;  * the same text, but a macro or inline function in it
;;;;    has changed since it was compiled                -> :stale
;;;; Lambda lists and slot names are compared too, to say what changed.

(defun scratch-symbol-p (s)
  (or (null (symbol-package s))
      (search "SLYNK-FLYMAKE-SCRATCH-" (package-name (symbol-package s)))))

(defun same-form-p (a b)
  "Structural equality, treating new symbols from different scratch reads as equal by name."
  (cond ((and (consp a) (consp b))
         (and (same-form-p (car a) (car b)) (same-form-p (cdr a) (cdr b))))
        ((and (symbolp a) (symbolp b))
         (or (eq a b)
             (and (string= (symbol-name a) (symbol-name b))
                  (or (scratch-symbol-p a) (scratch-symbol-p b)))))
        ((and (stringp a) (stringp b)) (string= a b))
        ((or (consp a) (consp b)) nil)
        ;; Backquote commas are structures holding forms.
        ((and (comma-p a) (comma-p b))
         (and (eql (comma-kind a) (comma-kind b))
              (same-form-p (comma-expr a) (comma-expr b))))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'same-form-p a b)))
        (t (equalp a b))))

(defun definition-key (form)
  "Returns (values kind name) for a top-level definition, or NIL."
  (when (and (consp form) (consp (cdr form)))
    (let ((name (second form)))
      (case (car form)
        (defun (values :function name))
        (defmacro (values :macro name))
        (defgeneric (values :generic-function name))
        ((defvar defparameter) (values :variable name))
        (defconstant (values :constant name))
        (defstruct (values :structure (if (consp name) (car name) name)))
        (defclass (values :class name))
        (define-condition (values :condition name))
        (deftype (values :type name))
        (defmethod (values :method name))
        (defpackage (values :package name))))))

(defun definition-name-p (kind name)
  "Can NAME name a definition of KIND?  It is what is typed so far."
  (case kind
    ((:function :generic-function :method)
     (or (symbolp name)
         (and (consp name) (eq (car name) 'setf) (consp (cdr name)) (symbolp (second name)) (null (cddr name)))))
    (:package (package-designator-p name))
    (t (symbolp name))))

(defun ll-string (ll)
  (let ((*print-pretty* nil) (*print-case* :downcase))
    (prin1-to-string (loop for x in ll
                           for prev = nil then cur
                           for cur = x
                           unless (or (eq x '&environment) (eq prev '&environment)) collect x))))

(defun method-specializers (form)
  "Qualifiers and specializer classes of a DEFMETHOD form, or :unknown."
  (as-written
   (let* ((rest (cddr form))
         (qualifiers (loop while (and rest (atom (car rest))) collect (pop rest)))
         (ll (car rest)))
    (block nil
      (values qualifiers
              (loop for arg in ll
                    until (member arg lambda-list-keywords)
                    collect (if (and (consp arg) (consp (cdr arg)))
                                (let ((spec (second arg)))
                                  (if (symbolp spec) (or (find-class spec nil) (return :unknown)) (return :unknown)))
                                (find-class t))))))
   (values '() :unknown)))

(defun find-loaded-method (name form)
  "The method that the DEFMETHOD FORM for NAME defined, :UNKNOWN or NIL."
  (when (and (fboundp name) (typep (fdefinition name) 'generic-function))
    (multiple-value-bind (qualifiers specs) (method-specializers form)
      (cond ((eq specs :unknown) :unknown)
            ;; FIND-METHOD gets an error for another number of arguments.
            ((= (length specs)
                (length (sb-mop:generic-function-argument-precedence-order (fdefinition name))))
             (find-method (fdefinition name) qualifiers specs nil))))))

(defun present-in-image (kind name form)
   (ecase kind
     (:function (and (fboundp name) (not (and (symbolp name) (macro-function name)))))
     (:macro (and (symbolp name) (macro-function name) t))
     (:generic-function (and (fboundp name) (typep (fdefinition name) 'generic-function)))
     (:variable (eq (variable-kind name) :special))
     (:constant (eq (variable-kind name) :constant))
     (:structure (or (structure-p name)
                     ;; (:type list) and (:type vector) structs leave no description,
                     ;; only their functions.
                     (let ((ctor (and (symbol-package name)
                                      (find-symbol (format nil "MAKE-~A" (symbol-name name)) (symbol-package name)))))
                       (and ctor (fboundp ctor)))))
     ((:class :condition) (and (find-class name nil) t))
     (:type (sb-ext:defined-type-name-p name))
     (:package (and (find-package name) t))
     (:method (and (find-loaded-method name form) t))))

(defun shape-mismatch (kind name form)
  "A sentence saying how the loaded definition's shape differs, or NIL."
  (flet ((takes (loaded)
           (let ((here (as-written (ll-string (third form)) :malformed)) (loaded (ll-string loaded)))
             (unless (or (eq here :malformed) (string-equal loaded here))
               (format nil "the loaded one takes ~A, this one takes ~A" loaded here))))
         (slots (loaded specs)
           (let ((here (as-written (mapcar (lambda (sl) (symbol-name (if (consp sl) (car sl) sl)))
                                           (remove-if #'stringp specs))
                                   :malformed)))
             (unless (or (eq here :malformed) (equal loaded here))
               (format nil "the loaded one has slots ~(~{~A~^ ~}~), this one has ~(~{~A~^ ~}~)" loaded here)))))
    (case kind
      ((:function :macro) (takes (sb-introspect:function-lambda-list name)))
      (:generic-function (takes (sb-mop:generic-function-lambda-list (fdefinition name))))
      (:structure (when (structure-p name)
                    (slots (mapcar #'symbol-name (structure-slots name)) (as-written (cddr form)))))
      ((:class :condition)
       (slots (mapcar (lambda (sd) (symbol-name (sb-mop:slot-definition-name sd)))
                      (sb-mop:class-direct-slots (find-class name)))
              (as-written (fourth form)))))))

(defun introspect-type (kind)
  (case kind
    ((:function :macro :generic-function :variable :constant :structure :class :condition :type :method) kind)))

(defun definition-source (kind name)
  (let ((type (introspect-type kind)))
    (when type
      (first (sb-introspect:find-definition-sources-by-name name type)))))

(defun same-file-p (a b)
  (and a b
       (let ((ta (ignore-errors (probe-file a))) (tb (ignore-errors (probe-file b))))
         (if (and ta tb) (equal (namestring ta) (namestring tb)) (equal (namestring a) (namestring b))))))

(defun read-forms-by-key (text package)
  "Alist ((kind . name-string) . form) for the definitions in TEXT.
Second value: scratch packages to delete.  Third: alist (key . source text)."
  (let ((map (make-hash-table :test 'eq)) (out '()) (texts '()))
    (multiple-value-bind (tls diags scratch) (read-toplevel-forms text package map)
      (declare (ignore diags))
      (dolist (tl tls)
        (multiple-value-bind (kind name) (definition-key (tl-form tl))
          (when kind
            (let ((key (cons kind (let ((*package* (tl-scratch tl))) (prin1-to-string name)))))
              (push (cons key (tl-form tl)) out)
              (push (cons key (subseq text (tl-start tl) (min (length text) (tl-end tl)))) texts)))))
      (values (nreverse out) scratch (nreverse texts)))))

(defvar *loaded-snapshot-texts* (make-hash-table :test 'equal)
  "Like *LOADED-SNAPSHOTS*, with each definition's source text instead of its form:
namestring -> (file-date . ((kind . name) . text) ...).  For diffs.")

(defvar *loaded-snapshots* (make-hash-table :test 'equal)
  "file namestring -> (write-date . forms-by-key), read while the file on disk was the
one the image had loaded, so edits saved later can still be compared against it.")

(defun short-label (label shape)
  "LABEL, plus what SHAPE (a SHAPE-MISMATCH sentence or NIL) says changed."
  (if shape
      (format nil "~A · ~A" label (if (search "slots" shape) "slots" "args"))
      label))

;;; Stale: the text is loaded, but it was compiled with an older version of a
;;; macro or inline function.
;;;
;;; SBCL notes in compiled code which macros were expanded in it and which
;;; functions it calls, and every piece of code has a serial number.  A macro
;;; had to be there before the code that uses it: if it has the higher number,
;;; it was defined again since.  That isn't enough to call it changed, as
;;; compiling its file again gives it a new number too, so we remember a
;;; fingerprint of the code, and the number it had when that last changed.
;;;
;;; A function that a macro's expander calls matters as well, but may come
;;; later in the file, so there only a change that we saw counts.
;;;
;;; Not covered: variables that an expander reads, compiler macros, DEFTYPEs,
;;; and expansions outside a function, as in (defvar *x* (mac)).

(defvar *changes* (make-hash-table :test 'equal)
  "(MACROP . NAME) -> (serial fingerprint changed), CHANGED being the serial number
that the code had when its fingerprint last changed; 0 if we never saw that.")

(defvar *change-cache* nil "While finding stale code: (MACROP . NAME) -> LAST-CHANGE's values.")

(defun system-name-p (name)
  "Is the function or macro NAME part of SBCL?"
  (let* ((symbol (if (consp name) (second name) name))
         (package (and (symbolp symbol) (symbol-package symbol))))
    (or (null package)
        (eq package (find-package :cl))
        (eql 0 (search "SB-" (package-name package))))))

(defun inline-p (name)
  (cdr (assoc 'inline (nth-value 2 (sb-cltl2:function-information name)))))

(defun loaded-codes (macrop name)
  (cond (macrop (and (macro-function name) (function-codes (macro-function name))))
        ((and (fboundp name) (not (and (symbolp name) (or (macro-function name) (special-operator-p name)))))
         (function-codes (fdefinition name)))))

(defun own-change (macrop name codes in-user-p)
  "The serial number at which NAME, whose code is CODES, last changed.
IN-USER-P: its code goes in that of its users, so it was there before them."
  (if (null codes)
      0
      (let* ((key (cons macrop name)) (serial (reduce #'max codes :key #'code-serial))
             (old (gethash key *changes*)))
        (if (and old (= (first old) serial))
            (third old)
            ;; Added up, as methods come in any order.
            (let ((fingerprint (reduce #'+ codes :key #'code-fingerprint)))
              (third (setf (gethash key *changes*)
                           (list serial fingerprint
                                 (cond ((null old) (if in-user-p serial 0))
                                       ((= (second old) fingerprint) (third old))
                                       (t serial))))))))))

(defun inlined-names (codes)
  "What CODES got a copy of when compiled: a list of (MACROP . NAME)."
  (let ((out '()))
    (dolist (code codes (remove-duplicates out :test #'equal))
      (multiple-value-bind (macros functions) (code-uses code)
        (dolist (m macros) (unless (system-name-p m) (push (cons t m) out)))
        (dolist (f functions)
          (when (and (not (system-name-p f)) (inline-p f)) (push (cons nil f) out)))))))

(defun last-change (macrop name)
  "When the code that a use of the macro or inline function NAME is replaced with
last changed, as a serial number, and the name of what changed then."
  (let* ((key (cons macrop name)) (known (gethash key *change-cache*)))
    (when known (return-from last-change (values (first known) (second known))))
    (setf (gethash key *change-cache*) (list 0 name)) ; it may be recursive
    (let* ((codes (loaded-codes macrop name))
           (latest (own-change macrop name codes t)) (what name))
      (flet ((consider (change cause)
               (when (> change latest) (setf latest change what cause))))
        (if macrop
            (let ((seen (list name)))
              (labels ((calls (codes)
                         (dolist (code codes)
                           (dolist (f (nth-value 1 (code-uses code)))
                             ;; An inlined one is in CODES as it was.
                             (unless (or (member f seen :test #'equal) (system-name-p f) (inline-p f))
                               (push f seen)
                               (let ((codes (loaded-codes nil f)))
                                 (consider (own-change nil f codes nil) f)
                                 (calls codes)))))))
                (calls codes)))
            ;; Its source goes in, and is expanded there.
            (loop for (m . n) in (inlined-names codes)
                  do (multiple-value-call #'consider (last-change m n)))))
      (setf (gethash key *change-cache*) (list latest what))
      (values latest what))))

(defun stale-because (kind name form)
  "If the loaded definition has an old version of a macro or inline function in it,
returns (values name changed): that one, and what changed, itself or something it
uses."
  (let* ((codes (case kind
                  ((:function :macro) (loaded-codes (eq kind :macro) name))
                  (:method (let ((m (find-loaded-method name form)))
                             (and m (not (eq m :unknown)) (method-codes m))))))
         (serial (and codes (reduce #'min codes :key #'code-serial))))
    (loop for (macrop . used) in (inlined-names codes)
          do (multiple-value-bind (change what) (last-change macrop used)
               (when (and (> change serial) (not (equal used name)))
                 (return (values used what)))))))

(defun sync-status (text package-name &key file buffer)
  "Returns (:marks ((start end status message label) ...) :problems (string ...)).
A mark is for a top-level definition in TEXT whose state in the image could be
determined.  LABEL is a few words for inlay hints; MESSAGE is the full sentence.
:PROBLEMS are errors of our own, each with the forms that have no mark for it."
  (sb-thread:with-recursive-lock (*lock*)
    (let* ((map (make-hash-table :test 'eq))
           (*holes* (make-hash-table)) (*hole-counter* 0) (*read-evals* '()) (*text* text)
           (initial (guess-package package-name))
           ;; No such file: the buffer was never saved, or the Lisp is elsewhere.
           (file-date (and file (ignore-errors (file-write-date file))))
           (disk nil) (disk-read nil) (scratch-all '())
           (loaded-date-known nil) (loaded-date-value nil)
           (*change-cache* (make-hash-table :test 'equal))
           (out '()) (problems '()))
      (unwind-protect
           (multiple-value-bind (tls read-diags scratch) (read-toplevel-forms text initial map)
             (declare (ignore read-diags))
             (setf scratch-all scratch)
             (labels ((disk-forms ()
                        (unless disk-read
                          (setf disk-read t)
                          (handler-case
                              (multiple-value-bind (forms sc texts)
                                  (read-forms-by-key (read-source-file file) initial)
                                (setf disk forms scratch-all (append sc scratch-all))
                                (setf (gethash (namestring file) *loaded-snapshots*) (cons file-date forms)
                                      (gethash (namestring file) *loaded-snapshot-texts*) (cons file-date texts)))
                            (error (c) (setf disk c))))
                        ;; For each form that asks: without the file, nothing can
                        ;; be said about any of them.
                        (if (typep disk 'condition) (error disk) disk))
                      (snapshot-forms (date)
                        (let ((e (gethash (namestring file) *loaded-snapshots*)))
                          (and e (eql (car e) date) (cdr e))))
                      (loaded-date ()
                        ;; Variables and structs record no date; use the newest date
                        ;; recorded for anything else defined from this file.
                        (if loaded-date-known loaded-date-value
                            (setf loaded-date-known t loaded-date-value (compute-loaded-date))))
                      (compute-loaded-date ()
                        (let ((best nil))
                          (dolist (tl tls best)
                            (multiple-value-bind (kind name) (definition-key (tl-form tl))
                              (when (member kind '(:function :macro :generic-function))
                                ;; An error is noted with that form itself.
                                (let ((src (ignore-errors (definition-source kind name))))
                                  (when (and src (sb-introspect:definition-source-pathname src)
                                             ;; C-c C-c'd definitions carry the compile time, not the file's
                                             (not (getf (sb-introspect:definition-source-plist src) :emacs-string))
                                             (same-file-p (sb-introspect:definition-source-pathname src) file))
                                    (let ((d (sb-introspect:definition-source-file-write-date src)))
                                      (when (and d (or (null best) (> d best))) (setf best d))))))))))
                      (emit (tl status label fmt &rest args)
                        (push (list (tl-start tl) (tl-end tl) status (apply #'format nil fmt args) label)
                              out))
                      (emit-loaded (tl kind name how)
                        (multiple-value-bind (used changed) (stale-because kind name (tl-form tl))
                          (let ((*print-case* :downcase))
                            (if used
                                (emit tl :stale (format nil "stale · ~A changed" changed)
                                      "~A, but ~A changed since~@[ (~A uses it)~]: compile this again to use the new one"
                                      how changed (and (not (equal used changed)) used))
                                (emit tl :synced "synced" "~A" how)))))
                      (mark (tl kind name form)
                       (let* ((pname (let ((*print-case* :downcase)) (prin1-to-string name)))
                              (shape (and (present-in-image kind name form) (shape-mismatch kind name form))))
                         (cond
                           ((not (present-in-image kind name form))
                            (emit tl :missing "not loaded" "Not loaded: ~A isn't defined in your Lisp yet" pname))
                           ((member kind '(:package :method))
                            (emit-loaded tl kind name "Loaded"))
                           (t
                            (let* ((src (definition-source kind name))
                                   (plist (and src (sb-introspect:definition-source-plist src)))
                                   (origin (or (getf plist :emacs-filename)
                                               (and src (sb-introspect:definition-source-pathname src)
                                                    (namestring (sb-introspect:definition-source-pathname src)))))
                                   (compiled-string (getf plist :emacs-string))
                                   (src-date (or (and src (sb-introspect:definition-source-file-write-date src))
                                                 (and origin file (same-file-p origin file) (loaded-date)))))
                              (cond
                                ((and src (null origin))
                                 (emit tl :elsewhere (short-label "from REPL" shape) "The loaded ~A was evaluated directly (REPL or C-M-x), not compiled from this file~@[; ~A~]" pname shape))
                                ((and origin file (not (same-file-p origin file))
                                      (not (equal (getf plist :emacs-buffer) buffer)))
                                 (emit tl :elsewhere (short-label (format nil "from ~A" (file-namestring origin)) shape)
                                       "The loaded ~A comes from ~A~@[; ~A~]" pname (file-namestring origin) shape))
                                (compiled-string
                                 (let ((then (ignore-errors
                                              (let ((*readtable* (make-source-readtable (make-hash-table :test 'eq)))
                                                    (*read-eval* nil))
                                                (read-from-string compiled-string)))))
                                   (if (if then (same-form-p then form)
                                           ;; It can't be read any more.
                                           (string= (string-trim '(#\Space #\Newline #\Tab) compiled-string)
                                                    (subseq text (tl-start tl) (min (length text) (tl-end tl)))))
                                       (emit-loaded tl kind name "Compiled from this text")
                                       (emit tl :edited (short-label "edited" shape) "Edited since you compiled it~@[; ~A~]" shape))))
                                ((and src-date file-date (> file-date src-date) (snapshot-forms src-date))
                                 ;; Saved since loading, but we saw the loaded version earlier.
                                 (let ((then (cdr (assoc (cons kind (prin1-to-string name)) (snapshot-forms src-date) :test #'equal))))
                                   (cond ((null then) (emit tl :edited "new since load" "Not in the loaded version of this file"))
                                         ((same-form-p then form) (emit-loaded tl kind name "Loaded from this text"))
                                         (t (emit tl :edited (short-label "edited" shape) "Edited since the file was loaded~@[; ~A~]" shape)))))
                                ((and src-date file-date (> file-date src-date))
                                 (emit tl :file-saved (short-label "file newer" shape) "The file was saved after this was loaded~@[; ~A~]" shape))
                                ((and src-date file-date (= file-date src-date))
                                 (let ((then (cdr (assoc (cons kind (prin1-to-string name)) (disk-forms) :test #'equal))))
                                   (cond ((null then) (emit tl :edited "new since load" "Not in the loaded version of this file"))
                                         ((same-form-p then form) (emit-loaded tl kind name "Loaded from this text"))
                                         (t (emit tl :edited (short-label "edited" shape) "Edited since the file was loaded~@[; ~A~]" shape)))))
                                (shape (emit tl :edited (short-label "out of sync" shape) "Out of sync: ~A" shape)))))))))
               (dolist (tl tls)
                 (let ((*package* (tl-scratch tl)) (form (tl-form tl)))
                   (multiple-value-bind (kind name) (definition-key form)
                     (when (and kind (definition-name-p kind name))
                       (handler-case (mark tl kind name form)
                         ;; Ours, not the user's: no mark is better than a wrong
                         ;; one, but say so.
                         (error (c)
                           (push (list (tl-start tl) (tl-end tl) (prin1-to-string name) c) problems))))))))
             ;; While the scratch packages are there to print symbols with.
             (setf problems (problem-messages (nreverse problems) '())))
        (dolist (e scratch-all) (ignore-errors (delete-package (cdr e)))))
      (append (list :marks (nreverse out))
              (and problems (list :problems problems))))))


;;;; ------------------------------------------------------------------
;;;; The loaded text of one definition, for diffs.

(defun file-form-text (path key package loaded-date snap-name add-scratch)
  "(:text TEXT :origin WHERE) for definition KEY as loaded from PATH, or (:none WHY).
LOADED-DATE is the file date recorded when it was loaded; SNAP-NAME the
*LOADED-SNAPSHOT-TEXTS* key for the file."
  (let* ((snap (gethash snap-name *loaded-snapshot-texts*))
         (from-snap (and snap loaded-date (eql (car snap) loaded-date)
                         (cdr (assoc key (cdr snap) :test #'equal))))
         (disk-date (ignore-errors (file-write-date path))))
    (cond (from-snap
           (list :text from-snap :origin (format nil "~A as loaded" (file-namestring path))))
          ((and disk-date (or (null loaded-date) (<= disk-date loaded-date)))
           ;; The file on disk is the one that was loaded.
           (let ((dtext (and disk-date (read-source-file path))))
             (if (null dtext)
                 (list :none (format nil "Can't read ~A" (namestring path)))
                 (multiple-value-bind (forms sc texts) (read-forms-by-key dtext package)
                   (declare (ignore forms))
                   (funcall add-scratch sc)
                   (let ((tx (cdr (assoc key texts :test #'equal))))
                     (if tx
                         (list :text tx :origin (file-namestring path))
                         (list :none (format nil "Not found in ~A" (file-namestring path)))))))))
          (t (list :none (format nil "~A was saved after it was loaded, and the loaded text wasn't kept"
                                 (file-namestring path)))))))

(defun loaded-source (text package-name start &key file buffer)
  "What the image runs for the definition at offset START of TEXT:
(:text STRING :origin WHERE), or (:none REASON)."
  (declare (ignore buffer))
  (sb-thread:with-recursive-lock (*lock*)
    (let ((map (make-hash-table :test 'eq))
          (*holes* (make-hash-table)) (*hole-counter* 0) (*read-evals* '()) (*text* text)
          (initial (guess-package package-name))
          (scratch-all '()))
      (unwind-protect
           (multiple-value-bind (tls diags scratch) (read-toplevel-forms text initial map)
             (declare (ignore diags))
             (setf scratch-all scratch)
             (let ((tl (find-if (lambda (tl) (and (<= (tl-start tl) start) (< start (tl-end tl)))) tls)))
               (if (null tl)
                   (list :none "No definition there")
                   (let ((*package* (tl-scratch tl)) (form (tl-form tl)))
                     (multiple-value-bind (kind name) (definition-key form)
                       (cond
                         ((not (and kind (definition-name-p kind name))) (list :none "Not a definition"))
                         ((not (present-in-image kind name form))
                          (list :none "Not loaded, so there is nothing to compare with"))
                         (t
                          (let* ((key (cons kind (prin1-to-string name)))
                                 (src (definition-source kind name))
                                 (plist (and src (sb-introspect:definition-source-plist src)))
                                 (path (and src (sb-introspect:definition-source-pathname src))))
                            (cond
                              ((getf plist :emacs-string)
                               (list :text (getf plist :emacs-string)
                                     :origin (format nil "compiled from ~A"
                                                     (or (getf plist :emacs-buffer) "Emacs"))))
                              (path
                               (file-form-text path key initial
                                               (sb-introspect:definition-source-file-write-date src)
                                               (if (and file (same-file-p path file))
                                                   (namestring file)
                                                   (namestring path))
                                               (lambda (sc) (setf scratch-all (append sc scratch-all)))))
                              (src (list :none "Evaluated directly (REPL or C-M-x); no source was kept"))
                              (t (list :none "SBCL recorded no source for this definition")))))))))))
        (dolist (e scratch-all) (ignore-errors (delete-package (cdr e))))))))


;;;; ------------------------------------------------------------------
;;;; Keeping slynk's indentation cache away from scratch packages.
;;;;
;;;; Slynk's indentation thread walks LIST-ALL-PACKAGES and calls FIND-SYMBOL
;;;; on each, while checks make and delete scratch packages in other threads:
;;;; a package deleted in between signals PACKAGE-DOES-NOT-EXIST in that
;;;; thread.  And since every check changes the set of packages, slynk would
;;;; also rescan every symbol in the image after each one.

(defun scratch-package-p (package)
  "True for our scratch packages, and for deleted packages (no name)."
  (let ((name (package-name package)))
    (or (null name) (eql 0 (search "SLYNK-FLYMAKE-SCRATCH-" name)))))

(defun real-packages ()
  (remove-if #'scratch-package-p (list-all-packages)))

(defun slynk-fn (name)
  "Slynk's function NAME, or NIL when slynk isn't loaded."
  (let* ((pkg (find-package :slynk))
         (sym (and pkg (find-symbol name pkg))))
    (and sym (fboundp sym) sym)))

(defun install-slynk-indentation-guards ()
  (let ((symbol-packages (slynk-fn "SYMBOL-PACKAGES"))
        (need-full (slynk-fn "NEED-FULL-INDENTATION-UPDATE-P"))
        (handle (slynk-fn "HANDLE-INDENTATION-CACHE-REQUEST"))
        (cached-packages (slynk-fn "CONNECTION-INDENTATION-CACHE-PACKAGES")))
    (when symbol-packages
      (wrap-function
       symbol-packages 'slynk-flymake
       (lambda (fn symbol)
         (declare (ignore fn))
         (let ((string (string symbol)))
           (loop for p in (real-packages)
                 when (eq symbol (handler-case (find-symbol string p)
                                   (package-error () nil)))
                   collect p)))))
    (when (and need-full cached-packages)
      (wrap-function
       need-full 'slynk-flymake
       (lambda (fn connection)
         (declare (ignore fn))
         (set-difference (real-packages) (funcall cached-packages connection)))))
    (when handle
      (wrap-function
       handle 'slynk-flymake
       (lambda (fn connection request)
         (unless (and (consp request)
                      (string= (string (car request)) "SYNC-INDENTATION")
                      (packagep (second request))
                      (scratch-package-p (second request)))
           ;; A package can still vanish under DO-ALL-SYMBOLS; just scan again.
           (loop repeat 3
                 do (handler-case (return (funcall fn connection request))
                      (package-error () nil)))))))))

(install-slynk-indentation-guards)

;; Slynk module: `slynk-require' checks for this (see sly-cl-forms-require).
(provide :slynk-flymake)
