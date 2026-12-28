;;;; typed-completion.lisp -- type-aware completion and type-at-point for
;;;; SLY and SLIME, using SBCL's own compiler as the type checker.
;;;;
;;;; Prototype, SBCL only.  Needs neither swank nor slynk to load; the
;;;; adapters at the end look the editor packages up by name at run time.
;;;;
;;;; The idea: take the text of the toplevel form from its start up to
;;;; point, replace the symbol being typed with a "hole" form, close the
;;;; open parens, and COMPILE it (no evaluation).  The hole is a macro
;;;; that sees the lexical environment, so it knows which local variables
;;;; are in scope, and it expands into a call to a function with a
;;;; DERIVE-TYPE optimizer.  When SBCL runs that optimizer it has already
;;;; done type inference and constraint propagation, so it hands us:
;;;;   - the derived type of every local variable at the hole, and
;;;;   - what the hole's value flows into: a type check (CAST) whose type
;;;;     is the expected type, or a call to a user function, or a return.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defpackage #:typed-completion
  (:use #:cl)
  (:export #:analyze #:completions #:types-at-point #:uninstall))

(in-package #:typed-completion)

;;; ------------------------------------------------------------------
;;; The probe

(defvar *probe* nil
  "Set by the derive-type optimizer of %HOLE-FN: the last observation.")

(defvar *probe-component* nil
  "The compiler component that holds the hole.")

(defvar *probe-timeout* 0.5
  "Seconds allowed for one compile of the form at point.")

(sb-c:defknown %hole-fn (t t &rest t) t () :overwrite-fndb-silently t)

(defun %hole-fn (var-names fun-names &rest values)
  (declare (ignore var-names fun-names values))
  nil)

(defun lvar-keyword-before (lvar args)
  "If the argument just before LVAR in ARGS is a constant keyword, return it."
  (let ((pos (position lvar args)))
    (when (and pos (> pos 0))
      (let ((prev (nth (1- pos) args)))
        (when (sb-c::constant-lvar-p prev)
          (let ((v (sb-c::lvar-value prev)))
            (and (keywordp v) v)))))))

(defun describe-destination (lvar)
  "What does the value of LVAR flow into?"
  (let ((dest (and lvar (sb-c::lvar-dest lvar))))
    (cond ((null dest) (list :unused))
          ((sb-c::cast-p dest)
           (list :check (sb-kernel:single-value-type
                         (sb-c::cast-asserted-type dest))))
          ((and (sb-c::basic-combination-p dest)
                (not (eq lvar (sb-c::basic-combination-fun dest))))
           (let* ((args (sb-c::basic-combination-args dest))
                  (name (ignore-errors
                         (sb-c::lvar-fun-name
                          (sb-c::basic-combination-fun dest) t))))
             (list :call name (position lvar args)
                   (lvar-keyword-before lvar args))))
          ((sb-c::return-p dest) (list :return))
          ((sb-c::if-p dest) (list :test))
          (t (list :other (type-of dest))))))

(sb-c:defoptimizer (%hole-fn derive-type) ((var-names fun-names &rest values) node)
  (ignore-errors
   (setf *probe-component* (sb-c::node-component node))
   (let* ((vnames (sb-c::lvar-value var-names))
          (fnames (sb-c::lvar-value fun-names))
          (n (length vnames)))
     (setf *probe*
           (list :vars (loop for name in vnames
                             for lv in values
                             collect (cons name (sb-c::lvar-type lv)))
                 :funs (loop for name in fnames
                             for lv in (nthcdr n values)
                             collect (cons name (sb-c::lvar-type lv)))
                 :dest (describe-destination (sb-c::node-lvar node))))))
  nil)

(defmacro %hole (&environment env)
  (let ((vars '()) (funs '()))
    (loop for (name . what) in (sb-c::lexenv-vars env)
          when (and (typep what 'sb-c::lambda-var)
                    (symbol-package name)   ; skip gensyms from macros
                    (not (member name vars)))
            do (push name vars))
    (loop for (name . what) in (sb-c::lexenv-funs env)
          when (and (typep what 'sb-c::functional)
                    (symbolp name) (symbol-package name)
                    (not (member name funs)))
            do (push name funs))
    (setf vars (nreverse vars) funs (nreverse funs))
    `(%hole-fn ',vars ',funs ,@vars ,@(loop for f in funs collect `#',f))))

;;; ------------------------------------------------------------------
;;; Turning editor text into a form with a hole

(defun symbol-char-p (c)
  (not (or (member c '(#\( #\) #\' #\` #\, #\" #\; #\Space #\Tab
                       #\Newline #\Return #\Page))
           (char= c #\Nul))))

(defun split-prefix (text)
  "Return (values HEAD PREFIX): PREFIX is the partial symbol at the end."
  (let ((start (length text)))
    (loop while (and (> start 0) (symbol-char-p (char text (1- start))))
          do (decf start))
    ;; Don't take a #\x character literal's tail as a prefix.
    (values (subseq text 0 start) (subseq text start))))

(defun open-depth (text)
  "Count unclosed parens in TEXT, skipping strings, comments, |..| and #\\x."
  (let ((depth 0) (i 0) (n (length text)))
    (loop while (< i n) do
      (let ((c (char text i)))
        (cond ((char= c #\;)
               (loop while (and (< i n) (char/= (char text i) #\Newline))
                     do (incf i)))
              ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
               (let ((end (search "|#" text :start2 (+ i 2))))
                 (setf i (if end (1+ end) n))))
              ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\\))
               (incf i 2))              ; skip the character after #\
              ((char= c #\")
               (incf i)
               (loop while (and (< i n) (char/= (char text i) #\"))
                     do (when (char= (char text i) #\\) (incf i))
                        (incf i)))
              ((char= c #\|)
               (incf i)
               (loop while (and (< i n) (char/= (char text i) #\|))
                     do (incf i)))
              ((char= c #\() (incf depth))
              ((char= c #\)) (decf depth))))
      (incf i))
    depth))

(defun operator-position-p (head)
  "True when HEAD ends with an open paren, i.e. we're completing the operator."
  (let ((trimmed (string-right-trim '(#\Space #\Tab #\Newline) head)))
    (and (plusp (length trimmed))
         (char= (char trimmed (1- (length trimmed))) #\()
         (not (and (>= (length trimmed) 3)
                   (string= "#\\" trimmed :start2 (- (length trimmed) 3)
                                          :end2 (1- (length trimmed))))))))

(defun function-reference-p (head)
  (let ((trimmed (string-right-trim '(#\Space #\Tab #\Newline) head)))
    (and (>= (length trimmed) 2)
         (string= "#'" trimmed :start2 (- (length trimmed) 2)))))

(defun holed-text (head operator-p)
  "Text with the hole in place of the symbol being completed, parens closed."
  (let* ((head (if operator-p
                   (let ((tr (string-right-trim '(#\Space #\Tab #\Newline) head)))
                     (subseq tr 0 (1- (length tr))))
                   head))
         (head (if (function-reference-p head)
                   (let ((tr (string-right-trim '(#\Space #\Tab #\Newline) head)))
                     (subseq tr 0 (- (length tr) 2)))
                   head))
         (depth (max 0 (open-depth head))))
    (concatenate 'string head " (typed-completion::%hole)"
                 (make-string depth :initial-element #\)))))

(defun tree-find (sym tree)
  (labels ((walk (x)
             (cond ((eq x sym) (return-from tree-find t))
                   ((consp x) (walk (car x)) (walk (cdr x))))))
    (walk tree)
    nil))

(defun rewrite-known-constructors (form)
  "SBCL derives T for (make-instance 'foo).  Tell it the class."
  (labels ((walk (x)
             (cond ((atom x) x)
                   ((and (eq (car x) 'make-instance)
                         (consp (cdr x))
                         (consp (second x))
                         (eq (car (second x)) 'quote)
                         (symbolp (second (second x)))
                         (find-class (second (second x)) nil))
                    `(the ,(second (second x))
                          (make-instance ,@(mapcar #'walk (cdr x)))))
                   ((eq (car x) 'quote) x)
                   (t (let ((tail (cdr x)))
                        (if (listp tail)
                            (cons (walk (car x)) (mapcar #'walk tail))
                            x))))))
    (walk form)))

(defun read-holed-form (text package)
  "Read TEXT in PACKAGE.  Returns the form and a list of symbols that the
read interned and that should be uninterned afterwards."
  (let ((before (make-hash-table :test 'eq))
        (new '()))
    (do-symbols (s package) (setf (gethash s before) t))
    (let* ((*package* package)
           (*read-eval* nil)
           (form (read-from-string text)))
      (do-symbols (s package)
        (when (and (eq (symbol-package s) package)
                   (not (gethash s before)))
          (push s new)))
      (values form new))))

(defvar *probing* nil)

;;; Type inference is done by the time SBCL starts IR2 conversion (code
;;; generation), so stop there.  Saves about a third on big forms.  Guarded
;;; by *PROBING*, so ordinary compiles are untouched, and only stops for the
;;; component that holds the hole: compiling (MAKE-INSTANCE 'FOO) can compile
;;; a constructor function along the way, and that one must finish.
(unless (sb-int:encapsulated-p 'sb-c::ir2-convert 'typed-completion-stop)
  (sb-int:encapsulate 'sb-c::ir2-convert 'typed-completion-stop
                      (lambda (f &rest args)
                        (if (and *probing* *probe-component*
                                 (eq (first args) *probe-component*))
                            (throw 'probe-done nil)
                            (apply f args)))))

(defun uninstall ()
  "Remove the wrapper this file put around SBCL's IR2-CONVERT.
Loading the file again puts it back."
  (when (sb-int:encapsulated-p 'sb-c::ir2-convert 'typed-completion-stop)
    (sb-int:unencapsulate 'sb-c::ir2-convert 'typed-completion-stop))
  t)

(defun probe-form (form)
  "Compile FORM (never run it) and return what the hole saw, or NIL."
  (let ((*probe* nil) (*probe-component* nil))
    (handler-case
        (sb-ext:with-timeout *probe-timeout*
          (handler-bind ((warning #'muffle-warning))
            (let ((*error-output* (make-broadcast-stream))
                  (*standard-output* (make-broadcast-stream))
                  (*probing* t))
              (catch 'probe-done
                (compile nil `(lambda () ,form))))))
      (sb-ext:timeout () (return-from probe-form (list :error :timeout)))
      (error (e) (return-from probe-form
                   (list :error (princ-to-string e)))))
    (or *probe* (list :error :unreachable))))

;;; ------------------------------------------------------------------
;;; Expected type from a call to a function that SBCL doesn't check

(defun ftype-arg-type (ftype-spec pos keyword)
  "Pick the declared type of argument POS (or of KEYWORD) out of a
(FUNCTION args values) specifier."
  (when (and (consp ftype-spec) (eq (car ftype-spec) 'function)
             (listp (second ftype-spec)))
    (let ((args (second ftype-spec)) (i 0) (mode :required))
      (dolist (a args)
        (case a
          ((&optional &rest &key) (setf mode a))
          (&allow-other-keys)
          (t (case mode
               ((:required &optional)
                (when (and (null keyword) (= i pos)) (return-from ftype-arg-type a))
                (incf i))
               (&rest (when (and (null keyword) (>= pos i))
                        (return-from ftype-arg-type a)))
               (&key (when (and keyword (consp a) (eq (first a) keyword))
                       (return-from ftype-arg-type (second a)))))))))
    nil))

(defun gf-arg-type (gf pos)
  "Union of the specializers at POS over GF's methods."
  (let ((specs '()))
    (dolist (m (sb-mop:generic-function-methods gf))
      (let ((s (nth pos (sb-mop:method-specializers m))))
        (cond ((null s))
              ((typep s 'sb-mop:eql-specializer)
               (push `(eql ,(sb-mop:eql-specializer-object s)) specs))
              ((eq (class-name s) t) (return-from gf-arg-type nil))
              (t (push (class-name s) specs)))))
    (and specs `(or ,@(remove-duplicates specs :test #'equal)))))

(defun expected-from-call (name pos keyword)
  (when (and name pos (fboundp name) (not (macro-function name)))
    (let ((fn (fdefinition name)))
      (if (typep fn 'generic-function)
          (values (and (not keyword) (gf-arg-type fn pos)) :method-specializers)
          (values (ftype-arg-type (ignore-errors (sb-introspect:function-type name))
                                  pos keyword)
                  :ftype)))))

;;; ------------------------------------------------------------------
;;; Analysis

(defun ctype (spec)
  (and spec (ignore-errors (sb-kernel:specifier-type spec))))

(defvar *display-package* (find-package :cl-user)
  "Package that type names are printed relative to (the buffer's).")

(defun pretty-type (ctype)
  "A short, readable name for CTYPE."
  (cond ((null ctype) nil)
        ((not (sb-kernel:ctype-p ctype)) (princ-to-string ctype))
        (t
         (let ((named (find-if (lambda (s)
                                 (sb-kernel:type= ctype (sb-kernel:specifier-type s)))
                               '(fixnum sb-int:index bit boolean character
                                 simple-string string list cons null t))))
           (cond ((eq named 'sb-int:index) "index")
                 (t (string-downcase
                     (with-standard-io-syntax
                       (let ((*package* *display-package*))
                         (prin1-to-string
                          (cond (named named)
                                ((sb-kernel:csubtypep
                                  ctype (sb-kernel:specifier-type 'simple-string))
                                 'simple-string)
                                (t (sb-kernel:type-specifier ctype)))))))))))))

(defvar *cache* (cons nil nil)
  "One entry: ((head . package) . result).  As you type, only the prefix
changes, so the compile runs once per completion spot, not per keystroke.")

(defun analyze (text package-name)
  (multiple-value-bind (head prefix) (split-prefix text)
    (let ((key (cons head package-name)))
      (if (equal key (car *cache*))
          (list* :prefix prefix (cdr *cache*))
          (let ((r (analyze-1 text package-name)))
            (setf *cache* (cons key r))
            r)))))

(defun analyze-1 (text package-name)
  "Analyze TEXT, the toplevel form from its start up to point.
Returns a plist:
 :prefix        the partial symbol being typed
 :position      :argument, :operator or :function-reference
 :expected      ctype the value at point should have, or NIL
 :expected-from :check (SBCL's own type check), :ftype, :method-specializers
 :vars          ((name . ctype) ...) locals in scope, innermost first
 :funs          ((name . ctype) ...) local functions in scope
 :error         why the compiler gave nothing, if it didn't"
  (let ((package (or (find-package (string-upcase package-name))
                     (find-package package-name)
                     *package*)))
    (multiple-value-bind (head prefix) (split-prefix text)
      (let* ((operator-p (operator-position-p head))
             (fref-p (and (not operator-p) (function-reference-p head)))
             (result (list :prefix prefix
                           :position (cond (operator-p :operator)
                                           (fref-p :function-reference)
                                           (t :argument)))))
        (multiple-value-bind (form new-symbols)
            (handler-case (read-holed-form (holed-text head operator-p) package)
              (error (e)
                (return-from analyze-1
                  (list* :error (format nil "read: ~a" e) result))))
          (unwind-protect
               (if (tree-find 'load-time-value form)
                   (list* :error "form uses LOAD-TIME-VALUE; not compiling" result)
                   (let ((probe (probe-form (rewrite-known-constructors form))))
                     (if (getf probe :error)
                         (list* :error (getf probe :error) result)
                         (destructuring-bind (kind &rest more) (getf probe :dest)
                           (multiple-value-bind (expected from)
                               (case kind
                                 (:check (values (first more) :check))
                                 (:call (multiple-value-bind (spec src)
                                            (apply #'expected-from-call more)
                                          (values (ctype spec) src))))
                             (list* :expected (and expected
                                                   (not (eq expected sb-kernel:*universal-type*))
                                                   expected)
                                    :expected-from from
                                    :destination (getf probe :dest)
                                    :vars (getf probe :vars)
                                    :funs (getf probe :funs)
                                    result))))))
            (dolist (s new-symbols) (unintern s package))))))))

;;; ------------------------------------------------------------------
;;; Global symbols: what type do they give?

(defun function-return-ctype (symbol)
  (when (and (fboundp symbol) (not (macro-function symbol))
             (not (special-operator-p symbol))
             (not (typep (fdefinition symbol) 'generic-function)))
    (let ((spec (ignore-errors (sb-introspect:function-type symbol))))
      (when (and (consp spec) (eq (car spec) 'function))
        (let ((v (third spec)))
          (cond ((eq v '*) nil)
                ((and (consp v) (eq (car v) 'values))
                 (let ((first (second v)))
                   (and first (not (member first '(&optional &rest)))
                        (ctype first))))
                (t (ctype v))))))))

(defun variable-ctype (symbol)
  "Declared type of a global variable, else the class of its value."
  (cond ((keywordp symbol) (ctype `(eql ,symbol)))
        ((not (boundp symbol)) nil)
        (t (let ((declared (sb-int:info :variable :type symbol)))
             (if (and declared (not (eq declared sb-kernel:*universal-type*)))
                 declared
                 (let ((v (symbol-value symbol)))
                   (if (constantp symbol)
                       (sb-kernel:ctype-of v)
                       (ctype (class-name (class-of v))))))))))

(defun fun-type-return (ctype)
  (when (sb-kernel:fun-type-p ctype)
    (let ((r (sb-kernel:fun-type-returns ctype)))
      (and r (sb-kernel:single-value-type r)))))

(defun match (have expected)
  "How well does a value of type HAVE fit EXPECTED?
:yes, :no, :maybe, or NIL when there's nothing to compare."
  (cond ((or (null expected) (null have)) nil)
        ((eq have sb-kernel:*universal-type*) nil)
        (t (multiple-value-bind (sub certain) (sb-kernel:csubtypep have expected)
             (cond (sub :yes)
                   ((let ((i (sb-kernel:type-intersection have expected)))
                      (eq i sb-kernel:*empty-type*))
                    :no)
                   ((not certain) :maybe)
                   (t :maybe))))))

;;; ------------------------------------------------------------------
;;; Ranking

(defstruct cand
  name          ; string to insert
  symbol        ; the symbol, or NIL for a local
  kind          ; :local :local-fun :var :const :keyword :fn :macro :special-op
  type          ; ctype it produces (value, or return value)
  fit           ; :yes :maybe :no NIL
  base          ; backend score (flex), higher is better
  chunks)       ; flex match chunks for SLY

(defun symbol-kind (s)
  (cond ((keywordp s) :keyword)
        ((special-operator-p s) :special-op)
        ((macro-function s) :macro)
        ((fboundp s) :fn)
        ((and (boundp s) (constantp s)) :const)
        ((boundp s) :var)
        (t nil)))

(defun value-kind-p (kind) (member kind '(:local :var :const :keyword)))
(defun callable-kind-p (kind) (member kind '(:local-fun :fn :macro :special-op)))

(defun tier (c position prefix)
  "Coarse order, smaller is better:
 0 locals that fit or might fit, 1 locals that can't fit,
 2 globals that fit the expected type and whose name starts with what you
   typed (so a fuzzy matcher's strong but untyped hits don't bury them),
 3 other globals, 4 symbols of the wrong kind for this position (a
   function name in argument position is a variable reference)."
  (let* ((kind (cand-kind c))
         (local (member kind '(:local :local-fun))))
    (cond ((not (ecase position
                  (:argument (value-kind-p kind))
                  (:operator (callable-kind-p kind))))
           4)
          (local (if (eq (cand-fit c) :no) 1 0))
          ((and (eq (cand-fit c) :yes) (not (eq kind :const))
                (prefix-matches-p prefix (cand-name c)))
           2)
          (t 3))))

(defparameter *fit-weight*
  '((:yes . 2.0) (:maybe . 1.0) (nil . 1.0) (:no . 0.25))
  "How much a type fit multiplies the matcher's own score.  A boost, not a
filter: a strong name match with no type info can still beat a weak name
match that fits, the way rust-analyzer weighs relevance.")

(defun weighted-score (c)
  (* (or (cand-base c) 1.0)
     (if (and (eq (cand-fit c) :yes) (eq (cand-kind c) :const))
         1.0                      ; BOOLE-1 & co fit any integer; no boost
         (cdr (assoc (cand-fit c) *fit-weight*)))))

(defun prefix-matches-p (prefix name)
  (and (<= (length prefix) (length name))
       (string-equal prefix name :end2 (length prefix))))

(defun local-candidates (info)
  (let ((prefix (getf info :prefix)) (out '()))
    (loop for (name . type) in (getf info :vars)
          for str = (string-downcase (symbol-name name))
          when (prefix-matches-p prefix str)
            do (push (make-cand :name str :kind :local :type type) out))
    (loop for (name . type) in (getf info :funs)
          for str = (string-downcase (symbol-name name))
          when (prefix-matches-p prefix str)
            do (push (make-cand :name str :kind :local-fun
                                :type (fun-type-return type))
                     out))
    (nreverse out)))

(defun global-candidate (symbol name base chunks)
  (let ((kind (symbol-kind symbol)))
    (when kind
      (make-cand :name name :symbol symbol :kind kind :base base :chunks chunks
                 :type (cond ((value-kind-p kind) (variable-ctype symbol))
                             ((eq kind :fn) (function-return-ctype symbol)))))))

(defun prefix-candidates (prefix package)
  "Default backend: accessible symbols whose name starts with PREFIX."
  (let ((out '()) (seen (make-hash-table)))
    (unless (find #\: prefix)
      (do-symbols (s package)
        (unless (gethash s seen)
          (setf (gethash s seen) t)
          (when (prefix-matches-p prefix (symbol-name s))
            (let ((c (global-candidate s (string-downcase (symbol-name s))
                                       nil nil)))
              (when c (push c out)))))))
    out))

(defun rank (info candidates)
  "Fill in fit and sort.  Locals shadow globals of the same name."
  (let* ((expected (getf info :expected))
         (position (getf info :position))
         (fref (eq position :function-reference))
         (expected (if fref nil expected)) ; the hole is MAPCAR's arg, not a call
         (position (if fref :operator position))
         (prefix (getf info :prefix))
         (locals (local-candidates info))
         (local-names (mapcar #'cand-name locals))
         (all (append locals
                      (remove-if (lambda (c) (member (cand-name c) local-names
                                                     :test #'string-equal))
                                 candidates))))
    (dolist (c all)
      ;; Only compare what the symbol would produce *here*: in argument
      ;; position that's a variable's value, in operator position a
      ;; function's return value.
      (when (if (eq position :argument)
                (value-kind-p (cand-kind c))
                (callable-kind-p (cand-kind c)))
        (setf (cand-fit c) (match (cand-type c) expected))))
    (stable-sort all
                 (lambda (a b)
                   (let ((ta (tier a position prefix)) (tb (tier b position prefix))
                         (sa (weighted-score a)) (sb (weighted-score b)))
                     (or (< ta tb)
                         (and (= ta tb) (> sa sb))
                         (and (= ta tb) (= sa sb)
                              (< (length (cand-name a)) (length (cand-name b))))))))))

(defun annotation (c)
  (let ((k (case (cand-kind c)
             (:local "local") (:local-fun "local fn") (:var "var") (:const "const")
             (:keyword "keyword") (:fn "fn") (:macro "macro")
             (:special-op "special-op")))
        (ty (and (cand-type c) (not (cand-symbol-keyword-p c))
                 (pretty-type (cand-type c))))
        (mark (case (cand-fit c) (:yes " ✓") (:no " ✗") (t ""))))
    (format nil "~a~@[ ~a~]~a"
            k
            (and ty (if (callable-kind-p (cand-kind c))
                        (format nil "→ ~a" ty)
                        ty))
            mark)))

(defun cand-symbol-keyword-p (c) (eq (cand-kind c) :keyword))

(defun context-line (info)
  "One line describing what's expected at point, for the echo area."
  (let ((e (getf info :expected)))
    (if e
        (format nil "expects ~a (~(~a~))" (pretty-type e) (getf info :expected-from))
        (format nil "no expected type~@[ (~a)~]" (getf info :error)))))

(defun completions (prefix package-name text &key (limit 100))
  "Plain backend (used for SLIME): returns
 (CONTEXT-LINE ((NAME ANNOTATION FIT) ...))."
  (let* ((info (analyze text package-name))
         (package (or (find-package (string-upcase package-name)) *package*))
         (*display-package* package)
         (prefix (or prefix (getf info :prefix)))
         (ranked (rank info (prefix-candidates prefix package))))
    (list (context-line info)
          (loop for c in ranked
                for i below limit
                collect (list (cand-name c) (annotation c)
                              (and (cand-fit c) (string-downcase (cand-fit c))))))))

(defun types-at-point (text package-name)
  "For inlay-hint style display: (CONTEXT-LINE ((NAME TYPE) ...))."
  (let* ((info (analyze text package-name))
         (*display-package* (or (find-package (string-upcase package-name))
                                *display-package*)))
    (list (context-line info)
          (append
           (loop for (name . type) in (getf info :vars)
                 collect (list (string-downcase (symbol-name name)) (pretty-type type)))
           (loop for (name . type) in (getf info :funs)
                 collect (list (format nil "#'~(~a~)" name)
                               (format nil "→ ~a" (pretty-type (fun-type-return type)))))))))

;;; ------------------------------------------------------------------
;;; SLY adapter: rank slynk's own flex matches, keep its wire format

(defun sly-flex-completions (pattern package-name text &key (limit 300))
  "Same return shape as SLYNK-COMPLETION:FLEX-COMPLETIONS:
 ((STRING SCORE CHUNKS CLASSIFICATION) ...) and NIL."
  (let* ((info (analyze text package-name))
         (package (or (find-package (string-upcase package-name)) *package*))
         (*display-package* package)
         (cands (if (zerop (length pattern))
                    ;; Slynk's flex matcher returns nothing for an empty
                    ;; pattern.  Offer every accessible symbol instead and
                    ;; let the type ranking (plus LIMIT) pick what to show.
                    (prefix-candidates "" package)
                    (let* ((flex (find-symbol "FLEX-COMPLETIONS" "SLYNK-COMPLETION"))
                           (raw (first (funcall flex pattern package-name :limit limit))))
                      (loop for (string score chunks) in raw
                            for sym = (let ((*package* package))
                                        (ignore-errors
                                         (let ((*read-eval* nil))
                                           (read-from-string string))))
                            for c = (and (symbolp sym)
                                         (global-candidate sym string score chunks))
                            when c collect c))))
         (ranked (rank info cands)))
    (list (loop for c in ranked
                for i below limit
                collect (list (cand-name c)
                              (or (cand-base c) 1.0)
                              (or (cand-chunks c)
                                  (list (list 0 (getf info :prefix))))
                              (annotation c)))
          nil)))

;;; ------------------------------------------------------------------
;;; Make the functions callable as SWANK:... / SLYNK:... names is not
;;; needed: both editors can call TYPED-COMPLETION:FOO directly, since
;;; they evaluate the form they send.  Nothing to install.

;; Slynk module: `slynk-require' checks for this (see sly-cl-forms-require).
(provide :typed-completion)
