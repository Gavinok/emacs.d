;;;; slynk-conditions.lisp: which conditions can a function let out?
;;;;
;;;; Prototype, SBCL only.  Part of the type checker: slynk-types walks the code
;;;; and calls this file on its way (WITH-NODE, NOTE-CALL, the variables below).
;;;; This file remembers what it is told, works out what comes out of where, and
;;;; words it for Emacs.  It knows nothing of types or of how code is walked.

;; Emacs sends or loads slynk-internals first.  By hand, LOAD finds it next to this file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SLYNK-INTERNALS")
    (load (merge-pathnames "slynk-internals.lisp" '#.(or *compile-file-truename* *load-truename* #p"")))))

(defpackage #:slynk-conditions
  (:use #:cl #:slynk-internals)
  (:export
   ;; settings, and what is known
   #:*known-signals* #:*deferring-functions* #:forget-signals #:signals-of
   ;; for the walker: what it is in the middle of
   #:*recording* #:*context* #:*node* #:*nodes* #:*frames* #:*local-nodes* #:*condition-vars*
   #:*callback* #:*handler-body* #:*buffer-conditions*
   #:with-node #:make-node #:node-name #:node-key #:node-form #:node-out
   #:make-clause #:clause-catches #:make-restart-frame
   ;; for the walker: what it has seen
   #:note-conditions #:note-call #:note-function-argument #:function-form-p #:deferring-p
   ;; afterwards
   #:solve-signals #:signal-reports #:note-unknown-callees #:unknown-callees #:condition-tree))

(in-package #:slynk-conditions)

;;; While the walker goes through a body it records EVENTs: a condition
;;; signalled here, or a call that lets out whatever its callee does, each
;;; with the handlers around it. SOLVE-SIGNALS then propagates along the
;;; calls until nothing changes. No body is walked again for that, so a long
;;; chain of calls costs nothing extra.
;;;
;;; What it says is a "can", and silence proves nothing: SBCL doesn't record
;;; what compiled code signals, so a callee is known only when it is in this
;;; buffer, in one checked before (*SEEN-SIGNALS*), or in *KNOWN-SIGNALS*.
;;; Left out on purpose: WARN, and the TYPE-ERRORs nearly any call can give.

(defvar *recording* nil "Record events? Only in a buffer check's last pass.")
(defvar *node* nil "The function body whose events are being recorded.")
(defvar *context* nil "The innermost form the user wrote, around the one being walked.")
(defvar *nodes* '() "Every NODE of this check.")
(defvar *frames* '() "HANDLER-CASE and HANDLER-BIND forms around this one, innermost first.")
(defvar *local-nodes* '() "alist local function name -> NODE")
(defvar *condition-vars* '() "alist handler variable -> the CLAUSE that binds it")
(defvar *buffer-conditions* nil "Condition name -> parents, for the buffer's DEFINE-CONDITIONs.")
(defvar *callback* nil "True while walking a function given directly as an argument.")
(defvar *handler-body* nil "True inside a HANDLER-BIND handler.")

(defstruct node name key form package (events '()) (out '()))
(defstruct event kind what form frames)   ; KIND: :CONDITION, :CALL, :LOCAL, :RETHROW
(defstruct clause spec (catches t) (caught '()))
;; ORIGIN: the function that signals it. RESTARTS: alist of the restarts set up
;; between there and here -> how many arguments each needs. Some way here goes
;; through each of them; not every way need do.
(defstruct signalled name seriousp origin (restarts '()))
(defstruct restart-frame restarts)      ; in *FRAMES*, for a RESTART-CASE

(defun merge-signalled (new list)
  "LIST with the condition NEW in it. Second value: is that any different?"
  (let ((old (find (signalled-name new) list :key #'signalled-name)))
    (cond ((null old) (values (cons new list) t))
          ((subsetp (signalled-restarts new) (signalled-restarts old) :key #'car) (values list nil))
          (t (let ((both (copy-signalled old)))
               (setf (signalled-restarts both)
                     (union (signalled-restarts old) (signalled-restarts new) :key #'car))
               (values (substitute both old list) t))))))

(defun merge-all-signalled (new list)
  (dolist (c new list) (setf list (merge-signalled c list))))

(defvar *seen-signals* (make-hash-table :test 'equal)
  "Function name -> alist of (method key . SIGNALLEDs), from the last check of
the buffer that defines it. This is what makes calls between files work.")
(defvar *unknown-callees* '() "What the last check called and knows nothing about.")
(defun forget-signals () (clrhash *seen-signals*) t)

(defvar *deferring-functions* '("MAKE-THREAD")
  "Names, in any package, of functions that call their function argument
later or elsewhere, so the handlers around the call don't cover it.")

(defun literal-arg (args key default)
  "The constant value of keyword KEY in ARGS, DEFAULT, or :UNKNOWN."
  (let ((tail (loop for tail on args by #'cddr when (eq (car tail) key) return tail)))
    (cond ((null tail) default)
          ((constantp (second tail)) (ignore-errors (eval (second tail))))
          (t :unknown))))

(defun eof-signals (position &rest more)
  "END-OF-FILE unless the argument at POSITION, EOF-ERROR-P, is a literal NIL."
  (lambda (args)
    (append (unless (and (nthcdr position args) (null (nth position args))) '("END-OF-FILE"))
            more)))

(defvar *known-signals*
  (list
   (cons "OPEN" (lambda (args)
                  (unless (and (null (literal-arg (cdr args) :if-does-not-exist :error))
                               (eq (literal-arg (cdr args) :direction :input) :input))
                    '("FILE-ERROR"))))
   (cons "READ-LINE" (eof-signals 1)) (cons "READ-CHAR" (eof-signals 1))
   (cons "READ-BYTE" (eof-signals 1)) (cons "PEEK-CHAR" (eof-signals 2))
   (cons "READ" (eof-signals 1 "READER-ERROR"))
   (cons "READ-FROM-STRING" (eof-signals 1 "READER-ERROR"))
   (cons "PARSE-INTEGER" (lambda (args)
                           (when (null (literal-arg (cdr args) :junk-allowed nil)) '("PARSE-ERROR"))))
   '("LOAD" "FILE-ERROR") '("DELETE-FILE" "FILE-ERROR") '("RENAME-FILE" "FILE-ERROR")
   '("TRUENAME" "FILE-ERROR") '("FILE-WRITE-DATE" "FILE-ERROR") '("FILE-AUTHOR" "FILE-ERROR")
   '("DIRECTORY" "FILE-ERROR") '("ENSURE-DIRECTORIES-EXIST" "FILE-ERROR")
   ;; usocket looks the class up in a table, by the error it got.
   '("USOCKET:HANDLE-CONDITION" "USOCKET:SOCKET-ERROR" "USOCKET:NS-ERROR")
   '("SB-BSD-SOCKETS:SOCKET-CONNECT" "SB-BSD-SOCKETS:SOCKET-ERROR")
   (cons "UIOP/RUN-PROGRAM:RUN-PROGRAM"
         (lambda (args)
           (unless (eq (literal-arg (cdr args) :ignore-error-status nil) t)
             '("UIOP/RUN-PROGRAM:SUBPROCESS-ERROR")))))
  "What functions without source here signal: (NAME CONDITION...), or
(NAME . FUNCTION) where FUNCTION gets the call's argument forms and returns
the conditions. Names are strings, \"PACKAGE:NAME\", or just the name for CL,
so an entry for a library that isn't loaded does no harm.")

(defun known-symbol (string)
  (let* ((colon (position #\: string))
         (package (find-package (if colon (subseq string 0 colon) "COMMON-LISP"))))
    (and package (find-symbol (if colon (subseq string (1+ colon)) string) package))))

(defun known-signals (name args)
  (when (symbolp name)
    (loop for (known . what) in *known-signals*
          when (eq (known-symbol known) name)
            return (loop for c in (if (functionp what) (funcall what args) what)
                         for sym = (known-symbol c)
                         when sym collect (make-signalled :name sym :seriousp t :origin name)))))

(defun condition-subtype-p (name spec)
  "Is the condition NAME surely a SPEC? The buffer's DEFINE-CONDITIONs win
over the image's."
  (cond ((and (consp spec) (eq (car spec) 'or)) (some (lambda (s) (condition-subtype-p name s)) (cdr spec)))
        ((and (consp spec) (eq (car spec) 'and)) (every (lambda (s) (condition-subtype-p name s)) (cdr spec)))
        ((or (eq name spec) (member spec '(t condition))) t)
        (t (multiple-value-bind (parents here)
               (if *buffer-conditions* (gethash name *buffer-conditions*) (values nil nil))
             (if here
                 (some (lambda (p) (condition-subtype-p p spec)) parents)
                 (let ((a (safe-ct name)) (b (safe-ct spec)))
                   (and a b (subtype-p a b))))))))

(defun note-event (kind what)
  (when (and *recording* *node*)
    (push (make-event :kind kind :what what :form *context* :frames *frames*)
          (node-events *node*))))

(defmacro with-node ((name key form) &body body)
  "Record BODY's events as those of the function NAME. KEY tells methods apart."
  `(let* ((*node* (and *recording* (make-node :name ,name :key ,key :form ,form :package *package*)))
          (*frames* '()) (*local-nodes* '()) (*condition-vars* '()))
     (when *node* (push *node* *nodes*))
     ,@body))

(defun function-form-p (form)
  (and (consp form) (member (car form) '(lambda function))))

(defun deferring-p (name)
  (and (symbolp name) (member (symbol-name name) *deferring-functions* :test #'string=)))

(defun note-function-argument (arg)
  "#'NAME given to a function: taken to be called there."
  (when (and (consp arg) (eq (car arg) 'function) (not (function-form-p (second arg))))
    (note-call (second arg) '())))

(defun possible-conditions (form)
  "The condition names FORM, the first argument of ERROR, can evaluate to, as
in (error (case errno (1 'refused) (t 'os-error))). Second value: is that all
of them?"
  (flet ((all (forms)
           (let ((names '()) (known t))
             (dolist (f forms (values names known))
               (multiple-value-bind (more ok) (possible-conditions f)
                 (setf names (union names more) known (and known ok)))))))
    (cond ((null form) (values '() t))
          ((atom form) (values '() nil))
          (t (case (car form)
               ((quote) (if (symbolp (second form)) (values (list (second form)) t) (values '() nil)))
               ((make-condition) (possible-conditions (second form)))
               ((if) (all (cddr form)))
               ((or) (all (cdr form)))
               ;; A table of conditions with a default: the default is their
               ;; common parent, or the author would not fall back on it.
               ((gethash) (if (cdddr form) (possible-conditions (fourth form)) (values '() nil)))
               ((cond) (all (mapcar (lambda (c) (car (last c))) (cdr form))))
               ((case ecase ccase typecase etypecase ctypecase)
                (all (mapcar (lambda (c) (car (last (cdr c)))) (cddr form))))
               ((progn let let* and when unless the) (all (last form)))
               (t (values '() nil)))))))

(defun note-call (name args)
  "Record what the call of NAME with the forms ARGS can signal."
  (when (and *recording* *node*)
    (cond
      ((assoc name *local-nodes* :test #'equal)
       (note-event :local (cdr (assoc name *local-nodes* :test #'equal))))
      ((member name '(error cerror signal))
       (let* ((datum (if (eq name 'cerror) (second args) (first args)))
              (clause (and (symbolp datum) (cdr (assoc datum *condition-vars*))))
              (seriousp (not (eq name 'signal))))
         (flet ((note (condition)
                  (note-event :condition (make-signalled :name condition :seriousp seriousp
                                                         :origin (node-name *node*)
                                                         :restarts (and (eq name 'cerror)
                                                                        '((continue . 0)))))))
           (cond (clause (note-event :rethrow clause))
                 ((stringp datum) (note (if seriousp 'simple-error 'simple-condition)))
                 (t (multiple-value-bind (names all) (possible-conditions datum)
                      (mapc #'note names)
                      ;; some other condition, decided at run time
                      (unless (and all names) (note (if seriousp 'error 'condition)))))))))
      (t (note-event :call (cons name args))
         (when (member name '(funcall apply)) (note-named-call args))))))

(defun note-named-call (args)
  "FUNCALL or APPLY with the forms ARGS: note the call of a function given as
a quoted name, or by strings through UIOP:SYMBOL-CALL."
  (flet ((quoted (form)
           (if (and (consp form) (eq (car form) 'quote)) (second form) (and (atom form) form))))
    (let ((f (first args)))
      (when (and (consp f) (eq (car f) 'quote) (symbolp (second f)) (second f))
        (note-call (second f) (rest args)))
      (when (and (consp f) (member (car f) '(quote function))
                 (symbolp (second f)) (string= (symbol-name (second f)) "SYMBOL-CALL"))
        (note-symbol-call (quoted (second args)) (quoted (third args)))))))

(defun note-symbol-call (package name)
  (let* ((package (and package (typep package '(or symbol string)) (find-package package)))
         (symbol (and package name (typep name '(or symbol string)) (find-symbol (string name) package))))
    (when symbol (note-call symbol '()))))

(defun note-conditions (form)
  "Remember where FORM's DEFINE-CONDITIONs are in the hierarchy."
  (when (consp form)
    (case (car form)
      (define-condition (setf (gethash (second form) *buffer-conditions*)
                              (or (third form) '(condition))))
      ((progn eval-when) (mapc #'note-conditions (cdr form))))))

;;; ------------------------------------------------------------------
;;; Solving

(defun run-frames (conds frames)
  "The CONDS that get past FRAMES, with the restarts they pick up on the way.
Second value: did a clause catch a new one?"
  (let ((changed nil))
    (flet ((run (c)
             (dolist (frame frames c)
               (if (restart-frame-p frame)
                   (setf c (copy-signalled c)
                         (signalled-restarts c) (union (signalled-restarts c) (restart-frame-restarts frame)
                                                       :key #'car))
                   (let ((clause (find-if (lambda (cl)
                                            (condition-subtype-p (signalled-name c) (clause-spec cl)))
                                          frame)))
                     (when clause
                       (unless (find (signalled-name c) (clause-caught clause) :key #'signalled-name)
                         (setf changed t)
                         ;; Signalled again, its old restarts are gone.
                         (let ((c (copy-signalled c)))
                           (setf (signalled-restarts c) '())
                           (push c (clause-caught clause))))
                       (when (clause-catches clause) (return nil))))))))
      (values (remove nil (mapcar #'run conds)) changed))))

(defvar *guess-rethrown* t
  "Take a handler variable nothing known reaches to be its clause's type?")

(defun event-conditions (event defined)
  "What EVENT signals, before any handler. DEFINED: name -> nodes."
  (let ((what (event-what event)))
    (ecase (event-kind event)
      (:condition (list what))
      (:local (node-out what))
      (:rethrow
       (or (clause-caught what)
           ;; Nothing known reaches the clause: all we have is its type.
           (and *guess-rethrown*
                (symbolp (clause-spec what)) (not (eq (clause-spec what) t))
                (list (make-signalled :name (clause-spec what) :seriousp t)))))
      (:call
       (destructuring-bind (name . args) what
         (or (known-signals name args)
             (multiple-value-bind (nodes here) (gethash name defined)
               (if here
                   (loop for n in nodes append (node-out n))
                   (loop for (nil . conds) in (gethash name *seen-signals*) append conds)))))))))

(defun solve-signals (nodes &key summarize)
  "Fill in NODE-OUT of all NODES. Everything only grows, so this ends.
With SUMMARIZE, later checks see only the SUMMARIZE-SIGNALS of each function."
  (let ((defined (make-hash-table :test 'equal)))
    (dolist (n nodes)
      (unless (eq (node-key n) :local) (push n (gethash (node-name n) defined))))
    ;; Guess what a handler signals again only once it's settled what it can get.
    (dolist (*guess-rethrown* '(nil t))
      (loop for again = nil
            do (dolist (n nodes)
                 (dolist (e (reverse (node-events n)))
                   (multiple-value-bind (conds changed)
                       (run-frames (event-conditions e defined) (event-frames e))
                     (when changed (setf again t))
                     (dolist (c conds)
                       (multiple-value-bind (out new) (merge-signalled c (node-out n))
                         (when new (setf again t (node-out n) out)))))))
            while again))
    ;; What the image keeps for other buffers. A name only this check knows
    ;; is in a package about to be deleted, so leave those out.
    (flet ((durable-p (name)
             (let* ((s (if (consp name) (second name) name)) (p (and (symbolp s) (symbol-package s))))
               (and p (not (search "SLYNK-FLYMAKE-SCRATCH-" (package-name p)))))))
      (maphash (lambda (name ns)
                 (when (durable-p name)
                   (dolist (n ns)
                     (let ((entry (assoc (node-key n) (gethash name *seen-signals*) :test #'equal))
                           (conds (loop for c in (node-out n)
                                        when (durable-p (signalled-name c))
                                          collect (let ((c (copy-signalled c)))
                                                    (unless (durable-p (signalled-origin c))
                                                      (setf (signalled-origin c) nil))
                                                    (setf (signalled-restarts c)
                                                          (remove-if-not #'durable-p (signalled-restarts c)
                                                                         :key #'car))
                                                    c))))
                       (when summarize
                         (setf conds
                               (loop for s in (summarize-signals (mapcar #'signalled-name conds))
                                     for from = (or (find s conds :key #'signalled-name)
                                                    (find s conds :key (lambda (c) (summary-condition
                                                                                    (signalled-name c)))))
                                     collect (make-signalled :name s :seriousp (signalled-seriousp from)
                                                             :origin (signalled-origin from)
                                                             :restarts
                                                             (let ((all '()))
                                                               (dolist (c conds all)
                                                                 (when (or (eq s (summary-condition (signalled-name c)))
                                                                           (and (not (eq s 'error))
                                                                                (condition-subtype-p (signalled-name c) s)))
                                                                   (setf all (union all (signalled-restarts c)
                                                                                    :key #'car)))))))))
                       (if entry
                           (setf (cdr entry) conds)
                           (push (cons (node-key n) conds) (gethash name *seen-signals*)))))))
               defined))
    defined))

(defun specific-first (conds)
  "CONDS with no condition after one of its supertypes, as HANDLER-CASE clauses must be."
  (let ((left (sort (copy-list conds) #'string< :key (lambda (c) (symbol-name (signalled-name c)))))
        (out '()))
    (loop while left
          do (let ((next (or (find-if (lambda (c)
                                        (notany (lambda (d)
                                                  (and (not (eq c d))
                                                       (condition-subtype-p (signalled-name d) (signalled-name c))))
                                                left))
                                      left)
                             (first left))))
               (push next out)
               (setf left (remove next left))))
    (nreverse out)))

(defun name-string (name)
  (let ((*print-case* :downcase) (*print-pretty* nil)) (prin1-to-string name)))

(defun likely-first (conds node)
  "CONDS for showing to a person: those of the libraries NODE itself calls
before those from deeper down, and plain ERROR last."
  (let ((called (remove-duplicates
                 (loop for e in (node-events node)
                       for name = (and (eq (event-kind e) :call) (car (event-what e)))
                       ;; Nearly everything calls something in CL.
                       when (and name (symbolp name) (not (eq (symbol-package name) (find-package :cl))))
                         collect (library-name name))
                 :test #'string=)))
    (stable-sort (copy-list conds) #'<
                 :key (lambda (c)
                        (let ((name (signalled-name c)))
                          (cond ((eq name 'error) 2)
                                ((or (member (library-name name) called :test #'string=)
                                     (equal (library-name name) "this buffer"))
                                 0)
                                (t 1)))))))

(defun name-some (strings limit)
  "STRINGS with commas between, those after the first LIMIT as a count."
  (format nil "~{~a~^, ~}~@[ +~d~]" (subseq strings 0 (min limit (length strings)))
          (and (> (length strings) limit) (- (length strings) limit))))

(defun signal-reports (nodes defined range-fn text boundaries)
  "Returns (values sites hints), both for Emacs.  RANGE-FN: form -> (start . end)
in TEXT, or NIL.  A site is a form that lets conditions out of its function:
(:START offset :END offset :KIND kind :MESSAGE string :CONDITIONS conditions),
KIND being :BOUNDARY for an error in a function named in BOUNDARIES, else :CALL.
Each condition is (:NAME string :RANK number :RESTARTS ((name arguments-needed)
...)).  A condition ranks before its supertypes, in the whole buffer."
  (let ((sites (make-hash-table :test 'equal)) (out '()) (hints '()))
    (dolist (n nodes)
      (let ((*package* (node-package n)))
        (dolist (e (node-events n))
          (let* ((conds (run-frames (event-conditions e defined) (event-frames e)))
                 (range (and conds (consp (event-form e)) (funcall range-fn (event-form e)))))
            (when range
              (let ((site (or (gethash range sites)
                              (setf (gethash range sites) (list n '())))))
                (when (eq (event-kind e) :call)
                  ;; "(from read)" says nothing at a call of READ
                  (setf conds (mapcar (lambda (c)
                                        (let ((c (copy-signalled c)))
                                          (when (equal (signalled-origin c) (car (event-what e)))
                                            (setf (signalled-origin c) nil))
                                          c))
                                      conds)))
                (setf (second site)
                      (merge-all-signalled conds (second site)))))))
        (when (and (node-out n) (not (eq (node-key n) :local)) (consp (node-form n)))
          (let* ((form (node-form n))
                 (range (funcall range-fn form))
                 (ll (find-if #'listp (cddr form)))
                 (llr (and (consp ll) (funcall range-fn ll)))
                 (pos (cond (llr (cdr llr))
                            (range (let ((p (search "()" text :start2 (car range) :end2 (cdr range))))
                                     (and p (+ p 2)))))))
            (when (and pos (member (car form) '(defun defmethod)))
              (push (list :kind :signals :at pos :label
                          (name-some (mapcar (lambda (c) (name-string (signalled-name c)))
                                             (likely-first (specific-first (node-out n)) n))
                                     ;; The line has other hints to hold too.
                                     1))
                    hints))))))
    (let ((order (mapcar #'signalled-name
                         (specific-first
                          (remove-duplicates (loop for site being the hash-values of sites
                                                   append (second site))
                                             :key #'signalled-name)))))
     (maphash
     (lambda (range site)
       (destructuring-bind (n conds) site
         (let* ((*package* (node-package n))
                (conds (specific-first conds))
                (serious (remove-if-not #'signalled-seriousp conds))
                (name (node-name n))
                (boundary (and serious (not (eq (node-key n) :local))
                               (member (if (consp name) (second name) name) boundaries :test #'string-equal))))
           (flet ((describe-them (cs)
                    (name-some
                            (mapcar (lambda (c)
                                      (let ((from (signalled-origin c)))
                                        (format nil "~a~@[ (from ~a)~]" (name-string (signalled-name c))
                                                (and from (not (equal from name)) (name-string from)))))
                                    (likely-first cs n))
                            4)))
             (push (list :start (car range) :end (cdr range) :kind (if boundary :boundary :call)
                         :message (if boundary
                                      (format nil "~a doesn't handle ~a" (name-string name) (describe-them serious))
                                      (format nil "can signal ~a" (describe-them conds)))
                         :conditions
                         (loop for c in conds
                               collect (list :name (name-string (signalled-name c))
                                             :rank (position (signalled-name c) order)
                                             :restarts (loop for (restart . n) in (signalled-restarts c)
                                                             collect (list (name-string restart) n)))))
                   out)))))
     sites))
    (values (sort out #'< :key (lambda (site) (getf site :start))) hints)))

;;; ------------------------------------------------------------------
;;; What is known afterwards, for other buffers and for Emacs

(defun note-unknown-callees ()
  "Find the functions of *NODES* for UNKNOWN-CALLEES."
  (setf *unknown-callees*
        (remove-duplicates
         (loop for n in *nodes*
               append (loop for e in (node-events n)
                            for name = (and (eq (event-kind e) :call) (car (event-what e)))
                            when (and name (symbolp name) (fboundp name)
                                      (not (macro-function name)) (not (special-operator-p name))
                                      (not (nth-value 1 (gethash name *seen-signals*)))
                                      (null (known-signals name '())))
                              collect name)))))

(defun unknown-callees ()
  "Functions of other packages that this check found called, about which
nothing is known. For slynk-flymake, inside CHECK-TOPLEVELS's caller."
  *unknown-callees*)

(defun signals-of (name)
  "What the function NAME is known to signal: a list of condition names."
  (remove-duplicates
   (mapcar #'signalled-name
           (or (known-signals name '())
               (loop for (nil . conds) in (gethash name *seen-signals*) append conds)))))

(defun summary-condition (name)
  "What a caller would handle for the condition NAME out of a library: its
most general ancestor that its library exports, and ERROR for one that is
internal or says only that something went wrong."
  (flet ((public-p (s)
           (eq (nth-value 1 (find-symbol (symbol-name s) (symbol-package s))) :external)))
    (let* ((class (find-class name nil)) (home (symbol-package name)) (cl (find-package :cl)))
      (cond ((or (null class) (null home)) name)
            ((eq home cl)
             (if (member name '(simple-error type-error simple-type-error program-error
                                control-error cell-error unbound-variable undefined-function
                                unbound-slot))
                 'error
                 name))
            (t (sb-mop:finalize-inheritance class)
               (let ((ancestors (remove-if-not
                                 (lambda (s) (and (eq (symbol-package s) home) (public-p s)
                                                  (subtypep s 'serious-condition)))
                                 (mapcar #'class-name (sb-mop:class-precedence-list class)))))
                 (cond (ancestors
                        (find-if (lambda (a) (every (lambda (b) (subtypep b a)) ancestors)) ancestors
                                 :from-end t))
                       ((subtypep name 'error) 'error)
                       (t name))))))))

;;; ------------------------------------------------------------------
;;; The hierarchy, for choosing what to handle

(defun symbol-named (string package)
  "The existing symbol that STRING, \"name\", \"pkg:name\" or \"pkg::name\",
names in PACKAGE, or NIL. Nothing is interned."
  (let* ((colon (position #\: string))
         (home (if colon (find-package (string-upcase (subseq string 0 colon))) package)))
    (and home (values (find-symbol (string-upcase (string-left-trim ":" (subseq string (or colon 0))))
                                   home)))))

(defun library-name (symbol)
  "A heading for the library SYMBOL is from: \"dexador\" for DEXADOR.ERROR."
  (let ((package (and symbol (symbol-package symbol))))
    (cond ((null package) "this buffer")
          ((eq package (find-package :cl)) "Common Lisp")
          (t (let ((name (string-downcase (package-name package))))
               (subseq name 0 (position-if (lambda (c) (find c "./")) name)))))))

(defun condition-children (name)
  "The conditions directly below NAME, leaving out internal ones but not what
is below those."
  (let ((class (find-class name nil)))
    (when class
      (sort (remove-duplicates
             (loop for sub in (sb-mop:class-direct-subclasses class)
                   for s = (class-name sub)
                   when (and s (symbol-package s))
                     append (if (eq :external (nth-value 1 (find-symbol (symbol-name s) (symbol-package s))))
                                (list s)
                                (condition-children s))))
            #'string<))))

(defun condition-tree (names package operators)
  "What there is to choose from when code can signal NAMES, strings as
printed in PACKAGE: each and the conditions below it, as a list of
(:NAME :DEPTH :LASTP :LIBRARY :PARENT :DOCUMENTATION :SPECIFICITY), every
parent followed by its children, by library. The library of the functions named by
OPERATORS, what the code calls, comes first and CL last. Of any two related
conditions the more specific has the greater SPECIFICITY."
  (let* ((*package* package) (called (mapcar (lambda (o) (library-name (symbol-named o package)))
                                             operators))
         (packages (remove nil (mapcar (lambda (o) (let ((s (symbol-named o package)))
                                                     (and s (symbol-package s))))
                                       operators)))
         (rows '()) (seen '())
         (roots (loop for string in names for i from 0
                      for symbol = (symbol-named string package)
                      for class = (and symbol (find-class symbol nil))
                      collect (list string (and class symbol) i))))
    (labels ((doc (class)
               (let ((d (and class (ignore-errors (documentation class t)))))
                 (and d (string-trim " " (subseq d 0 (position #\Newline d))))))
             (row (string symbol depth lastp library parent specificity)
               (push (list :name string :depth depth :lastp lastp :library library :parent parent
                           :documentation (doc (and symbol (find-class symbol)))
                           :specificity specificity)
                     rows))
             (short (symbol)
               ;; As the library called exports it: DEXADOR:HTTP-REQUEST-FAILED
               ;; rather than DEXADOR.ERROR:HTTP-REQUEST-FAILED.
               (let ((p (find-if (lambda (p)
                                   (multiple-value-bind (s status) (find-symbol (symbol-name symbol) p)
                                     (and (eq s symbol) (eq status :external))))
                                 packages)))
                 (if (and p (not (eq symbol (find-symbol (symbol-name symbol) package))))
                     (string-downcase (format nil "~a:~a" (package-name p) (symbol-name symbol)))
                     (name-string symbol))))
             (specificity (symbol)
               (let ((class (find-class symbol)))
                 (sb-mop:finalize-inheritance class)
                 (length (sb-mop:class-precedence-list class))))
             (add (symbol depth lastp library parent)
               (unless (member symbol seen)
                 (push symbol seen)
                 (row (short symbol) symbol depth lastp library parent (specificity symbol))
                 ;; Every library's conditions are below CL's.
                 (unless (eq (symbol-package symbol) (find-package :cl))
                   (loop for (child . more) on (remove-if (lambda (c) (member c seen))
                                                          (condition-children symbol))
                         do (add child (1+ depth) (null more) library (short symbol))))))
             (place (root)
               (let ((library (library-name (second root))))
                 (cond ((equal library "this buffer") 0)
                       ((member library called :test #'string=) 1)
                       ((eq (second root) 'error) 4)
                       ((equal library "Common Lisp") 3)
                       (t 2)))))
      ;; A root below another root belongs in that one's tree.
      (setf roots (remove-if (lambda (r)
                               (and (second r)
                                    (some (lambda (o)
                                            (and (second o) (not (eq (second o) (second r)))
                                                 (not (eq (symbol-package (second o)) (find-package :cl)))
                                                 (subtypep (second r) (second o))))
                                          roots)))
                             roots)
            roots (stable-sort (sort roots #'string<
                                     :key (lambda (r) (concatenate 'string (library-name (second r)) " "
                                                                   (first r))))
                               #'< :key #'place))
      (dolist (r roots)
        (destructuring-bind (string symbol i) r
          (if symbol
              (add symbol 0 t (library-name symbol) nil)
              ;; Only the buffer defines it so far. NAMES come most specific
              ;; first, and nothing in the image can be below it.
              (row string nil 0 t "this buffer" nil (- 10000 i))))))
    (nreverse rows)))

(defun summarize-signals (names)
  "NAMES as SUMMARY-CONDITIONs, without any that another of them covers, but
for ERROR and SERIOUS-CONDITION, which would cover everything."
  (let ((all (remove-duplicates (remove nil (mapcar #'summary-condition names)))))
    (remove-if (lambda (n)
                 (some (lambda (m) (and (not (eq m n)) (not (member m '(error serious-condition condition)))
                                        (ignore-errors (subtypep n m))))
                       all))
               all)))

;; Slynk module: `slynk-require' checks for this (see sly-cl-forms-require).
(provide :slynk-conditions)
