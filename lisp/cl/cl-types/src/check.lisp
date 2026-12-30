;;;; check.lisp: entry points.
;;;;
;;;;   (check-string TEXT &key package client hints)  a buffer's text
;;;;   (check-file PATH &key client hints)            a file, e.g. in CI
;;;;   (check-items ITEMS MAP TEXT &key client hints) forms already read
;;;;
;;;; Each returns (values DIAGNOSTICS HINTS PROBLEMS): DIAGNOSTIC and HINT
;;;; structs with 0-based character offsets into TEXT, and (START END MESSAGE)
;;;; for text that couldn't be read.  Nothing is evaluated, compiled or
;;;; interned in the user's packages, except that user macros are expanded.

(in-package #:cl-types)

;;; Positions, from the reader's record of every form and its elements

(defun atom-range (atom root map)
  "Where ATOM was read: the first place it is an element of ROOT or of a list
inside ROOT, depth first, as the reader recorded it."
  (labels ((walk (form)
             (when (and (consp form) (gethash form map))
               (loop for tail = form then (cdr tail) for i from 0
                     while (consp tail)
                     do (let ((x (car tail)))
                          (when (and (eql x atom) (element-source form i map))
                            (return-from atom-range (element-source form i map)))
                          (walk x))))))
    (walk root)
    nil))

(defun form-range (form context map text &optional located)
  "Where FORM is: its own range, else as an element of CONTEXT or of
LOCATED (the innermost form the user wrote), else that form's range."
  (declare (ignore text))
  (or (source-of form map)
      (and (not (consp form)) (or (atom-range form context map) (atom-range form located map)))
      (source-of context map)
      (source-of located map)))

(defun locate-hint (h map text)
  "Fill in H's START, END and LABEL, or return NIL if its place isn't known."
  (let ((r (source-of (hint-form h) map))
        (*print-case* :downcase))
    (when r
      (ecase (hint-kind h)
        (:bind
         (destructuring-bind (var ty) (hint-data h)
           (declare (ignore var))
           (let ((v (element-source (hint-form h) 0 map)))
             (when v
               (setf (hint-start h) (cdr v) (hint-end h) (cdr v) (hint-label h) (type-string ty))
               h))))
        (:return
         (destructuring-bind (name ll result declared) (hint-data h)
           (declare (ignore name ll declared))
           (let ((llr (element-source (hint-form h) 2 map)))
             (when llr
               (setf (hint-start h) (cdr llr) (hint-end h) (cdr llr) (hint-label h) (type-string result))
               h))))
        (:signals
         (let ((llr (element-source (hint-form h) 2 map)))
           (when llr
             (setf (hint-start h) (cdr llr) (hint-end h) (cdr llr) (hint-label h) (first (hint-data h)))
             h)))
        (:signature
         (destructuring-bind (name sig) (hint-data h)
           (declare (ignore name))
           (setf (hint-start h) (car r) (hint-end h) (car r)
                 (hint-label h)
                 (let ((*print-case* :downcase))
                   (format nil "(~{~a~^ ~}) → ~a"
                           (append (mapcar #'type-string (signature-required sig))
                                   (when (signature-optional sig)
                                     (cons "&optional" (mapcar #'type-string (signature-optional sig))))
                                   (when (signature-rest sig) (list "&rest" (type-string (signature-rest sig))))
                                   (when (signature-keys sig)
                                     (cons "&key" (mapcar (lambda (k) (format nil "(~s ~a)" (car k) (type-string (cdr k))))
                                                          (signature-keys sig)))))
                           (type-string (signature-result sig)))))
           h))))))

;;; Declaims, read before anything is walked

(defun note-declaim (form)
  (dolist (spec (cdr form))
    (when (consp spec)
      (case (car spec)
        (ftype (let ((sig (parse-function-type (second spec) :declaim)))
                 (when sig (dolist (n (cddr spec)) (setf (gethash n *buffer-ftypes*) sig)))))
        (type (dolist (n (cddr spec)) (setf (gethash n *buffer-vartypes*) (second spec))))
        (t (when (and (symbolp (car spec)) (ignore-errors (subtypep (car spec) t))
                      (not (member (car spec) '(optimize inline notinline special declaration))))
             (dolist (n (cdr spec)) (setf (gethash n *buffer-vartypes*) (car spec)))))))))

(defun signatures-snapshot ()
  (loop for k being the hash-keys of *inferred* using (hash-value v)
        collect (cons k (list (signature-required v) (show-type (signature-result v))
                              (length (signature-signals v))))))

(defun check-items (items map text &key (client (or *client* (make-default-client)))
                                        hints (strictness *strictness*) buffer-id
                                        (boundaries *boundaries*))
  "Check ITEMS, (FORM START END PACKAGE) as READ-SOURCE makes them.
Every DEFUN's inferred result is known to the others, whatever their order.
With BUFFER-ID, the buffer's signatures go into the store for the checks
of other buffers; the third value is then the other buffers to check again,
because a function they call changed."
  (let ((*client* client)
        (*strictness* strictness)
        (*buffer-ftypes* (make-hash-table :test 'equal))
        (*buffer-vartypes* (make-hash-table :test 'eq))
        (*inferred* (make-hash-table :test 'equal))
        (*buffer-macros* (make-hash-table :test 'eq))
        (*buffer-classes* (make-hash-table :test 'eq))
        (*buffer-methods* (make-hash-table :test 'equal))
        (*buffer-defined* (make-hash-table :test 'equal))
        (*buffer-predicates* (make-hash-table :test 'eq))
        (*reader-symbols* (or (gethash :symbols map) (make-hash-table :test 'equal)))
        (*buffer-id* buffer-id)
        (*called* (make-hash-table :test 'equal))
        (stale '()) (sites '())
        (*boundaries* boundaries) (*signal-sites* '())
        (*source-map* map) (*located* nil)
        (*dyn-reasons* (make-hash-table :test 'eq))
        (*local-fns* '()) (*blocks* '())
        (diags '()) (out-hints '()))
    (dolist (it items)
      (when (and (consp (first it)) (member (car (first it)) '(declaim proclaim)))
        (let ((*package* (fourth it)))
          (ignore-errors (note-declaim (if (eq (car (first it)) 'proclaim)
                                           (list 'declaim (second (second (first it))))
                                           (first it)))))))
    (dolist (it items)
      (when (and (consp (first it)) (eq (car (first it)) 'defmacro) (symbolp (second (first it))))
        (let ((*package* (fourth it)))
          (let ((fn (ignore-errors (buffer-macro-expander (first it)))))
            (when fn (setf (gethash (second (first it)) *buffer-macros*) fn))))))
    (collect-definitions items)
    (finish-definitions)
    (flet ((pass (collect)
             (let ((*diags* '()) (*hints* '()) (*collect* collect))
               (dolist (it items)
                 (let ((*package* (fourth it)) (*context* (first it)))
                   (handler-case (infer (first it) '())
                     (error (e)
                       (push (make-diagnostic :severity :type-note :form (first it)
                                              :message (format nil "The checker failed on this form: ~a" e))
                             *diags*)))))
               (when collect (report-boundaries))
               (values *diags* *hints*))))
      ;; Settle the inferred results first: one DEFUN's result can depend on
      ;; one further down.
      (loop repeat 3
            for before = (signatures-snapshot)
            do (pass nil)
            until (equal before (signatures-snapshot)))
      (multiple-value-bind (ds hs) (pass hints)
        (dolist (d ds)
          (let ((r (form-range (diagnostic-form d) (diagnostic-context d) map text (diagnostic-located d))))
            (when r
              (setf (diagnostic-start d) (car r) (diagnostic-end d) (cdr r))
              (push d diags))))
        (dolist (h hs)
          (let ((h (locate-hint h map text))) (when h (push h out-hints)))))
      (setf sites (locate-signal-sites map text))
      (when buffer-id
        (setf stale (update-store buffer-id *inferred* *called*))))
    (values (sort diags #'< :key #'diagnostic-start)
            (sort out-hints #'< :key #'hint-start)
            stale
            sites)))

(defun locate-signal-sites (map text)
  "*SIGNAL-SITES* as (START END FUNCTION BOUNDARY-P CONDITIONS), one per place."
  (let ((out '()))
    (dolist (site *signal-sites*)
      (destructuring-bind (form name &rest conds) site
        (let ((r (form-range form nil map text form)))
          (when r
            (let ((old (find r out :key (lambda (o) (cons (first o) (second o))) :test #'equal)))
              (if old
                  (setf (fifth old) (union (fifth old) conds))
                  (push (list (car r) (cdr r) name
                              (and name (symbolp name)
                                   (member (symbol-name name) *boundaries* :test #'string-equal)
                                   (some #'serious-p conds)
                                   t)
                              conds)
                        out)))))))
    (sort out #'< :key #'first)))

(defun check-string (text &key (package "CL-USER") (client (or *client* (make-default-client)))
                               hints (strictness *strictness*) buffer-id (boundaries *boundaries*))
  "Returns (values DIAGNOSTICS HINTS PROBLEMS STALE-BUFFERS SIGNAL-SITES)."
  (multiple-value-bind (items problems map) (read-source text :package package)
    (multiple-value-bind (diags hs stale sites)
        (check-items items map text :client client :hints hints
                                    :strictness strictness :buffer-id buffer-id
                                    :boundaries boundaries)
      (values diags hs problems stale sites))))

(defun scan-files (paths &key (client (or *client* (make-default-client))))
  "Check each file in PATHS only to learn its signatures, as for a library
the buffers use. Returns how many functions the store now knows."
  (dolist (p paths)
    (ignore-errors
     (check-string (read-file-text p) :client client :buffer-id (namestring (truename p)))))
  (hash-table-count (store-signatures *store*)))

(defun scan-system (name &key (client (or *client* (make-default-client))))
  "SCAN-FILES on the Lisp source files of the ASDF system NAME."
  (let* ((find (find-symbol "FIND-SYSTEM" "ASDF"))
         (system (and find (funcall find name nil))))
    (unless system (error "ASDF doesn't know a system named ~a" name))
    (let ((files '()))
      (labels ((walk (c)
                 (let ((kids (ignore-errors (funcall (find-symbol "COMPONENT-CHILDREN" "ASDF") c))))
                   (if kids
                       (mapc #'walk kids)
                       (let ((path (ignore-errors (funcall (find-symbol "COMPONENT-PATHNAME" "ASDF") c))))
                         (when (and path (equal (pathname-type path) "lisp")) (push path files)))))))
        (walk system))
      (scan-files (nreverse files) :client client))))

(defun read-file-text (path)
  (with-open-file (s path :external-format :utf-8)
    (let* ((out (make-string (file-length s)))
           (n (read-sequence out s)))
      (subseq out 0 n))))

(defun check-file (path &rest keys &key package client hints strictness)
  (declare (ignore package client hints strictness))
  (apply #'check-string (read-file-text path) keys))

(defun line-col (text pos)
  (let ((line 1) (col 0))
    (dotimes (i (min pos (length text)) (values line col))
      (if (char= (char text i) #\Newline) (setf line (1+ line) col 0) (incf col)))))

(defun print-diagnostics (diags text &optional (stream *standard-output*))
  (dolist (d diags)
    (multiple-value-bind (line col) (line-col text (diagnostic-start d))
      (format stream "~&~d:~d: ~(~a~): ~a~%" line col
              (case (diagnostic-severity d) (:type-error "error") (:type-warning "warning") (t "note"))
              (diagnostic-message d)))))
