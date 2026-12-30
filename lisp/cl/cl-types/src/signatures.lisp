;;;; signatures.lisp: FTYPE specs as SIGNATUREs, and the bundled table.
;;;;
;;;; ANSI has no machine-readable types for the CL package, so the portable
;;;; client carries its own, written as (function ARGS RESULT) specs, the same
;;;; syntax as a DECLAIM FTYPE.  Types here are the ones the standard promises,
;;;; not any implementation's tighter ones.  A client that knows better (SBCL)
;;;; overrides FUNCTION-SIGNATURE and falls back to this table.

(in-package #:cl-types)

(defun parse-function-type (spec &optional source)
  "SPEC, as in (FTYPE SPEC NAME), as a SIGNATURE, or NIL if it isn't one."
  (when (and (consp spec) (eq (car spec) 'function) (listp (second spec)))
    (let ((sig (make-signature :source source))
          (state :required))
      (dolist (a (second spec))
        (case a
          (&optional (setf state :optional))
          (&rest (setf state :rest))
          (&key (setf state :key))
          (&allow-other-keys (setf (signature-allow-other-keys sig) t))
          (t (ecase state
               (:required (push a (signature-required sig)))
               (:optional (push a (signature-optional sig)))
               (:rest (setf (signature-rest sig) a))
               (:key (when (and (consp a) (keywordp (first a)))
                       (push (cons (first a) (second a)) (signature-keys sig))))))))
      (setf (signature-required sig) (nreverse (signature-required sig))
            (signature-optional sig) (nreverse (signature-optional sig))
            (signature-keys sig) (nreverse (signature-keys sig))
            (signature-result sig) (first-value (if (cddr spec) (third spec) t)))
      sig)))

(defun first-value (spec)
  "The type of the first value of the values type SPEC."
  (cond ((and (consp spec) (eq (car spec) 'values))
         (let ((parts (remove '&optional (cdr spec))))
           (cond ((null parts) 'null)
                 ((eq (first parts) '&rest) t)
                 (t (first parts)))))
        (t spec)))

(defun signature-from-lambda-list (ll &optional source)
  "A SIGNATURE with only the shape of the ordinary lambda list LL, every
type T: arity checks only. NIL if LL isn't an ordinary lambda list."
  (multiple-value-bind (req opt rest keys aok)
      (handler-case (alexandria:parse-ordinary-lambda-list ll :allow-specializers t)
        (error () (return-from signature-from-lambda-list nil)))
    (make-signature :source source
                    :required (make-list (length req) :initial-element t)
                    :optional (make-list (length opt) :initial-element t)
                    :rest (and rest t)
                    :keys (mapcar (lambda (k) (cons (caar k) t)) keys)
                    :allow-other-keys aok)))

(defun lambda-list-signature (name lambda-list-fn source)
  "An arity-only SIGNATURE for the global function NAME, from LAMBDA-LIST-FN,
which returns (values LAMBDA-LIST KNOWN-P) as CCL, ECL and Miser's do."
  (ignore-errors
   (and (symbolp name) (fboundp name) (not (macro-function name))
        (not (special-operator-p name))
        (multiple-value-bind (ll known) (funcall lambda-list-fn name)
          (and known (listp ll) (signature-from-lambda-list ll source))))))

(defvar *bundled-signatures* (make-hash-table :test 'equal)
  "Function name -> SIGNATURE, from DEFINE-SIGNATURE.")

(defmacro define-signature (name args result)
  "Add (FUNCTION ARGS RESULT) for NAME to the bundled table."
  `(setf (gethash ',name *bundled-signatures*)
         (parse-function-type '(function ,args ,result) :table)))

(defun bundled-signature (name) (values (gethash name *bundled-signatures*)))

;;; A first table: enough of CL to exercise the checker.  Grow it, or
;;; generate it from typo's function database.
(macrolet ((sigs (&rest entries)
             `(progn ,@(loop for (name args result) in entries
                             collect `(define-signature ,name ,args ,result)))))
  (sigs
   ;; numbers
   (+ (&rest number) number) (- (number &rest number) number)
   (* (&rest number) number) (/ (number &rest number) number)
   (1+ (number) number) (1- (number) number)
   (= (number &rest number) boolean) (/= (number &rest number) boolean)
   (< (real &rest real) boolean) (> (real &rest real) boolean)
   (<= (real &rest real) boolean) (>= (real &rest real) boolean)
   (min (real &rest real) real) (max (real &rest real) real)
   (abs (number) (real 0)) (sqrt (number) number) (expt (number number) number)
   (zerop (number) boolean) (plusp (real) boolean) (minusp (real) boolean)
   (evenp (integer) boolean) (oddp (integer) boolean)
   (floor (real &optional real) integer) (ceiling (real &optional real) integer)
   (truncate (real &optional real) integer) (round (real &optional real) integer)
   (mod (real real) real) (rem (real real) real)
   (gcd (&rest integer) (integer 0)) (lcm (&rest integer) (integer 0))
   (float (real &optional float) float) (rational (real) rational)
   (parse-integer (string &key (:start (integer 0)) (:end (or null (integer 0)))
                          (:radix (integer 2 36)) (:junk-allowed t))
                  (or integer null))
   ;; characters and strings
   (char-code (character) (integer 0)) (code-char ((integer 0)) (or character null))
   (char-upcase (character) character) (char-downcase (character) character)
   (alpha-char-p (character) boolean) (digit-char-p (character &optional (integer 2 36)) (or (integer 0) null))
   (char (string (integer 0)) character) (schar (simple-string (integer 0)) character)
   (string-upcase ((or string symbol character) &key (:start (integer 0)) (:end (or null (integer 0)))) string)
   (string-downcase ((or string symbol character) &key (:start (integer 0)) (:end (or null (integer 0)))) string)
   (string-trim (sequence (or string symbol character)) string)
   (string= ((or string symbol character) (or string symbol character) &key (:start1 (integer 0)) (:end1 (or null (integer 0))) (:start2 (integer 0)) (:end2 (or null (integer 0)))) boolean)
   (string-equal ((or string symbol character) (or string symbol character) &key (:start1 (integer 0)) (:end1 (or null (integer 0))) (:start2 (integer 0)) (:end2 (or null (integer 0)))) boolean)
   (string ((or string symbol character)) string)
   (make-string ((integer 0) &key (:initial-element character) (:element-type t)) simple-string)
   (symbol-name (symbol) string) (intern (string &optional (or package string symbol character)) symbol)
   (make-symbol (string) symbol) (keywordp (t) boolean)
   ;; conses and lists
   (car (list) t) (cdr (list) t) (first (list) t) (rest (list) t)
   (second (list) t) (third (list) t) (cadr (list) t) (cddr (list) t)
   (cons (t t) cons) (list (&rest t) list) (list* (t &rest t) t)
   (nth ((integer 0) list) t) (nthcdr ((integer 0) list) t)
   (last (list &optional (integer 0)) t) (butlast (list &optional (integer 0)) list)
   (append (&rest t) t) (reverse (sequence) sequence) (nreverse (sequence) sequence)
   (member (t list &key (:key t) (:test t) (:test-not t)) list)
   (assoc (t list &key (:key t) (:test t) (:test-not t)) list)
   (getf (list t &optional t) t)
   (endp (list) boolean) (null (t) boolean) (not (t) boolean)
   (consp (t) boolean) (listp (t) boolean) (atom (t) boolean)
   ;; sequences
   (length (sequence) (integer 0)) (elt (sequence (integer 0)) t)
   (subseq (sequence (integer 0) &optional (or null (integer 0))) sequence)
   (copy-seq (sequence) sequence)
   (find (t sequence &key (:from-end t) (:test t) (:test-not t) (:start (integer 0)) (:end (or null (integer 0))) (:key t)) t)
   (position (t sequence &key (:from-end t) (:test t) (:test-not t) (:start (integer 0)) (:end (or null (integer 0))) (:key t)) (or (integer 0) null))
   (count (t sequence &key (:from-end t) (:test t) (:test-not t) (:start (integer 0)) (:end (or null (integer 0))) (:key t)) (integer 0))
   (remove (t sequence &key (:from-end t) (:test t) (:test-not t) (:start (integer 0)) (:end (or null (integer 0))) (:count t) (:key t)) sequence)
   (sort (sequence (or function symbol) &key (:key t)) sequence)
   (mapcar ((or function symbol) list &rest list) list)
   (mapc ((or function symbol) list &rest list) list)
   (reduce ((or function symbol) sequence &key (:key t) (:from-end t) (:start (integer 0)) (:end (or null (integer 0))) (:initial-value t)) t)
   (every ((or function symbol) sequence &rest sequence) boolean)
   (some ((or function symbol) sequence &rest sequence) t)
   (aref (array &rest (integer 0)) t) (svref (simple-vector (integer 0)) t)
   (vector (&rest t) simple-vector)
   (make-array ((or (integer 0) list) &key (:element-type t) (:initial-element t) (:initial-contents t) (:adjustable t) (:fill-pointer t) (:displaced-to t) (:displaced-index-offset t)) array)
   ;; hash tables
   (make-hash-table (&key (:test t) (:size t) (:rehash-size t) (:rehash-threshold t)) hash-table)
   (gethash (t hash-table &optional t) t) (remhash (t hash-table) boolean)
   (hash-table-count (hash-table) (integer 0)) (clrhash (hash-table) hash-table)
   ;; functions, symbols, objects
   (funcall ((or function symbol) &rest t) t) (apply ((or function symbol) &rest t) t)
   (symbol-function (symbol) function) (fdefinition ((or symbol cons)) function)
   (eq (t t) boolean) (eql (t t) boolean) (equal (t t) boolean) (equalp (t t) boolean)
   (identity (t) t) (values (&rest t) t)
   (type-of (t) t) (typep (t t &optional t) boolean)
   ;; printing
   (print (t &optional t) t) (prin1 (t &optional t) t) (princ (t &optional t) t)
   (terpri (&optional t) null) (write-string (string &optional t &key (:start (integer 0)) (:end (or null (integer 0)))) string)
   (write-line (string &optional t &key (:start (integer 0)) (:end (or null (integer 0)))) string)
   (prin1-to-string (t) simple-string) (princ-to-string (t) simple-string)
   (format ((or null (eql t) stream string) (or string function) &rest t) (or null string))))

