;;;; conditions.lisp: which conditions can a function let out?
;;;;
;;;; Modeled on slynk-conditions in the emacs.d checker, in a smaller form.
;;;; While a DEFUN is walked, every ERROR, SIGNAL or CERROR with a known
;;;; condition, and every call of a function known to signal, adds what it
;;;; signals to the function's SIGNATURE-SIGNALS, less what a HANDLER-CASE or
;;;; IGNORE-ERRORS around it catches.  Callers pick that up like a result
;;;; type: across the buffer by the same repeated pass, and across buffers
;;;; through the store.
;;;;
;;;; What it says is a "can", and silence proves nothing: no implementation
;;;; records what compiled code signals, so a callee is known only when it is
;;;; in this buffer, in a checked one, or in *KNOWN-SIGNALS*.  Left out on
;;;; purpose, as there: WARN, and the TYPE-ERRORs nearly any call can give.
;;;; Not done yet: restarts, handlers that decline, and HANDLER-BIND, which
;;;; is taken to catch nothing.

(in-package #:cl-types)

(defun literal-arg (args key default)
  (let ((tail (member key args)))
    (if tail (second tail) default)))

(defparameter *known-signals*
  `((open . ,(lambda (args)
               (unless (and (null (literal-arg (cdr args) :if-does-not-exist :error))
                            (eq (literal-arg (cdr args) :direction :input) :input))
                 '(file-error))))
    (read-line . ,(lambda (args) (when (or (< (length args) 2) (second args)) '(end-of-file))))
    (read-char . ,(lambda (args) (when (or (< (length args) 2) (second args)) '(end-of-file))))
    (read . ,(lambda (args) (append (when (or (< (length args) 2) (second args)) '(end-of-file))
                                    '(reader-error))))
    (read-from-string . ,(lambda (args) (append (when (or (< (length args) 2) (second args)) '(end-of-file))
                                                '(reader-error))))
    (parse-integer . ,(lambda (args) (unless (literal-arg (cdr args) :junk-allowed nil) '(parse-error))))
    (load file-error) (delete-file file-error) (rename-file file-error) (truename file-error)
    (probe-file file-error) (directory file-error) (ensure-directories-exist file-error)
    (file-write-date file-error))
  "What CL functions signal, besides the TYPE-ERRORs any call can give:
(NAME CONDITION...) or (NAME . FUNCTION-OF-THE-ARGUMENT-FORMS).")

(defun known-signals (name args)
  (let ((e (assoc name *known-signals*)))
    (cond ((null e) '())
          ((functionp (cdr e)) (funcall (cdr e) args))
          (t (cdr e)))))

(defun condition-subtype-p (c spec)
  (or (eq spec t) (eq c spec)
      (and (gethash c *buffer-classes*) (member spec (buffer-class-supers c)))
      (let ((supers (and (gethash c *buffer-classes*) (buffer-class-supers c))))
        (some (lambda (s) (and (not (gethash s *buffer-classes*))
                               (ignore-errors (subtypep s spec))))
              supers))
      (ignore-errors (values (subtypep c spec)))))

(defun note-signals (conditions form)
  "FORM can signal CONDITIONS here; keep what no handler around it catches."
  (when (and conditions (listp *signals*))
    (let ((out (remove-if (lambda (c)
                            (some (lambda (types) (some (lambda (spec) (condition-subtype-p c spec)) types))
                                  *catching*))
                          (remove-duplicates conditions))))
      (when out
        (setf *signals* (union *signals* out))
        (when *collect* (push (list* form *function-name* out) *signal-sites*))))))

(defun condition-of-error-form (op args)
  "The condition (ERROR 'X ...), (ERROR \"...\") and the like signal."
  (let ((datum (if (eq op 'cerror) (second args) (first args))))
    (cond ((quoted-symbol datum))
          ((stringp datum) (if (eq op 'signal) 'simple-condition 'simple-error))
          (t nil))))

(defun call-signals (name args)
  (let ((sig (lookup-signature name)))
    (append (and sig (signature-signals sig)) (known-signals name args))))

(defun serious-p (c)
  (condition-subtype-p c 'error))

(defun signals-label (conditions)
  (let ((*print-case* :downcase) (sorted (sort (copy-list conditions) #'string< :key #'symbol-name)))
    (format nil "signals ~a~@[ +~d~]" (first sorted) (and (cdr sorted) (length (cdr sorted))))))

(defvar *boundary-diagnostics* t
  "Report an error that gets out of a boundary as a diagnostic.  The Slynk
side turns this off: sly-flymake reports it from the signal sites.")

(defun report-boundaries ()
  "An error that gets out of a function named in *BOUNDARIES*."
  (dolist (site (and *boundary-diagnostics* *signal-sites*))
    (destructuring-bind (form name &rest conds) site
      (let ((serious (remove-if-not #'serious-p conds)))
        (when (and serious name (member (symbol-name name) *boundaries* :test #'string-equal))
          (let ((*context* form) (*located* form) (*print-case* :downcase))
            (report :type-warning form "~a doesn't handle ~{~a~^, ~}" name serious)))))))
