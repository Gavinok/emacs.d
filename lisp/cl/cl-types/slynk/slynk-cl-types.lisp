;;;; slynk-cl-types.lisp: the Slynk side of cl-types.
;;;;
;;;; Answers your sly-flymake's requests when the Lisp isn't SBCL (or when its
;;;; SBCL checker fails), in the same shape slynk-flymake:check-buffer
;;;; answers them, so sly-flymake's Flymake backend, hints and signal
;;;; commands work unchanged.  Plain lists in and out; nothing here uses SLY's
;;;; own packages.  SLY runs each request on a worker thread where the Lisp
;;;; has threads.
;;;;
;;;;   (slynk-cl-types:check-buffer TEXT PACKAGE &key buffer-id hints types boundaries)
;;;;   => (:diagnostics ((START END SEVERITY MESSAGE DATA) ...)
;;;;       :hints (PLIST ...) :signals (PLIST ...) :stale (BUFFER-ID ...)
;;;;       :stats (...) :problems (STRING ...))
;;;;
;;;; SEVERITY is :error (unreadable text), :type-error, :type-warning or
;;;; :type-note.  Offsets are 0-based characters into TEXT.  On any error,
;;;; (:failed MESSAGE).

(defpackage #:slynk-cl-types
  (:use #:cl)
  (:export #:check-buffer #:scan-system #:*client*))

(in-package #:slynk-cl-types)

(defvar *client* nil
  "The cl-types client to check with, or NIL for CL-TYPES:MAKE-DEFAULT-CLIENT.
Set it to an instance of your own subclass to add a library's types.")

(defun client () (or *client* (cl-types:make-default-client)))

(defun hint-plist (h)
  (let ((kind (cl-types:hint-kind h)))
    (case kind
      (:signature
       (let* ((label (cl-types:hint-label h))
              (arrow (search " → " label)))
         (list :kind :signature :at (cl-types:hint-start h) :label label
               :arguments (subseq label 0 arrow) :result (subseq label (+ arrow 3)))))
      (t (list :kind kind :at (cl-types:hint-start h) :label (cl-types:hint-label h))))))

(defun names (conditions)
  (let ((*print-case* :downcase))
    (mapcar #'princ-to-string conditions)))

(defun site-plist (site)
  (destructuring-bind (start end name boundary conditions) site
    (let ((*print-case* :downcase))
      (list :start start :end end :kind (if boundary :boundary :call)
            :message (if boundary
                         (format nil "~a doesn't handle ~{~a~^, ~}" name
                                 (names (remove-if-not #'cl-types::serious-p conditions)))
                         (format nil "can signal ~{~a~^, ~}" (names conditions)))
            :conditions (loop for c in conditions for i from 0
                              collect (list :name (princ-to-string c) :rank i :restarts '()))))))

(defun check-buffer (text package &key buffer-id hints (types :relaxed) boundaries
                     clear-cache repl &allow-other-keys)
  (declare (ignore clear-cache repl))
  (handler-case
      (let ((t0 (get-internal-real-time)) (cl-types::*boundary-diagnostics* nil))
        (if (eq types :off)
            (list :diagnostics '() :hints '())
            (multiple-value-bind (diags hs problems stale sites)
                (cl-types:check-string text :package package :hints hints
                                            :strictness (if (eq types :certain) :certain :relaxed)
                                            :buffer-id buffer-id :boundaries boundaries
                                            :client (client))
              (list :diagnostics
                    (append (mapcar (lambda (p) (list (first p) (second p) :error (third p) nil)) problems)
                            (mapcar (lambda (d)
                                      (list (cl-types:diagnostic-start d) (cl-types:diagnostic-end d)
                                            (cl-types:diagnostic-severity d)
                                            (cl-types:diagnostic-message d) nil))
                                    diags))
                    :hints (and hints (mapcar #'hint-plist hs))
                    :signals (mapcar #'site-plist sites)
                    :stale stale
                    :stats (list :checker "cl-types"
                                 :client (symbol-name (class-name (class-of (client))))
                                 :lisp-ms (round (* 1000 (- (get-internal-real-time) t0))
                                                 internal-time-units-per-second))))))
    (serious-condition (c)
      (list :failed (handler-case (princ-to-string c)
                      (error () (format nil "a ~a" (type-of c))))))))

(defun scan-system (name)
  "Learn the signatures of the ASDF system NAME's files, for sly-flymake-scan-system."
  (handler-case
      (let ((t0 (get-internal-real-time))
            (before (hash-table-count (cl-types::store-signatures cl-types::*store*))))
        (let ((after (cl-types:scan-system name :client (client))))
          (list :functions (- after before)
                :signalling (loop for e being the hash-values of (cl-types::store-signatures cl-types::*store*)
                                  count (cl-types:signature-signals (cdr e)))
                :files 0 :problems 0
                :ms (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))
    (serious-condition (c) (list :failed (princ-to-string c)))))
