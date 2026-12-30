;;;; store.lisp: what checking one buffer teaches the checks of the others.
;;;;
;;;; Modeled on the emacs.d checker, which trusts inferred results across
;;;; functions and re-checks every caller when one changes.  Here each check
;;;; of a buffer (or of a file, by SCAN-FILES) leaves its DEFUNs' signatures
;;;; in a store, keyed by the buffer it came from.  Checks of other buffers
;;;; use them, on every implementation, whether or not the file was ever
;;;; loaded.  When a signature changes, the check returns the buffers that
;;;; call it, so the editor can check those again.
;;;;
;;;; The store is replaced, never changed in place: a check builds a new one
;;;; and sets *STORE* to it.  Two checks finishing at once can lose one's
;;;; update (the next check puts it back), but readers never see a table
;;;; that is half written, and no locks are needed.

(in-package #:cl-types)

(defstruct (store (:copier nil))
  (signatures (make-hash-table :test 'equal)) ; name -> (buffer-id . SIGNATURE)
  (callers (make-hash-table :test 'equal)))   ; name -> list of buffer-ids that call it

(defvar *store* (make-store) "Signatures from buffers and files checked so far.")
(defvar *buffer-id* nil "The buffer being checked, or NIL to leave the store alone.")
(defvar *called* nil "Names called by the buffer being checked: hash name -> T.")

(defun store-key (name)
  "NAME as the store knows it: a symbol the reader made up for a name the
image doesn't have is known by its PACKAGE:NAME, the same in every read."
  (cond ((and (symbolp name) (get name 'source-key)))
        ((and (consp name) (eq (car name) 'setf)) (list 'setf (store-key (second name))))
        (t name)))

(defun stored-signature (name)
  (let ((e (gethash (store-key name) (store-signatures *store*))))
    (and e (not (equal (car e) *buffer-id*)) (cdr e))))

(defun note-called (name)
  (when *called* (setf (gethash (store-key name) *called*) t)))

(defun signature-key (sig)
  "What callers depend on in SIG, for telling whether it changed."
  (and sig
       (list (mapcar #'show-type (signature-required sig))
             (mapcar #'show-type (signature-optional sig))
             (and (signature-rest sig) (show-type (signature-rest sig)))
             (mapcar (lambda (k) (cons (car k) (show-type (cdr k)))) (signature-keys sig))
             (show-type (signature-result sig))
             (sort (mapcar #'symbol-name (signature-signals sig)) #'string<))))

(defun inferred-by-key (key inferred)
  (loop for sym being the hash-keys of inferred using (hash-value sig)
        when (equal (store-key sym) key) return sig))

(defun update-store (buffer-id inferred called)
  "Record BUFFER-ID's INFERRED signatures and the names it CALLED. Returns the
other buffers that call a function whose signature changed or went away."
  (let* ((old *store*)
         (new (make-store))
         (changed '()))
    ;; signatures: copy the others', then this buffer's new ones
    (maphash (lambda (name e)
               (if (equal (car e) buffer-id)
                   (unless (equal (signature-key (cdr e)) (signature-key (inferred-by-key name inferred)))
                     (push name changed))
                   (setf (gethash name (store-signatures new)) e)))
             (store-signatures old))
    (maphash (lambda (sym sig &aux (name (store-key sym)))
               (unless (or (gethash name (store-signatures new))
                           (let ((e (gethash name (store-signatures old))))
                             (and e (equal (car e) buffer-id))))
                 (push name changed))
               (setf (gethash name (store-signatures new)) (cons buffer-id sig)))
             inferred)
    ;; callers
    (maphash (lambda (name ids)
               (let ((rest (remove buffer-id ids :test #'equal)))
                 (when rest (setf (gethash name (store-callers new)) rest))))
             (store-callers old))
    (maphash (lambda (name v)
               (declare (ignore v))
               (push buffer-id (gethash name (store-callers new))))
             called)
    (setf *store* new)
    (remove-duplicates
     (loop for name in changed
           append (remove buffer-id (gethash name (store-callers new)) :test #'equal))
     :test #'equal)))

(defun forget-buffer (buffer-id)
  "Drop what BUFFER-ID taught the store, as when its buffer is killed."
  (update-store buffer-id (make-hash-table :test 'equal) (make-hash-table :test 'equal)))

(defun reset-store () (setf *store* (make-store)))
