;;; sly-cl-forms.el --- Send Lisp code to SLY/SLIME without interning in CL-USER  -*- lexical-binding: t; -*-

;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; A form sent to the Lisp is read in the buffer's package, so a helper
;; variable written `cl-user::s' (or plain `s') is interned there and stays
;; in the user's image.  Uninterned symbols don't help: SLY prints requests
;; with `print-circle' off, so each `#:s' would read as a different symbol.
;;
;; `sly-cl-forms-call' instead prints a lambda to a string, which the Lisp
;; reads in a package of our own (`sly-cl-forms-package', using only CL),
;; with the standard readtable and *READ-EVAL* off, then calls on ARGS:
;;
;;   (sly-eval (sly-cl-forms-call '(lambda (name) (find-symbol name "CL"))
;;                                "CAR"))
;;
;; Write the lambda with plain symbols: they read as CL's.  Other packages
;; need a prefix (`slynk::parse-symbol'), and only resolve at run time, so a
;; package that doesn't exist yet is an error only when that code runs.
;; ARGS are ordinary Lisp forms, evaluated as usual before the call.

;;; Code:

(require 'cl-lib)

(defconst sly-cl-forms-package "SLY-CL-FORMS-USER"
  "The package lambdas from `sly-cl-forms-call' are read in.")

(defun sly-cl-forms-call (lambda &rest args)
  "Return a form that calls LAMBDA, a Lisp lambda expression, on ARGS.
LAMBDA is read in `sly-cl-forms-package', so its symbols are never
interned in the user's packages.  See the Commentary."
  (let ((text (let ((print-quoted nil) (print-circle nil)
                    (print-escape-newlines nil) (print-escape-nonascii nil)
                    (print-length nil) (print-level nil))
                (prin1-to-string lambda)))
        (pkg sly-cl-forms-package))
    `(cl:funcall
      (cl:let ((cl:*package*
                (cl:or (cl:find-package ,pkg)
                       ;; Another thread may make it first.
                       (cl:ignore-errors (cl:make-package ,pkg :use (cl:quote ("COMMON-LISP"))))
                       (cl:find-package ,pkg)))
               (cl:*readtable* (cl:copy-readtable cl:nil))
               (cl:*read-eval* cl:nil))
        (cl:eval (cl:read-from-string ,text)))
      ,@args)))

(defun sly-cl-forms-guard (form)
  "Return a form that runs FORM and turns any failure into (:failed MESSAGE).
That covers errors and stack or heap exhaustion (any `serious-condition'),
so a failed request never opens the debugger."
  (sly-cl-forms-call
   '(lambda (thunk)
      (handler-case (funcall thunk)
        (serious-condition (e)
          (list :failed (or (ignore-errors (princ-to-string e))
                            (prin1-to-string (type-of e)))))))
   `(cl:lambda cl:nil ,form)))

;;;; Loading our Lisp files

(defconst sly-cl-forms--loader
  '(lambda (package text name dir &aux (key (intern package "KEYWORD")))
     ;; Loads TEXT unless PACKAGE exists.  DIR: a directory string, T for
     ;; ~/.cache/sly-flymake/, or NIL to load the source every time.
     ;; Another request may be loading it right now: PACKAGE exists before
     ;; its functions do, so wait for that to finish.
     (loop repeat 600
           while (eq (get key :sly-cl-forms-state) :loading)
           do (sleep 0.05))
     (unless (find-package package)
       (setf (get key :sly-cl-forms-state) :loading)
       (unwind-protect
         ;; Read our source the same way whatever the buffer's package and
         ;; readtable are.
         (let ((*package* (find-package "COMMON-LISP-USER"))
               (*readtable* (copy-readtable nil)))
           (flet ((load-text () (with-input-from-string (s text) (load s))))
             (if (null dir)
                 (load-text)
                 (handler-case
                     (let* ((fasl (merge-pathnames
                                   (concatenate 'string name
                                                (remove-if-not #'alphanumericp (lisp-implementation-version))
                                                ".fasl")
                                   (if (stringp dir)
                                       (pathname dir)
                                       (merge-pathnames ".cache/sly-flymake/" (user-homedir-pathname)))))
                            (src (make-pathname :type "lisp" :defaults fasl)))
                       (unless (probe-file fasl)
                         (ensure-directories-exist fasl)
                         (with-open-file (out src :direction :output :if-exists :supersede)
                           (write-string text out))
                         (let ((*standard-output* (make-broadcast-stream))
                               (*error-output* (make-broadcast-stream)))
                           (unless (compile-file src :output-file fasl)
                             (error "Compile-file failed"))))
                       (load fasl))
                   (error () (load-text))))))
         (setf (get key :sly-cl-forms-state) :ready))))
  "Lisp lambda that loads one of our Lisp files; see `sly-cl-forms-load-form'.")

(defconst sly-cl-forms--waiter
  '(lambda (package &aux (key (intern package "KEYWORD")))
     (loop repeat 600
           while (let ((state (get key :sly-cl-forms-state)))
                   (or (eq state :loading)
                       ;; Sent, but that request hasn't started loading yet.
                       (and (null state) (null (find-package package)))))
           do (sleep 0.05)))
  "Lisp lambda that waits (30 s at most) while another request loads a file.")

(defun sly-cl-forms-wait-form (package)
  "Return a form that waits while another request is still loading PACKAGE.
Requests run in their own threads, so when SLY connects a second one can
arrive while the first is loading the file it was told not to send again."
  (sly-cl-forms-call sly-cl-forms--waiter package))

(defun sly-cl-forms--sly-connection-p (conn)
  (and conn (memq conn (bound-and-true-p sly-net-processes))))

(defun sly-cl-forms-load-form (file package conn fasl-dir &optional after)
  "A form that loads FILE into the Lisp unless PACKAGE (a string) exists.
FILE's text is sent, so the Lisp needn't see Emacs's files.  It goes once
per connection CONN, since it is tens of kilobytes; when CONN already got
it, the form only waits for a load still in progress.  Return nil when
`sly-cl-forms-require' loaded it as a Slynk module, or when SLY knows the
Lisp isn't SBCL.
With FASL-DIR (a directory as the Lisp sees it, or t for the Lisp's
~/.cache/sly-flymake/) the Lisp compiles it once to a fasl there, named by
a hash of the text, and loads the text as source if that fails.
AFTER lists the files whose macros and structures FILE's code uses: their
text counts for the hash too, or a change there would leave an old fasl."
  (cond
   ((and (sly-cl-forms--sly-connection-p conn)
         (or (member package (sly-lisp-modules conn))
             ;; Our Lisp files are SBCL-only: don't send them elsewhere.
             (let ((impl (sly-lisp-implementation-type conn)))
               (and impl (not (equal impl "SBCL"))))))
    nil)
   ((and conn (member package (process-get conn 'sly-cl-forms-sent)))
    (sly-cl-forms-wait-form package))
   (t
    (when conn (process-put conn 'sly-cl-forms-sent
                            (cons package (process-get conn 'sly-cl-forms-sent))))
    (cl-flet ((text-of (f) (with-temp-buffer (insert-file-contents f) (buffer-string))))
      (let* ((text (text-of file))
             (name (format "%s-%s-" (file-name-base file)
                           (substring (secure-hash 'sha1 (concat text (mapconcat #'text-of after "")))
                                      0 12))))
        (sly-cl-forms-call sly-cl-forms--loader package text name
                           (cond ((stringp fasl-dir) (file-name-as-directory fasl-dir))
                                 (fasl-dir 'cl:t)
                                 (t 'cl:nil))))))))

(declare-function sly-eval "sly")
(declare-function sly-connected-p "sly")
(declare-function sly-current-connection "sly")
(declare-function sly-lisp-implementation-type "sly")
(declare-function sly-lisp-modules "sly")
(declare-function sly-from-lisp-filename "sly")
(declare-function sly-to-lisp-filename "sly")
(defvar sly-current-thread)

(defun sly-cl-forms-require (files &optional any-lisp)
  "Load FILES, our Slynk modules, into the current SLY connection's Lisp.
Each file is NAME.lisp and provides the module NAME; Slynk compiles it into
its own fasl directory and reloads it when the source changes.  Only on
SBCL unless ANY-LISP is non-nil, and quietly does nothing when the Lisp
can't see the files (Docker, another host): `sly-cl-forms-load-form' then
sends their text instead.
Returns non-nil when they all loaded."
  (when (and (fboundp 'sly-connected-p) (sly-connected-p)
             ;; Nil while SLY is still connecting: contribs are enabled
             ;; before it knows the Lisp, and `sly-connected-hook' runs after.
             (sly-lisp-implementation-type)
             (or any-lisp (equal (sly-lisp-implementation-type) "SBCL")))
    (setq files (cl-remove-if (lambda (f) (member (upcase (file-name-base f)) (sly-lisp-modules)))
                              files))
    (or (null files)
    (let* ((sly-current-thread t)
           (dirs (delete-dups
                  (mapcar (lambda (f) (sly-to-lisp-filename (file-name-directory f)))
                          files)))
           (result
            (ignore-errors
              (sly-eval
               (sly-cl-forms-guard
                `(cl:progn
                  (slynk:slynk-add-load-paths (cl:quote ,dirs))
                  (slynk:slynk-require (cl:quote ,(mapcar #'file-name-base files)))))))))
      (when (and (consp result) (listp (car result)) (not (eq (car result) :failed)))
        ;; What `(setf (sly-lisp-modules) ...)' does, without needing SLY
        ;; at compile time for its setter.
        (process-put (sly-current-connection) 'sly-lisp-modules (car result))
        t)))))

(defun sly-cl-forms-each-editing-buffer (fn)
  "Call FN in each buffer with `sly-editing-mode' on."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-editing-mode) (funcall fn)))))

(defun sly-cl-forms-contrib-hook (hook-fn)
  "Run HOOK-FN on each new SLY connection, and now if connected.
It runs before `sly-flymake' starts checking (which would send text)."
  (add-hook 'sly-connected-hook hook-fn -50)
  (when (and (fboundp 'sly-connected-p) (sly-connected-p))
    (funcall hook-fn)))

(provide 'sly-cl-forms)
;;; sly-cl-forms.el ends here
