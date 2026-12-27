;;; sly-flymake.el --- Flymake diagnostics and typed holes over SLY  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Prototype.  Sends the whole buffer to the connected Lisp, which compiles
;; each top-level form with SBCL without running it (see slynk-flymake.lisp)
;; and returns warnings and typed holes with exact positions.
;;
;; Usage:
;;   (load "/path/to/sly-flymake.el")
;;   M-x sly-flymake-mode   in a Lisp buffer, with SLY connected
;;
;; Write `_' where an expression should go to get a typed hole: the
;; diagnostic says what type the spot needs and what could fill it, and
;; `sly-flymake-fill-hole' inserts a candidate.  It and `sly-flymake-next-hole'
;; are unbound; bind them yourself, e.g.
;;   (keymap-set sly-editing-mode-map "C-c C-h" #'sly-flymake-fill-hole)
;;
;; A type checker (slynk-types.lisp, next to this file) runs after SBCL's
;; compile.  It adds what SBCL doesn't say: calls that will fail because of
;; what another function returns, mypy-style "may not be" warnings for
;; declared types, MAKE-INSTANCE initargs, CLOS methods, and the result of
;; `(reveal-type FORM)' as a note.  Its diagnostics have the type names
;; "type" and "type?" in the diagnostics buffer.  Set
;; `sly-flymake-types-file' to nil to turn it off, and
;; `sly-flymake-type-strictness' to say how much it reports.
;;
;; Nothing showing up?  M-x sly-flymake-status says why: not connected,
;; a check stuck or failed, the backend disabled, wrong package...  Failures
;; also show as an error on the first line and in M-x flymake-switch-to-log-buffer.
;;
;; Tested under SLY 1.0.43 and SLIME 2.28 on SBCL 2.6.11.

;;; Code:

(require 'flymake)
(require 'cl-lib)

(defgroup sly-flymake nil
  "Flymake diagnostics from the connected Lisp."
  :group 'flymake)

(defvar sly-flymake--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defcustom sly-flymake-lisp-file
  (expand-file-name "slynk-flymake.lisp" sly-flymake--dir)
  "Lisp side of the backend, loaded into the image on first use."
  :type 'file)

(defcustom sly-flymake-typed-holes-file nil
  "If non-nil, the slynk-typed-holes.lisp file to load as well.
When it is loaded, holes use its ranking instead of the built-in one."
  :type '(choice (const nil) file))

(defcustom sly-flymake-types-file
  (expand-file-name "slynk-types.lisp" sly-flymake--dir)
  "The type checker's Lisp side, loaded with the backend.  nil turns it off."
  :type '(choice (const :tag "No type checking" nil) file))

(defcustom sly-flymake-type-strictness 'relaxed
  "How much the type checker reports.
nil: only calls that can never work.
`relaxed': those, plus values whose declared or inferred type may not fit,
leaving out number and array mismatches that untyped code is full of.
`pedantic': every value that may not fit."
  :type '(choice (const :tag "Certain errors only" nil)
                 (const :tag "Relaxed" relaxed)
                 (const :tag "Pedantic" pedantic)))

(defcustom sly-flymake-type-warning-type :warning
  "Flymake type for the type checker's \"may not be\" warnings."
  :type '(choice (const :warning) (const :note)))

(defcustom sly-flymake-style-warning-type :warning
  "Flymake type for SBCL style warnings (undefined functions, unused variables)."
  :type '(choice (const :warning) (const :note)))

(defcustom sly-flymake-report-notes nil
  "Also show SBCL optimization notes."
  :type 'boolean)

(defcustom sly-flymake-timeout 20
  "Seconds to wait for the Lisp to answer a check before giving up on it.
A check that times out is reported as an error diagnostic on the first line
\(and in the *Flymake log*), so a busy or stuck Lisp doesn't leave Flymake
waiting forever.  nil waits forever."
  :type '(choice (const :tag "Wait forever" nil) number))

(defcustom sly-flymake-fasl-directory t
  "Where the Lisp compiles its side to, so it loads fast in a new image.
t means ~/.cache/sly-flymake/ in the Lisp's home directory.  A string is
a directory as the Lisp process sees it (which differs from Emacs's view
when the Lisp runs in Docker or on another host).  nil loads the source
every time instead."
  :type '(choice (const :tag "Lisp's ~/.cache/sly-flymake/" t)
                 (const :tag "Load source" nil)
                 (string :tag "Directory in the Lisp")))

(defface sly-flymake-hole
  '((t :inherit flymake-note :box (:line-width -1)))
  "Face for typed holes.")

(put 'sly-flymake-hole 'flymake-category 'flymake-note)
(put 'sly-flymake-hole 'face 'sly-flymake-hole)
(put 'sly-flymake-hole 'flymake-type-name "hole")

;; Type checker diagnostics: a "type" error will fail every time the code
;; runs, so it looks like SBCL's own type warnings; a "type?" warning may.
(put 'sly-flymake-type-error 'flymake-category 'flymake-warning)
(put 'sly-flymake-type-error 'flymake-type-name "type")
(put 'sly-flymake-type-warning 'flymake-type-name "type?")
(put 'sly-flymake-type-note 'flymake-category 'flymake-note)
(put 'sly-flymake-type-note 'flymake-type-name "type")

(defvar-local sly-flymake-hints-function nil
  "When non-nil, each check also asks for type hints and calls this with
the buffer and a list of hints, in buffer positions: (POS KIND LABEL),
(POS :narrow TYPE VARIABLE), or (START END :type LABEL) for the type of
the form there.  Set by
`sly-flymake-inlay-hints-mode'.")

(defvar-local sly-flymake--request 0)
(defvar sly-flymake--clear-cache nil
  "Non-nil asks the Lisp side to forget cached results on the next check.")
(defvar sly-flymake-last-stats nil
  "Stats plist from the last check, with :emacs-ms added: round trip time.")

;;;; Transport: SLY if connected, else SLIME.

(defun sly-flymake--backend ()
  (cond ((and (fboundp 'sly-connected-p) (sly-connected-p)) 'sly)
        ((and (fboundp 'slime-connected-p) (slime-connected-p)) 'slime)))

(declare-function sly-dispatch-event "sly")
(declare-function slime-dispatch-event "slime")
(declare-function sly-current-package "sly")
(declare-function slime-current-package "slime")
(declare-function slime-lisp-package "slime")
(declare-function sly-current-connection "sly")
(declare-function slime-current-connection "slime")
(declare-function sly-to-lisp-filename "sly")
(declare-function sly-from-lisp-filename "sly")
(declare-function slime-to-lisp-filename "slime")
(declare-function slime-from-lisp-filename "slime")

(defun sly-flymake--connection ()
  (pcase (sly-flymake--backend)
    ('sly (sly-current-connection))
    ('slime (slime-current-connection))))

;; File names cross through SLY's translations (`sly-filename-translations',
;; TRAMP), so they work when the Lisp runs in Docker or on another host.
(defun sly-flymake--lisp-filename (file)
  "FILE (an Emacs file name) as the Lisp sees it."
  (let ((f (expand-file-name file)))
    (pcase (sly-flymake--backend)
      ('sly (sly-to-lisp-filename f))
      ('slime (slime-to-lisp-filename f))
      (_ f))))

(defun sly-flymake--emacs-filename (file)
  "FILE (a file name from the Lisp) as Emacs sees it."
  (pcase (sly-flymake--backend)
    ('sly (sly-from-lisp-filename file))
    ('slime (slime-from-lisp-filename file))
    (_ file)))

(defun sly-flymake--eval-async (form cont)
  "Evaluate FORM in the connected Lisp, in a fresh worker thread, then call CONT.
Unlike `sly-eval-async', CONT is called on every outcome: with the value
when the Lisp returns one, and with (:failed MESSAGE) when the request is
aborted (say, from the debugger) or there is no connection.  So a caller
that marks a request in flight can always clear the mark."
  (let* ((conn (sly-flymake--connection))
         (k (lambda (reply)
             (let ((v (pcase reply
                        (`(:ok ,value) value)
                        (`(:abort ,condition)
                         (list :failed (format "The Lisp aborted the request%s"
                                               (if (member condition '(nil "nil" "NIL")) ""
                                                 (format ": %s" condition)))))
                        (_ (list :failed (format "Unexpected reply from the Lisp: %S" reply))))))
               ;; A failure may mean the Lisp side never loaded: send it again.
               (when (and conn (eq (car-safe v) :failed))
                 (process-put conn 'sly-flymake-sent nil))
               (funcall cont v)))))
    (pcase (sly-flymake--backend)
      ;; Thread t: a new worker, so a busy REPL thread doesn't hold up checks.
      ('sly (sly-dispatch-event (list :emacs-rex form (sly-current-package) t k)))
      ('slime (slime-dispatch-event (list :emacs-rex form (slime-current-package) t k)))
      (_ (funcall cont (list :failed "Not connected to a Lisp"))))))

(defun sly-flymake--initial-package ()
  "The package in effect at the top of the buffer."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (pcase (sly-flymake--backend)
        ('sly (or (sly-current-package) "CL-USER"))
        ('slime (or (slime-current-package) "CL-USER"))
        (_ "CL-USER")))))

;; The remote forms below are read by the Lisp in the buffer's package, so
;; every symbol in them is package-qualified: nothing gets interned into the
;; user's packages.

;; The Lisp side goes over the connection as text, so the Lisp needn't see
;; Emacs's files.  It is sent once per connection (and again after a failed
;; request), since it is tens of kilobytes.
(defun sly-flymake--wait-form (package)
  "A form that waits while another request is still loading PACKAGE.
Requests run in their own threads, so at connection time a second one
(from `sly-sync-marks-mode', say) can arrive while the first is loading
the file it was told not to send again."
  `(cl:let ((cl-user::key (cl:intern ,package "KEYWORD")))
     (cl:loop :repeat 600
              :while (cl:let ((cl-user::state (cl:get cl-user::key :sly-flymake-state)))
                      (cl:or (cl:eq cl-user::state :loading)
                             (cl:and (cl:null cl-user::state) (cl:null (cl:find-package ,package)))))
              :do (cl:sleep 0.05))))

(defun sly-flymake--wait-form-if-loading (package)
  "A form that waits while another request is loading PACKAGE right now."
  `(cl:loop :repeat 600
            :while (cl:eq (cl:get (cl:intern ,package "KEYWORD") :sly-flymake-state) :loading)
            :do (cl:sleep 0.05)))

(defun sly-flymake--load-form (file package)
  "A form that loads FILE into the Lisp unless PACKAGE (a string) exists.
FILE's text is sent; with `sly-flymake-fasl-directory', the Lisp compiles
it once to a fasl there, named by a hash of the text, and if that fails
loads the text as source.  When this connection already got it, the form
only waits for a load still in progress."
  (let ((conn (sly-flymake--connection)))
    (if (and conn (member package (process-get conn 'sly-flymake-sent)))
        (sly-flymake--wait-form package)
      (when conn (process-put conn 'sly-flymake-sent
                              (cons package (process-get conn 'sly-flymake-sent))))
      (let* ((text (with-temp-buffer (insert-file-contents file) (buffer-string)))
             (dir sly-flymake-fasl-directory)
             (name (format "%s-%s-" (file-name-base file)
                           (substring (secure-hash 'sha1 text) 0 12)))
             (load-text `(cl:with-input-from-string (cl-user::s cl-user::text)
                           (cl:load cl-user::s))))
        `(cl:progn
          ,(sly-flymake--wait-form-if-loading package)
          (cl:unless (cl:find-package ,package)
           (cl:setf (cl:get (cl:intern ,package "KEYWORD") :sly-flymake-state) :loading)
           (cl:unwind-protect
           (cl:let ((cl-user::text ,text))
             ,(if (not dir)
                  load-text
                `(cl:handler-case
                     (cl:let* ((cl-user::fasl
                                (cl:merge-pathnames
                                 (cl:concatenate 'cl:string ,name
                                                 (cl:remove-if-not (cl:function cl:alphanumericp)
                                                                   (cl:lisp-implementation-version))
                                                 ".fasl")
                                 ,(if (stringp dir)
                                      `(cl:pathname ,(file-name-as-directory dir))
                                    '(cl:merge-pathnames ".cache/sly-flymake/"
                                                         (cl:user-homedir-pathname)))))
                               (cl-user::src (cl:make-pathname :type "lisp" :defaults cl-user::fasl)))
                       (cl:unless (cl:probe-file cl-user::fasl)
                         (cl:ensure-directories-exist cl-user::fasl)
                         (cl:with-open-file (cl-user::out cl-user::src :direction :output
                                                          :if-exists :supersede)
                           (cl:write-string cl-user::text cl-user::out))
                         (cl:let ((cl:*standard-output* (cl:make-broadcast-stream))
                                  (cl:*error-output* (cl:make-broadcast-stream)))
                           (cl:unless (cl:compile-file cl-user::src :output-file cl-user::fasl)
                             (cl:error "Compile-file failed"))))
                       (cl:load cl-user::fasl))
                   (cl:error () ,load-text))))
             (cl:setf (cl:get (cl:intern ,package "KEYWORD") :sly-flymake-state) :ready))))))))

(defun sly-flymake--remote-call (function &rest args)
  "Return a form that loads the Lisp side if needed, then calls FUNCTION.
FUNCTION (a string) names a function in slynk-flymake; ARGS are its arguments.
Failures come back as (:failed MESSAGE), so a failed call never opens the
debugger: that covers errors, stack and heap exhaustion (any
`serious-condition'), and a Lisp other than SBCL."
  (let ((holes sly-flymake-typed-holes-file))
    `(cl:handler-case
         (cl:if (cl:not (cl:member :sbcl cl:*features*))
                (cl:list :failed (cl:format cl:nil "slynk-flymake needs SBCL, but this Lisp is ~A"
                                            (cl:lisp-implementation-type)))
                (cl:progn
                  ,(sly-flymake--load-form sly-flymake-lisp-file "SLYNK-FLYMAKE")
                  ,@(when holes
                      (list (sly-flymake--load-form holes "SLYNK-TYPED-HOLES")))
                  ,@(when sly-flymake-types-file
                      (list (sly-flymake--load-form sly-flymake-types-file "SLYNK-TYPES")))
                  (cl:funcall (cl:or (cl:find-symbol ,function "SLYNK-FLYMAKE")
                                     (cl:error "SLYNK-FLYMAKE has no function ~A; is ~A out of date?"
                                               ,function ,(file-name-nondirectory sly-flymake-lisp-file)))
                              ,@args)))
       (cl:serious-condition (cl-user::e)
         (cl:list :failed (cl:or (cl:ignore-errors (cl:princ-to-string cl-user::e))
                                 (cl:prin1-to-string (cl:type-of cl-user::e))))))))

(defun sly-flymake--form (text package clear &optional repl)
  `(cl:progn
    ,(sly-flymake--remote-call "CHECK-BUFFER" text package
                               :buffer-id (if repl (concat (buffer-name) " input")
                                            (or buffer-file-name (buffer-name)))
                               :clear-cache (if clear 'cl:t 'cl:nil)
                               :repl (if repl 'cl:t 'cl:nil)
                               :types (cond ((not sly-flymake-types-file) :off)
                                            ((eq sly-flymake-type-strictness 'pedantic) :pedantic)
                                            (sly-flymake-type-strictness :relaxed)
                                            (t :certain))
                               :hints (if sly-flymake-hints-function 'cl:t 'cl:nil))))

(defun sly-flymake--set-notes-form ()
  `(cl:let ((cl-user::s (cl:and (cl:find-package "SLYNK-FLYMAKE")
                                (cl:find-symbol "*REPORT-NOTES*" "SLYNK-FLYMAKE"))))
     (cl:when cl-user::s
       (cl:setf (cl:symbol-value cl-user::s) ,(if sly-flymake-report-notes 'cl:t 'cl:nil)))))

;;;; REPL buffers: check only the input after the prompt

(defun sly-flymake--repl-p ()
  (derived-mode-p 'sly-mrepl-mode 'slime-repl-mode))

(defvar slime-repl-input-start-mark)

(defun sly-flymake--repl-input-start ()
  "Buffer position where the input at the current REPL prompt starts."
  (cond ((derived-mode-p 'slime-repl-mode)
         (and slime-repl-input-start-mark (marker-position slime-repl-input-start-mark)))
        ((fboundp 'sly-mrepl--mark) (marker-position (sly-mrepl--mark)))
        ((get-buffer-process (current-buffer))
         (marker-position (process-mark (get-buffer-process (current-buffer)))))))

(defun sly-flymake--repl-package ()
  (pcase (sly-flymake--backend)
    ;; SLY's REPL finds its package from the prompt before point.
    ('sly (or (save-excursion (goto-char (point-max)) (sly-current-package)) "CL-USER"))
    ('slime (or (slime-lisp-package) "CL-USER"))))

;;;; Diagnostics

(defun sly-flymake--type (severity)
  (pcase severity
    (:error :error)
    (:warning :warning)
    (:style-warning sly-flymake-style-warning-type)
    (:note :note)
    (:hole 'sly-flymake-hole)
    (:type-error 'sly-flymake-type-error)
    (:type-warning
     (put 'sly-flymake-type-warning 'flymake-category
          (if (eq sly-flymake-type-warning-type :note) 'flymake-note 'flymake-warning))
     'sly-flymake-type-warning)
    (:type-note 'sly-flymake-type-note)
    (_ :warning)))

(defun sly-flymake--make-diagnostics (buffer result &optional base)
  "Make Flymake diagnostics in BUFFER from RESULT.
BASE is the buffer position of character 0 of the text that was checked."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (let ((max (point-max)) (base (or base 1))
            (diags (plist-get result :diagnostics)))
        (unless (and (listp result) (listp diags))
          (error "Expected (:diagnostics LIST ...)"))
        (mapcar (lambda (d)
                  (pcase-let ((`(,start ,end ,severity ,message ,data) d))
                    (unless (and (integerp start) (integerp end) (stringp message))
                      (error "Malformed diagnostic %S" d))
                    (let* ((beg (max (point-min) (min max (+ base start))))
                           (fin (min max (max (+ base end) (1+ beg)))))
                      (flymake-make-diagnostic buffer beg fin
                                               (sly-flymake--type severity)
                                               message data))))
                diags)))))

(defun sly-flymake--absolute-hints (result base)
  "RESULT's hints with buffer positions instead of offsets from BASE."
  (let ((base (or base 1)) (max (1+ (buffer-size))))
    (delq nil
          (mapcar (lambda (h)
                    (pcase h
                      (`(,start ,end :type ,label)
                       (and (integerp start) (integerp end)
                            (list (min max (+ base start)) (min max (+ base end)) :type label)))
                      (`(,pos ,kind ,label . ,more)
                       (and (integerp pos) (stringp label)
                            (cl-every #'stringp more)
                            (cl-list* (min max (+ base pos)) kind label more)))))
                  (plist-get result :hints)))))

;;;; State of each buffer's checks

(defvar-local sly-flymake--in-flight nil
  "Id of the check of this buffer running in the Lisp, or nil.")
(defvar-local sly-flymake--report-fn nil
  "Flymake report function of the check in flight.")
(defvar-local sly-flymake--pending nil
  "Report function of a check asked for while another was running.")
(defvar-local sly-flymake--watchdog nil
  "Timer that gives up on the check in flight after `sly-flymake-timeout'.")
(defvar-local sly-flymake--state nil
  "How the last check went: nil (fine), `disconnected' or `failed'.")
(defvar-local sly-flymake--last-error nil
  "Why the last failed check failed, as a string.")

(defun sly-flymake--finish ()
  "Forget the check in flight in this buffer.  Returns its report function."
  (prog1 sly-flymake--report-fn
    (when (timerp sly-flymake--watchdog) (cancel-timer sly-flymake--watchdog))
    (setq sly-flymake--watchdog nil
          sly-flymake--in-flight nil
          sly-flymake--report-fn nil)))

(defun sly-flymake--set-state (state &optional message)
  (unless (and (eq state sly-flymake--state) (equal message sly-flymake--last-error))
    (setq sly-flymake--state state
          sly-flymake--last-error message)
    (force-mode-line-update)))

(defun sly-flymake--failure-diagnostic (message &optional pos)
  "An error diagnostic for MESSAGE on the line at POS (default: the first line)."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (or pos (point-min)))
      (skip-chars-forward " \t\n")
      (let ((beg (if (eobp) (line-beginning-position) (point))))
        (flymake-make-diagnostic (current-buffer) beg
                                 (min (point-max) (max (1+ beg) (line-end-position)))
                                 :error (concat "sly-flymake: " message))))))

(defun sly-flymake--report-failure (report-fn message &optional pos)
  "Tell Flymake, the log and the mode line that a check failed with MESSAGE.
REPORT-FN is the check's report function, and POS where to put the error."
  (sly-flymake--set-state 'failed message)
  (flymake-log :error "%s" message)
  (when report-fn
    (funcall report-fn (list (sly-flymake--failure-diagnostic message pos)))))

;;;; Backend

(defun sly-flymake-backend (report-fn &rest _args)
  "Flymake backend that asks the connected Lisp to compile the buffer.
Diagnostics are passed to REPORT-FN."
  (cond ((not (sly-flymake--backend))
         ;; Say so in the mode line and log, or this looks like a clean buffer.
         (sly-flymake--set-state 'disconnected)
         (flymake-log :debug "Not connected to a Lisp, nothing checked")
         (funcall report-fn nil))
        ;; One check at a time per buffer; the newest request waits its turn.
        (sly-flymake--in-flight (setq sly-flymake--pending report-fn))
        (t (sly-flymake--send report-fn))))

(defun sly-flymake--send (report-fn)
  (let* ((buffer (current-buffer))
         (repl (sly-flymake--repl-p))
         ;; A marker, so output printed above the prompt while the check runs
         ;; doesn't shift the results.
         (base (if repl
                   ;; Insertion type t: output inserted right at the prompt's end
                   ;; pushes the marker along with the input.
                   (let ((pos (sly-flymake--repl-input-start))) (and pos (copy-marker pos t)))
                 1))
         (id (cl-incf sly-flymake--request))
         (text (save-restriction (widen)
                                 (if base (buffer-substring-no-properties base (point-max)) "")))
         (clear (prog1 sly-flymake--clear-cache (setq sly-flymake--clear-cache nil)))
         (sent (float-time)))
    (if (string-blank-p text)
        ;; Nothing typed at the prompt (or output just arrived): clear old marks.
        (progn (sly-flymake--set-state nil) (funcall report-fn nil))
      (setq sly-flymake--in-flight id
            sly-flymake--report-fn report-fn)
      (when sly-flymake-timeout
        (setq sly-flymake--watchdog
              (run-at-time sly-flymake-timeout nil #'sly-flymake--timeout buffer id)))
      (flymake-log :debug "Check %d sent (%d chars)" id (length text))
      (sly-flymake--eval-async
       `(cl:progn ,(sly-flymake--set-notes-form)
                  ,(sly-flymake--form text (if repl (sly-flymake--repl-package) (sly-flymake--initial-package))
                                      clear repl))
       (lambda (result) (sly-flymake--receive buffer id result base sent))))))

(defun sly-flymake--receive (buffer id result base sent)
  "Handle RESULT of check ID of BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      ;; Not the check in flight: it timed out or the connection closed,
      ;; and that has been reported already.
      (if (not (eql id sly-flymake--in-flight))
          (flymake-log :debug "Ignoring late reply to check %d" id)
        (let ((report-fn (sly-flymake--finish))
              (next (prog1 sly-flymake--pending (setq sly-flymake--pending nil)))
              (base (if (markerp base) (marker-position base) base)))
          (if next
              (sly-flymake--send next)  ; newer text is waiting
            (condition-case err
                (cond ((plist-get result :failed)
                       (sly-flymake--report-failure report-fn (plist-get result :failed) base))
                      (t
                       (setq sly-flymake-last-stats
                             (append (plist-get result :stats)
                                     (list :emacs-ms (round (* 1000 (- (float-time) sent))))))
                       (sly-flymake--set-state nil)
                       (flymake-log :debug "Check %d done %S" id sly-flymake-last-stats)
                       (funcall report-fn (sly-flymake--make-diagnostics buffer result base))
                       (when (and sly-flymake-hints-function (plist-member result :hints))
                         (funcall sly-flymake-hints-function buffer
                                  (sly-flymake--absolute-hints result base)))))
              ;; `sly-eval-async' would swallow this and Flymake would wait forever.
              (error
               (sly-flymake--report-failure
                report-fn (format "Bad reply from the Lisp (%s): %S"
                                  (error-message-string err) result)
                base)))))))))

(defun sly-flymake--timeout (buffer id)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eql id sly-flymake--in-flight)
        (let ((report-fn (sly-flymake--finish))
              (next (prog1 sly-flymake--pending (setq sly-flymake--pending nil))))
          (if next
              (sly-flymake--send next)
            (sly-flymake--report-failure
             report-fn
             (format "No reply from the Lisp after %ss: is it busy, or waiting in the debugger?"
                     sly-flymake-timeout))))))))

(defun sly-flymake--connection-closed (&rest _)
  "The connection went away: give up on checks in flight."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-flymake-mode)
        (setq sly-flymake--pending nil)
        (let ((report-fn (and sly-flymake--in-flight (sly-flymake--finish))))
          (if report-fn
              (sly-flymake--report-failure report-fn "The connection to the Lisp closed during the check")
            (sly-flymake--set-state 'disconnected)))))))

;;;; Holes

(defun sly-flymake--hole-at-point ()
  (cl-find-if (lambda (d) (eq (flymake-diagnostic-type d) 'sly-flymake-hole))
              (append (flymake-diagnostics (point))
                      (flymake-diagnostics (max (point-min) (1- (point)))))))

(defun sly-flymake-fill-hole ()
  "Replace the typed hole at point with one of its candidates."
  (interactive)
  (let ((d (sly-flymake--hole-at-point)))
    (unless d (user-error "No typed hole at point"))
    (let* ((data (flymake-diagnostic-data d))
           (choice (completing-read
                    (format "Fill hole (needs %s): " (plist-get data :needed))
                    (plist-get data :candidates))))
      (save-excursion
        (goto-char (flymake-diagnostic-beg d))
        (delete-region (flymake-diagnostic-beg d) (flymake-diagnostic-end d))
        ;; "(f ...)" becomes "(f _)" so the arguments are new holes.
        (insert (replace-regexp-in-string " \\.\\.\\.)\\'" " _)" choice))))))

(defun sly-flymake-next-hole ()
  "Move to the next typed hole."
  (interactive)
  (let ((pos (cl-loop for d in (flymake-diagnostics)
                      when (and (eq (flymake-diagnostic-type d) 'sly-flymake-hole)
                                (> (flymake-diagnostic-beg d) (point)))
                      minimize (flymake-diagnostic-beg d))))
    (if (and pos (> pos 0)) (goto-char pos) (user-error "No more holes"))))

;;;; Status

(declare-function sly-connection-name "sly")

(defun sly-flymake--status-lines ()
  (let ((conn (sly-flymake--backend)))
    (list
     (format "Buffer:                %s" (buffer-name))
     (format "sly-flymake-mode:      %s" (bound-and-true-p sly-flymake-mode))
     (format "flymake-mode:          %s" (bound-and-true-p flymake-mode))
     (format "Trusted content:       %s"
             (if (sly-flymake--untrusted-p)
                 "NO: Flymake disables every backend here; add the directory to `trusted-content'"
               "yes"))
     (format "Backend in hook:       %s"
             (and (memq #'sly-flymake-backend flymake-diagnostic-functions) t))
     (format "Backend disabled:      %s%s"
             (and (bound-and-true-p flymake-mode)
                  (memq #'sly-flymake-backend (flymake-disabled-backends)) t)
             (if (and (bound-and-true-p flymake-mode)
                      (memq #'sly-flymake-backend (flymake-disabled-backends)))
                 "  (it panicked; M-x flymake-mode twice to re-enable)" ""))
     (format "Connection:            %s"
             (pcase conn
               ('sly (format "SLY, %s" (sly-connection-name)))
               ('slime "SLIME")
               (_ "none: M-x sly to connect")))
     (format "Package sent:          %s"
             (if (sly-flymake--repl-p) (sly-flymake--repl-package) (sly-flymake--initial-package)))
     (format "Check in flight:       %s%s"
             (or sly-flymake--in-flight "no")
             (if sly-flymake--pending ", another waiting" ""))
     (format "Last outcome:          %s"
             (pcase sly-flymake--state
               ('nil "ok") ('disconnected "not connected")
               ('failed (format "failed: %s" sly-flymake--last-error))))
     (format "Last stats:            %S" sly-flymake-last-stats)
     (format "Lisp side file:        %s%s" sly-flymake-lisp-file
             (if (file-readable-p sly-flymake-lisp-file) "" "  (NOT READABLE)"))
     (format "Type checker:          %s%s" (or sly-flymake-types-file "off")
             (if sly-flymake-types-file (format " (%s)" (or sly-flymake-type-strictness "certain errors only")) ""))
     (format "Fasl directory:        %s" sly-flymake-fasl-directory)
     (format "Timeout:               %s" sly-flymake-timeout))))

;;;###autoload
(defun sly-flymake-status ()
  "Show why Flymake is or isn't showing anything in this buffer.
Asks the Lisp too: implementation, and whether the Lisp side is loaded."
  (interactive)
  (let* ((src (current-buffer))
         (out (get-buffer-create "*sly-flymake-status*"))
         (lines (sly-flymake--status-lines)))
    (with-current-buffer out
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (mapconcat #'identity lines "\n") "\n"
                "Image:                 " (if (with-current-buffer src (sly-flymake--backend))
                                               "asking..." "-")
                "\n\nMore detail: M-x flymake-switch-to-log-buffer"
                " (set `warning-minimum-log-level' to :debug to see every check)\n"))
      (special-mode))
    (display-buffer out)
    (with-current-buffer src
      (when (sly-flymake--backend)
        (sly-flymake--eval-async
         '(cl:list :impl (cl:lisp-implementation-type)
                   :version (cl:lisp-implementation-version)
                   :sbcl (cl:and (cl:member :sbcl cl:*features*) cl:t)
                   :lisp-side-loaded (cl:and (cl:find-package "SLYNK-FLYMAKE") cl:t)
                   :type-checker-loaded (cl:and (cl:find-package "SLYNK-TYPES") cl:t))
         (lambda (info)
           (when (buffer-live-p out)
             (with-current-buffer out
               (let ((inhibit-read-only t))
                 (goto-char (point-min))
                 (when (search-forward "asking..." nil t)
                   (replace-match (format "%S" info) t t)))))))))))

;;;; Mode

(defun sly-flymake--after-compile (&rest _)
  "The image changed, so cached results may be stale."
  (setq sly-flymake--clear-cache t))

(defun sly-flymake--restart-all (&rest _)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-flymake-mode)
        ;; A new connection: whatever was in flight won't answer.
        (sly-flymake--finish)
        (setq sly-flymake--pending nil)
        (sly-flymake--set-state nil)
        (flymake-start)))))

(defun sly-flymake--untrusted-p ()
  "Non-nil when Flymake won't run backends here because of `trusted-content'.
Flymake disables the backend before calling it, so nothing else would say so."
  (and (fboundp 'trusted-content-p) (not (trusted-content-p))))

(defun sly-flymake--lighter ()
  (pcase (if (sly-flymake--untrusted-p) 'untrusted sly-flymake--state)
    ('untrusted
     (propertize " SlyFly[untrusted]" 'face 'warning
                 'help-echo "Flymake runs no backends in this file: add its directory to `trusted-content'"))
    ('disconnected
     (propertize " SlyFly[off]" 'help-echo "Not connected to a Lisp: nothing is checked"))
    ('failed
     (propertize " SlyFly[!]" 'face 'error
                 'help-echo (concat "Last check failed: " sly-flymake--last-error
                                    "\nM-x sly-flymake-status for more")))
    (_ " SlyFly")))

(defvar sly-flymake-mode-map
  (let ((m (make-sparse-keymap)))
    m))

(defun sly-flymake--mode-in-use-p ()
  "Non-nil if `sly-flymake-mode' is on in any buffer."
  (cl-some (lambda (b) (buffer-local-value 'sly-flymake-mode b)) (buffer-list)))

(defun sly-flymake--remove-global-hooks ()
  "Remove the global hooks `sly-flymake-mode' adds."
  (remove-hook 'sly-compilation-finished-hook #'sly-flymake--after-compile)
  (remove-hook 'slime-compilation-finished-hook #'sly-flymake--after-compile)
  (remove-hook 'sly-connected-hook #'sly-flymake--restart-all)
  (remove-hook 'slime-connected-hook #'sly-flymake--restart-all)
  (remove-hook 'sly-net-process-close-hooks #'sly-flymake--connection-closed)
  (remove-hook 'slime-net-process-close-hooks #'sly-flymake--connection-closed))

;;;###autoload
(define-minor-mode sly-flymake-mode
  "Show SBCL's warnings and typed holes as you type, through Flymake.
If nothing shows up, \\[sly-flymake-status] says why."
  :lighter (:eval (sly-flymake--lighter))
  (if sly-flymake-mode
      (progn
        (add-hook 'flymake-diagnostic-functions #'sly-flymake-backend nil t)
        (add-hook 'sly-compilation-finished-hook #'sly-flymake--after-compile)
        (add-hook 'slime-compilation-finished-hook #'sly-flymake--after-compile)
        (add-hook 'sly-connected-hook #'sly-flymake--restart-all)
        (add-hook 'slime-connected-hook #'sly-flymake--restart-all)
        (add-hook 'sly-net-process-close-hooks #'sly-flymake--connection-closed)
        (add-hook 'slime-net-process-close-hooks #'sly-flymake--connection-closed)
        (when (sly-flymake--untrusted-p)
          (message "sly-flymake: %s is not in `trusted-content', so Flymake won't check it"
                   (buffer-name)))
        ;; Flymake may be on already (from `prog-mode-hook'); then turning it
        ;; on does nothing, and the new backend wouldn't run until an edit.
        (if flymake-mode (flymake-start t) (flymake-mode 1)))
    (remove-hook 'flymake-diagnostic-functions #'sly-flymake-backend t)
    (sly-flymake--finish)
    (setq sly-flymake--pending nil)
    (unless (sly-flymake--mode-in-use-p)
      (sly-flymake--remove-global-hooks))))

(provide 'sly-flymake)
;;; sly-flymake.el ends here
