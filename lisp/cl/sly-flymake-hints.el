;;; sly-flymake-hints.el --- Inlay type hints from sly-flymake's type checker  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Prototype.  Shows what slynk-types inferred, using the reply of the same
;; check that sly-flymake already makes, so it costs no extra round trip.
;; M-x sly-flymake-inlay-hints-mode in a buffer that has `sly-flymake-mode'.
;;
;; `sly-flymake-inlay-hints-style' picks one of the designs below.  Each
;; sign means one thing: → for what a form returns, ∈ for the type of a
;; variable (a CL type is a set of objects, which is what TYPEP tests).
;; No colons, since `name:' reads as a package prefix or a keyword.
;; Taken from:
;;
;;   (defun total-width (points)
;;     (let ((sum 0)
;;           (name (label (first points))))
;;       (+ sum (label (car points)) (length name))))
;;
;; `signatures' (the default): the result type after the lambda list.
;;
;;   (defun label (p) → simple-string
;;
;; or, with `sly-flymake-hints-placement' set to `above', on a line of its
;; own, so the DEFUN's line stays as written.  There is room for the argument
;; types there, T for an unknown one:
;;
;;   (t) → simple-string
;;   (defun label (p)
;;
;; `bindings': that, and the type of each LET variable.
;;
;;   (let ((sum 0)
;;         (name ∈ simple-string (label (first points))))
;;
;; `full': that, and what a test proves about a variable.
;;
;;   (if (stringp x) ⇒ x ∈ string
;;
;; `lens': above each DEFUN that has no DECLAIM FTYPE, the one you would
;; write, as a comment, with T for an argument of unknown type.  Nothing is
;; added inside the code.
;;
;;   ;; (declaim (ftype (function (t) simple-string) label))
;;   (defun label (p)
;;
;; The first three also say which conditions a function can let out, as far
;; as is known, unless `sly-flymake-signals' is nil:
;;
;;   (defun load-config (path) → list · signals file-error +2
;;
;; +2: and two more, which `sly-flymake-signals-at-point' names.  With
;; `above' that is a line over the types, which stay next to the DEFUN:
;;
;;   signals file-error +2
;;   (string) → list
;;   (defun load-config (path)
;;
;; `eldoc': nothing in the buffer; the echo area shows the type of the form
;; around point.
;;
;; With any style, `sly-flymake-hints-eldoc' adds that echo-area type, and
;; `sly-flymake-type-at-point' says it on demand.  Hints that would say only
;; `number' or `t' are left out (`sly-flymake-hints-hidden-types').  Where
;; → and ∈ can't be shown, the hints fall back to -> and <type>
;; (`sly-flymake-hints-ascii').  Parameter names at calls are not shown:
;; SLY's arglist in the echo area already has them.
;;
;; Nothing is bound.  A command worth a key, with a suggestion next to
;; sly-sync-marks' C-c C-d C-s (SLY's C-c C-t is the trace dialog):
;;   `sly-flymake-type-at-point'   type of the form around point   (C-c C-d C-t)
;; for example:
;;   (with-eval-after-load 'sly-flymake-hints
;;     (keymap-set sly-flymake-inlay-hints-mode-map "C-c C-d C-t" #'sly-flymake-type-at-point))

;;; Code:

(require 'cl-lib)
(require 'eldoc)
(eval-and-compile
  (unless (require 'sly-flymake nil t)
    (load (expand-file-name "sly-flymake"
                            (file-name-directory (or load-file-name
                                                     (bound-and-true-p byte-compile-current-file)
                                                     default-directory))))))

(defgroup sly-flymake-hints nil
  "Inlay type hints from sly-flymake's type checker."
  :group 'sly-flymake)

(defface sly-flymake-hint
  '((t :inherit shadow :slant italic :height 0.8))
  "Face for inlay type hints: dim, so they don't read as code.")

(defun sly-flymake-hints--set-and-redraw (symbol value)
  (set-default symbol value)
  (when (fboundp 'sly-flymake-hints--redraw-all)
    (sly-flymake-hints--redraw-all)))

(defcustom sly-flymake-inlay-hints-style 'signatures
  "Which inlay hints to show.
`signatures'  the result type after each DEFUN's lambda list
`bindings'    that, and the type of each LET variable
`full'        that, and what each test proves about a variable
`lens'        above each DEFUN without one, the DECLAIM FTYPE you'd write
`eldoc'       nothing inline: the type of the form at point in the echo area"
  :type '(choice (const signatures) (const bindings) (const full) (const lens) (const eldoc))
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defcustom sly-flymake-hints-placement 'end-of-line
  "Where a DEFUN's result type goes, in every style that shows it.
`end-of-line'  after the lambda list:  (defun label (p) → simple-string
`above'        on a dim line of its own above the DEFUN, after the types
               of its arguments, so the DEFUN's line keeps only the code
               (and any sync mark):
                 (t) → simple-string
                 (defun label (p)
               A DEFUN with a DECLAIM FTYPE gets no such line, since the
               DECLAIM already says it.
Hints inside the body (LET variables, tests) stay where they are."
  :type '(choice (const :tag "After the lambda list" end-of-line)
                 (const :tag "On a line above the DEFUN" above))
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defcustom sly-flymake-hints-hidden-types '("number" "t" "dynamic")
  "Types too vague to be worth a hint."
  :type '(repeat string)
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defcustom sly-flymake-hints-ascii 'auto
  "Use -> and <type> instead of → and ∈.
`auto' does so when the frame can't show ∈."
  :type '(choice (const :tag "When ∈ can't be shown" auto)
                 (const :tag "Always" t) (const :tag "Never" nil))
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defcustom sly-flymake-hints-eldoc t
  "Show the type of the form at point in the echo area, with any style."
  :type 'boolean)

(defcustom sly-flymake-hints-explain-unknown t
  "Say why a type is unknown, and what to declare so it is known.
With this on, the echo area also shows the type at point when it is
unknown, as \"type unknown: x has no declared type: add (declare …)\"."
  :type 'boolean)

(defcustom sly-flymake-hints-max-length 40
  "Longer types are cut to this many characters, with an ellipsis."
  :type 'integer
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defvar sly-flymake-hints--priority 10
  "Overlay priority of the hints.  Decides the order when sly-sync-marks
puts its label at the same spot.")

(defvar-local sly-flymake-hints--last nil
  "Hints from the last check, in buffer positions.")
(defvar-local sly-flymake-hints--tick nil
  "`buffer-chars-modified-tick' when `sly-flymake-hints--last' arrived.")
(defvar-local sly-flymake-hints--overlays nil)

(defun sly-flymake-hints--current-p ()
  "Do the positions in `sly-flymake-hints--last' still fit the buffer?"
  (eql sly-flymake-hints--tick (buffer-chars-modified-tick)))

;;;; Drawing

(defun sly-flymake-hints--kinds ()
  (pcase sly-flymake-inlay-hints-style
    ('signatures `(:return :types ,@(and sly-flymake-signals '(:signals))))
    ('bindings `(:return :types :bind ,@(and sly-flymake-signals '(:signals))))
    ('full `(:return :types :bind :narrow ,@(and sly-flymake-signals '(:signals))))
    ('lens '(:signature))
    (_ nil)))

(defun sly-flymake-hints--short (label)
  (truncate-string-to-width label sly-flymake-hints-max-length nil nil "…"))

(defun sly-flymake-hints--ascii-p ()
  (pcase sly-flymake-hints-ascii
    ('auto (not (and (char-displayable-p ?∈) (char-displayable-p ?→))))
    (v v)))

(defun sly-flymake-hints--text (kind label &optional var)
  "The string shown for a hint of KIND with LABEL.
VAR is the variable for :narrow; for :signals, non-nil after a result type."
  ;; :signals is short already, and its end says how many more there are.
  (let ((l (if (memq kind '(:signature :signals :types)) label (sly-flymake-hints--short label)))
        (ascii (sly-flymake-hints--ascii-p)))
    (pcase kind
      (:return (concat (if ascii " -> " " → ") l))
      (:bind (if ascii (concat " <" l ">") (concat " ∈ " l)))
      (:narrow (if ascii (format " => %s <%s>" var l) (format " ⇒ %s ∈ %s" var l)))
      (:signals (concat (if var " · signals " " signals ") l))
      (:types l)
      (:signature (concat ";; " l)))))

(defun sly-flymake-hints--types-line (arguments result)
  "The line above a DEFUN for ARGUMENTS, a list as a string, and RESULT."
  (concat (truncate-string-to-width arguments (* 2 sly-flymake-hints-max-length) nil nil "…")
          (sly-flymake-hints--text :return result)))

(defun sly-flymake-hints--says-nothing-p (arguments result)
  "Is RESULT vague and every type in the string ARGUMENTS unknown?"
  (and (sly-flymake-hints--vague-p result)
       (cl-every (lambda (word) (or (equal word "t") (string-match-p "\\`[&:]" word)))
                 (split-string arguments "[ ()]+" t))))

(defun sly-flymake-hints--arranged ()
  "The hints to draw, from `sly-flymake-hints--last', in drawing order.
Above a DEFUN, one of kind :types stands for its result and arguments."
  (let ((hints sly-flymake-hints--last))
    (when (and (eq sly-flymake-hints-placement 'above)
               ;; Without a signature to stand for them, keep the results.
               (cl-some (lambda (h) (and (eq (plist-get h :kind) :signature) (plist-get h :result)))
                        hints))
      (setq hints (cl-loop for h in hints
                           for kind = (plist-get h :kind)
                           for arguments = (plist-get h :arguments)
                           for result = (plist-get h :result)
                           unless (eq kind :return) collect h
                           when (and (eq kind :signature) arguments result
                                     (not (sly-flymake-hints--says-nothing-p arguments result)))
                           collect (list :kind :types :at (plist-get h :at)
                                         :label (sly-flymake-hints--types-line arguments result)))))
    ;; :signals last, when it is known which result types are shown.
    (let ((signals-p (lambda (h) (eq (plist-get h :kind) :signals))))
      (append (cl-remove-if signals-p hints) (cl-remove-if-not signals-p hints)))))

(defun sly-flymake-hints--vague-p (label)
  (member label sly-flymake-hints-hidden-types))

(defun sly-flymake-hints--clear ()
  "Delete every type hint in the buffer.
Found by property, not from `sly-flymake-hints--overlays': a major mode
change (as in `revert-buffer') resets that list but keeps the overlays."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'sly-hint-kind 'type))
  (setq sly-flymake-hints--overlays nil))

(defun sly-flymake-hints--before-change (beg end)
  "Delete the hints whose text, between BEG and END, is about to go.
An inline hint belongs to the character before it, a line above to the
one after it."
  (when (< beg end)
    (dolist (ov (overlays-in beg (min (1+ end) (point-max))))
      (when (eq (overlay-get ov 'sly-hint-kind) 'type)
        (let ((pos (overlay-start ov)))
          (when (if (overlay-get ov 'before-string)
                    (and (<= beg pos) (< pos end))
                  (and (< beg pos) (<= pos end)))
            (delete-overlay ov)
            (setq sly-flymake-hints--overlays (delq ov sly-flymake-hints--overlays))))))))

(defun sly-flymake-hints--above-p (kind)
  "Does a hint of KIND go on a line of its own above its line?"
  (or (memq kind '(:signature :types))
      (and (memq kind '(:return :signals)) (eq sly-flymake-hints-placement 'above))))

(defun sly-flymake-hints--make (pos kind label &optional var)
  (let* ((above (sly-flymake-hints--above-p kind))
         (text (propertize (if above
                               (string-trim-left (sly-flymake-hints--text kind label var))
                             (sly-flymake-hints--text kind label var))
                           'face 'sly-flymake-hint
                           'cursor 0))
         ov)
    (if above
        ;; A line of its own above the DEFUN's first line, at its indentation.
        (save-excursion
          ;; These come after the lambda list, which may span lines.
          (goto-char (or (and (memq kind '(:return :signals)) (nth 1 (syntax-ppss pos)))
                         pos))
          (back-to-indentation)
          (let ((col (current-column)) (bol (line-beginning-position)))
            (setq ov (make-overlay bol bol))
            (overlay-put ov 'before-string (concat (make-string col ?\s) text "\n"))))
      ;; Zero width, so the hint never hides or moves the text around it.
      (setq ov (make-overlay pos pos))
      (overlay-put ov 'after-string text))
    ;; At the same spot, the higher priority's after-string comes first and
    ;; its before-string last.  So the conditions follow the result type on
    ;; the DEFUN's line, and go over the types above it: those read like the
    ;; lambda list, and belong next to it.
    (overlay-put ov 'priority (if (eq kind :signals) (1- sly-flymake-hints--priority)
                                sly-flymake-hints--priority))
    (overlay-put ov 'sly-hint-kind 'type)
    (overlay-put ov 'sly-flymake-hint kind)
    (push ov sly-flymake-hints--overlays)
    ov))

(defun sly-flymake-hints--draw ()
  (sly-flymake-hints--clear)
  (when (bound-and-true-p sly-flymake-inlay-hints-mode)
    (let ((kinds (sly-flymake-hints--kinds))
          (seen (make-hash-table :test 'equal)))
      (save-restriction
        (widen)
        (dolist (h (sly-flymake-hints--arranged))
          (let ((kind (plist-get h :kind)) (pos (plist-get h :at)) (label (plist-get h :label)))
            (when (and (memq kind kinds)
                       (<= (point-min) pos (point-max))
                       (not (and (memq kind '(:bind :return :narrow))
                                 (sly-flymake-hints--vague-p label)))
                       ;; Above the DEFUN, a declared result would sit right
                       ;; under the DECLAIM that already says it.
                       (not (and (eq kind :return) (plist-get h :declared)
                                 (eq sly-flymake-hints-placement 'above)))
                       ;; One hint per kind and place.
                       (not (gethash (list pos kind) seen)))
              (puthash (list pos kind) t seen)
              (sly-flymake-hints--make
               pos kind label
               (pcase kind
                 (:narrow (plist-get h :var))
                 ;; On a line of its own, it follows nothing.
                 (:signals (and (not (sly-flymake-hints--above-p kind))
                                (gethash (list pos :return) seen))))))))))))

(defun sly-flymake-hints--receive (buffer hints)
  "Value of `sly-flymake-hints-function': HINTS arrived for BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq sly-flymake-hints--last hints
            sly-flymake-hints--tick (buffer-chars-modified-tick))
      (sly-flymake-hints--draw))))

(defun sly-flymake-hints--redraw-all ()
  "Show every buffer's hints again, after a display option changed."
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-flymake-inlay-hints-mode)
        (cond ((sly-flymake-hints--current-p) (sly-flymake-hints--draw))
              ;; Edited since: the positions are off, so ask for new ones.
              ((bound-and-true-p flymake-mode) (flymake-start t)))))))

;;;; Type at point

(defun sly-flymake-hints--type-at (pos)
  "The :type hint of the smallest checked form around POS.
Nil after an edit, until the next check says where the forms are now."
  (let (best size)
    (dolist (h (and (sly-flymake-hints--current-p) sly-flymake-hints--last) best)
      (when (eq (plist-get h :kind) :type)
        (let ((start (plist-get h :start)) (end (plist-get h :end)))
          (when (and (<= start pos) (< pos end)
                     (or (null best) (< (- end start) size)))
            (setq best h size (- end start))))))))

(defun sly-flymake-hints--unknown-text (reason)
  (if (and reason sly-flymake-hints-explain-unknown)
      (concat "type unknown: " reason)
    "type unknown"))

(defun sly-flymake-hints--describe (hint)
  "The echo area's text for HINT, of kind :type."
  (let ((start (plist-get hint :start)) (end (plist-get hint :end))
        (label (plist-get hint :label)))
    (let ((head (save-excursion
                  (save-restriction
                    (widen)            ; the form may start outside a narrowing
                    (goto-char start)
                    (buffer-substring-no-properties
                     start (min end (line-end-position) (+ start 40)))))))
      (format "%s%s %s %s"
              (propertize head 'face 'font-lock-function-name-face)
              (if (< (+ start (length head)) end) "…" "")
              (if (sly-flymake-hints--ascii-p) "->" "→")
              (if (equal label "dynamic") (sly-flymake-hints--unknown-text (plist-get hint :reason)) label)))))

(defun sly-flymake-hints--eldoc (&rest _)
  "Eldoc function: the inferred type of the form around point."
  (when (and sly-flymake-hints-eldoc sly-flymake-hints--last)
    (let ((e (sly-flymake-hints--type-at (point))))
      (when (and e (or (not (sly-flymake-hints--vague-p (plist-get e :label)))
                       ;; Unknown, and we can say what would make it known.
                       (and sly-flymake-hints-explain-unknown (plist-get e :reason)
                            (equal (plist-get e :label) "dynamic"))))
        (sly-flymake-hints--describe e)))))

(defun sly-flymake-type-at-point ()
  "Say the inferred type of the form around point."
  (interactive)
  (let ((e (sly-flymake-hints--type-at (point))))
    (if e (message "%s" (sly-flymake-hints--describe e))
      (message (if (or (null sly-flymake-hints--last) (sly-flymake-hints--current-p))
                   "No type here (is the buffer checked?  Only code inside a definition has one.)"
                 "Edited since the last check; try again after the next one")))))

;;;; For tests and screenshots: the buffer's text with the hints in it

(defun sly-flymake-hints--render-text (&optional start end)
  "The text between START and END as displayed, hints included."
  (let* ((start (or start (point-min))) (end (or end (point-max)))
         (inserts (cl-loop for ov in sly-flymake-hints--overlays
                           when (<= start (overlay-start ov) end)
                           for before = (overlay-get ov 'before-string)
                           for priority = (overlay-get ov 'priority)
                           collect (list (overlay-start ov) (or before (overlay-get ov 'after-string))
                                         ;; Emacs's order at one spot: before-strings by
                                         ;; rising priority, then after-strings by falling.
                                         (if before priority (- 1000 priority))))))
    ;; From the end, so that positions stay right.
    (setq inserts (sort inserts (lambda (a b) (or (> (car a) (car b))
                                                  (and (= (car a) (car b)) (> (nth 2 a) (nth 2 b)))))))
    (let ((text (buffer-substring-no-properties start end)))
      (dolist (i inserts text)
        (let ((p (- (car i) start)))
          (setq text (concat (substring text 0 p) (substring-no-properties (nth 1 i)) (substring text p))))))))

;;;; Mode

(defvar sly-flymake-inlay-hints-mode-map (make-sparse-keymap)
  "Keymap for `sly-flymake-inlay-hints-mode'.  Empty: bind what you want.")

;;;###autoload
(define-minor-mode sly-flymake-inlay-hints-mode
  "Show the types slynk-types infers, as inlay hints and in the echo area.
Needs `sly-flymake-mode'; the hints come with each of its checks.
`sly-flymake-inlay-hints-style' says which hints."
  :lighter nil
  (if sly-flymake-inlay-hints-mode
      (progn
        (setq sly-flymake-hints-function #'sly-flymake-hints--receive)
        (add-hook 'change-major-mode-hook #'sly-flymake-hints--clear nil t)
        (add-hook 'before-change-functions #'sly-flymake-hints--before-change nil t)
        (add-hook 'eldoc-documentation-functions #'sly-flymake-hints--eldoc
                  (if (eq sly-flymake-inlay-hints-style 'eldoc) -50 50) t)
        (when (bound-and-true-p flymake-mode) (flymake-start t)))
    (setq sly-flymake-hints-function nil
          sly-flymake-hints--last nil)
    (remove-hook 'eldoc-documentation-functions #'sly-flymake-hints--eldoc t)
    (remove-hook 'change-major-mode-hook #'sly-flymake-hints--clear t)
    (remove-hook 'before-change-functions #'sly-flymake-hints--before-change t)
    (sly-flymake-hints--clear)))

(provide 'sly-flymake-hints)
;;; sly-flymake-hints.el ends here
