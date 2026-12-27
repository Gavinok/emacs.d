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
;; `sly-flymake-inlay-hints-style' picks one of the designs below.
;; Taken from:
;;
;;   (defun total-width (points)
;;     (let ((sum 0)
;;           (name (label (first points))))
;;       (+ sum (label (car points)) (length name))))
;;
;; `signatures' (the default): the result type after the lambda list.
;;
;;   (defun total-width (points) → number
;;
;; `bindings': that, and the type of each LET variable.
;;
;;   (defun total-width (points) → number
;;     (let ((sum: integer 0)
;;           (name: simple-string (label (first points))))
;;
;; `full': that, plus parameter names at calls to your own functions and
;; what a test proves, as rust-analyzer does.
;;
;;   (let ((name: simple-string (label p: (first points))))
;;   (if (stringp x) ⇒ x: string
;;
;; `lens': one line above each DEFUN with its whole signature, ? for an
;; argument of unknown type.  Nothing is added inside the code.
;;
;;   ;; (?) → number
;;   (defun total-width (points)
;;
;; `eldoc': nothing in the buffer; the echo area shows the type of the form
;; around point.
;;
;; With any style, `sly-flymake-hints-eldoc' adds that echo-area type, and
;; `sly-flymake-type-at-point' says it on demand.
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
  '((t :inherit shadow :height 0.8))
  "Face for inlay type hints.")

(defun sly-flymake-hints--set-and-redraw (symbol value)
  (set-default symbol value)
  (when (fboundp 'sly-flymake-hints--redraw-all)
    (sly-flymake-hints--redraw-all)))

(defcustom sly-flymake-inlay-hints-style 'signatures
  "Which inlay hints to show.
`signatures'  the result type after each DEFUN's lambda list
`bindings'    that, and the type of each LET variable
`full'        that, parameter names at calls to your own functions,
              and what each test proves about a variable
`lens'        a line above each DEFUN with its whole signature
`eldoc'       nothing inline: the type of the form at point in the echo area"
  :type '(choice (const signatures) (const bindings) (const full) (const lens) (const eldoc))
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defcustom sly-flymake-hints-cl-parameters nil
  "With the `full' style, also name the parameters of standard CL functions."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'sly-flymake-hints--set-and-redraw)

(defcustom sly-flymake-hints-eldoc t
  "Show the type of the form at point in the echo area, with any style."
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
(defvar-local sly-flymake-hints--overlays nil)

;;;; Drawing

(defun sly-flymake-hints--kinds ()
  (pcase sly-flymake-inlay-hints-style
    ('signatures '(:return))
    ('bindings '(:return :bind))
    ('full (append '(:return :bind :arg :narrow)
                   (and sly-flymake-hints-cl-parameters '(:arg-cl))))
    ('lens '(:signature))
    (_ nil)))

(defun sly-flymake-hints--short (label)
  (truncate-string-to-width label sly-flymake-hints-max-length nil nil "…"))

(defun sly-flymake-hints--text (kind label)
  "The string shown for a hint of KIND with LABEL."
  (let ((l (sly-flymake-hints--short (string-replace "->" "→" label))))
    (pcase kind
      (:return (concat " → " l))
      (:bind (concat ": " l))
      ((or :arg :arg-cl) (concat l ": "))
      (:narrow (concat " ⇒ " l))
      (:signature (concat ";; " l)))))

(defun sly-flymake-hints--clear ()
  (mapc #'delete-overlay sly-flymake-hints--overlays)
  (setq sly-flymake-hints--overlays nil))

(defun sly-flymake-hints--make (pos kind label)
  (let* ((text (propertize (sly-flymake-hints--text kind label)
                           'face 'sly-flymake-hint
                           'cursor 0))
         ov)
    (if (eq kind :signature)
        ;; A line of its own above the DEFUN, at its indentation.
        (save-excursion
          (goto-char pos)
          (let ((col (current-column)) (bol (line-beginning-position)))
            (setq ov (make-overlay bol bol))
            (overlay-put ov 'before-string (concat (make-string col ?\s) text "\n"))))
      ;; Zero width, so the hint never hides or moves the text around it.
      ;; A parameter name goes before its argument; anything else trails
      ;; the token before it.
      (setq ov (make-overlay pos pos))
      (overlay-put ov (if (memq kind '(:arg :arg-cl)) 'before-string 'after-string) text))
    (overlay-put ov 'priority sly-flymake-hints--priority)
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
        (dolist (h sly-flymake-hints--last)
          (pcase h
            (`(,pos ,kind ,label)
             (when (and (memq kind kinds) (<= (point-min) pos (point-max))
                        ;; "dynamic" says nothing; leave it out.
                        (not (and (memq kind '(:bind :return :narrow))
                                  (string-match-p "\\`\\(?:[^:]*: \\)?dynamic\\'" label)))
                        ;; One hint per kind and place.
                        (not (gethash (list pos kind) seen)))
               (puthash (list pos kind) t seen)
               (sly-flymake-hints--make pos kind label)))))))))

(defun sly-flymake-hints--receive (buffer hints)
  "Value of `sly-flymake-hints-function': HINTS arrived for BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq sly-flymake-hints--last hints)
      (sly-flymake-hints--draw))))

(defun sly-flymake-hints--redraw-all ()
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p sly-flymake-inlay-hints-mode)
        (sly-flymake-hints--draw)))))

;;;; Type at point

(defun sly-flymake-hints--type-at (pos)
  "The (START END LABEL) of the smallest checked form around POS."
  (let (best)
    (dolist (h sly-flymake-hints--last best)
      (pcase h
        (`(,start ,end :type ,label)
         (when (and (<= start pos) (< pos end)
                    (or (null best) (< (- end start) (- (cadr best) (car best)))))
           (setq best (list start end label))))))))

(defun sly-flymake-hints--describe (entry)
  (pcase-let ((`(,start ,end ,label) entry))
    (let ((head (save-excursion
                  (goto-char start)
                  (buffer-substring-no-properties
                   start (min end (line-end-position) (+ start 40))))))
      (format "%s%s : %s"
              (propertize head 'face 'font-lock-function-name-face)
              (if (< (+ start (length head)) end) "…" "")
              label))))

(defun sly-flymake-hints--eldoc (&rest _)
  "Eldoc function: the inferred type of the form around point."
  (when (and sly-flymake-hints-eldoc sly-flymake-hints--last)
    (let ((e (sly-flymake-hints--type-at (point))))
      (when e (sly-flymake-hints--describe e)))))

(defun sly-flymake-type-at-point ()
  "Say the inferred type of the form around point."
  (interactive)
  (let ((e (sly-flymake-hints--type-at (point))))
    (if e (message "%s" (sly-flymake-hints--describe e))
      (message "No type here (is the buffer checked?  Only code inside a definition has one.)"))))

;;;; For tests and screenshots: the buffer's text with the hints in it

(defun sly-flymake-hints--render-text (&optional start end)
  "The text between START and END as displayed, hints included."
  (let* ((start (or start (point-min))) (end (or end (point-max)))
         (inserts (cl-loop for ov in sly-flymake-hints--overlays
                           when (<= start (overlay-start ov) end)
                           collect (cons (overlay-start ov) (or (overlay-get ov 'before-string)
                                                                (overlay-get ov 'after-string))))))
    (setq inserts (sort inserts (lambda (a b) (> (car a) (car b)))))
    (let ((text (buffer-substring-no-properties start end)))
      (dolist (i inserts text)
        (let ((p (- (car i) start)))
          (setq text (concat (substring text 0 p) (substring-no-properties (cdr i)) (substring text p))))))))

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
        (add-hook 'eldoc-documentation-functions #'sly-flymake-hints--eldoc
                  (if (eq sly-flymake-inlay-hints-style 'eldoc) -50 50) t)
        (when (bound-and-true-p flymake-mode) (flymake-start t)))
    (setq sly-flymake-hints-function nil
          sly-flymake-hints--last nil)
    (remove-hook 'eldoc-documentation-functions #'sly-flymake-hints--eldoc t)
    (sly-flymake-hints--clear)))

(provide 'sly-flymake-hints)
;;; sly-flymake-hints.el ends here
