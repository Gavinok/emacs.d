;;; typed-completion.el --- type-aware completion for SLY and SLIME  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Prototype.  Lisp side: typed-completion.lisp, loaded into the image.
;;
;; SLY, as a contrib (also loads the Lisp side on each SBCL connection):
;;        (add-to-list 'load-path "/path/to/this/directory")
;;        (add-to-list 'sly-contribs 'typed-completion 'append)
;;     or by hand: (require 'typed-completion) (typed-completion-sly-setup),
;;        and load typed-completion.lisp into the image yourself.
;;        Wraps SLY's flex completion: same matches, same UI (including
;;        company/corfu), but ordered by type fit and with types in the
;;        annotation.  Local variables in scope are added.
;; SLIME: (require 'typed-completion) (typed-completion-slime-setup)
;;        Adds `typed-completion-slime-at-point' to
;;        `slime-completion-at-point-functions'.
;; Both:  M-x typed-completion-show-types  shows the expected type at
;;        point and the derived types of every local in scope.
;;
;; What we send: the text of the toplevel form from its start up to point.
;; If the Lisp image doesn't have TYPED-COMPLETION loaded, the request
;; falls back to the editor's normal completion function on the Lisp side.

;;; Code:

(require 'cl-lib)
(require 'sly-cl-forms)

(defgroup typed-completion nil
  "Type-aware Common Lisp completion."
  :group 'lisp)

(defvar typed-completion--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defcustom typed-completion-lisp-file
  (expand-file-name "typed-completion.lisp" typed-completion--dir)
  "Lisp side of typed completion, loaded into SBCL images on connect."
  :type 'file)

(defun typed-completion--text ()
  "The toplevel form's text from its opening paren up to point."
  (let* ((ppss (syntax-ppss))
         (start (car (nth 9 ppss))))
    (buffer-substring-no-properties (or start (save-excursion
                                                (skip-syntax-backward "w_")
                                                (point)))
                                    (point))))

(defun typed-completion--in-code-p ()
  (let ((ppss (syntax-ppss)))
    (not (or (nth 3 ppss) (nth 4 ppss)))))

;;;; SLY

(defvar sly-current-thread)
(declare-function sly-eval "sly")
(declare-function sly-current-package "sly")

(defun typed-completion--sly-request (orig pattern slyfun)
  "Around advice for `sly--completion-request-completions'.
ORIG is the advised function, called with PATTERN and SLYFUN."
  (if (and (eq slyfun 'slynk-completion:flex-completions)
           (typed-completion--in-code-p))
      (let ((sly-current-thread t)
            (pkg (sly-current-package))
            (text (typed-completion--text))
            (pattern (substring-no-properties pattern)))
        (sly-eval
         (sly-cl-forms-call
          '(lambda (pattern pkg text)
             (let ((f (and (find-package "TYPED-COMPLETION")
                           (find-symbol "SLY-FLEX-COMPLETIONS" "TYPED-COMPLETION"))))
               (if f
                   (funcall f pattern pkg text)
                   (slynk-completion:flex-completions pattern pkg))))
          pattern (or pkg 'cl:nil) text)))
    (funcall orig pattern slyfun)))

(defun typed-completion-sly-setup ()
  "Make SLY's flex completion type-aware."
  (advice-add 'sly--completion-request-completions :around
              #'typed-completion--sly-request))

(defun typed-completion-sly-teardown ()
  "Undo `typed-completion-sly-setup'."
  (advice-remove 'sly--completion-request-completions
                 #'typed-completion--sly-request))

;;;; SLIME

(defvar slime-current-thread)
(defvar slime-completion-at-point-functions)
(declare-function slime-eval "slime")
(declare-function slime-current-package "slime")
(declare-function slime-symbol-start-pos "slime")

(defun typed-completion--slime-candidates (text)
  "Ask the Lisp for ranked completions for TEXT; return propertized strings."
  (let* ((slime-current-thread t)
         (pkg (slime-current-package))
         (result (slime-eval
                  (sly-cl-forms-call
                   '(lambda (pkg text word)
                      (let ((f (and (find-package "TYPED-COMPLETION")
                                    (find-symbol "COMPLETIONS" "TYPED-COMPLETION"))))
                        (if f
                            (funcall f nil pkg text)
                            (list nil (mapcar (lambda (s) (list s nil nil))
                                              (first (swank:simple-completions word pkg)))))))
                   (or pkg 'cl:nil) text
                   (car (last (split-string text "[ ()'`]" t)))))))
    (when (car result) (message "%s" (car result)))
    (mapcar (lambda (entry)
              (propertize (nth 0 entry) 'typed-completion-annotation (nth 1 entry)))
            (cadr result))))

(defun typed-completion-slime-at-point ()
  "Completion-at-point function: type-ranked completion through SLIME."
  (when (typed-completion--in-code-p)
    (let* ((end (point))
           (beg (or (slime-symbol-start-pos) end))
           (text (typed-completion--text))
           (cands (typed-completion--slime-candidates text)))
      (list beg end
            (lambda (string pred action)
              (if (eq action 'metadata)
                  '(metadata (display-sort-function . identity)
                             (cycle-sort-function . identity))
                (complete-with-action action cands string pred)))
            :annotation-function
            (lambda (c)
              (let ((a (get-text-property 0 'typed-completion-annotation c)))
                (and a (concat "  " a))))
            :exclusive 'no))))

(defun typed-completion-slime-setup ()
  "Add type-ranked completion to SLIME's `completion-at-point' functions."
  (add-to-list 'slime-completion-at-point-functions
               #'typed-completion-slime-at-point))

;;;; Types at point (inlay-hint style, shown in the echo area)

(defun typed-completion--eval (form)
  (cond ((and (fboundp 'sly-connected-p) (sly-connected-p))
         (let ((sly-current-thread t)) (sly-eval form)))
        ((and (fboundp 'slime-connected-p) (slime-connected-p))
         (let ((slime-current-thread t)) (slime-eval form)))
        (t (user-error "Not connected to a Lisp"))))

(defun typed-completion-show-types ()
  "Show what type is expected at point and the type of each local."
  (interactive)
  (let* ((pkg (if (fboundp 'sly-current-package)
                  (sly-current-package)
                (slime-current-package)))
         (r (typed-completion--eval
             (sly-cl-forms-call
              '(lambda (text pkg)
                 (let ((f (and (find-package "TYPED-COMPLETION")
                               (find-symbol "TYPES-AT-POINT" "TYPED-COMPLETION"))))
                   (if f
                       (funcall f text pkg)
                       (list "typed-completion isn't loaded in this Lisp" nil))))
              (typed-completion--text) (or pkg 'cl:nil)))))
    (message "%s\n%s" (car r)
             (mapconcat (lambda (e) (format "%s: %s" (car e) (cadr e)))
                        (cadr r) "   "))
    r))

;;;; As a SLY contrib
;;
;; Add `typed-completion' to `sly-contribs' (with this directory on
;; `load-path'): completion becomes type-aware, and each SBCL connection
;; loads typed-completion.lisp, as a Slynk module when the Lisp can see the
;; file, else by sending its text.

(declare-function sly-eval-async "sly")
(declare-function sly-connected-p "sly")
(declare-function sly-current-connection "sly")
(declare-function sly-lisp-implementation-type "sly")

(defun typed-completion--load-lisp-side ()
  "Load typed-completion.lisp into this SLY connection's Lisp (SBCL only)."
  (when (equal (sly-lisp-implementation-type) "SBCL")
    (unless (sly-cl-forms-require (list typed-completion-lisp-file))
      (let ((form (sly-cl-forms-load-form typed-completion-lisp-file "TYPED-COMPLETION"
                                          (sly-current-connection) t)))
        (when form
          (let ((sly-current-thread t))
            (sly-eval-async (sly-cl-forms-guard form) #'ignore)))))))

(defun typed-completion--uninstall-lisp-side ()
  "Take typed-completion's wrapper off SBCL's compiler, if connected."
  (when (and (fboundp 'sly-connected-p) (sly-connected-p))
    (let ((sly-current-thread t))
      (sly-eval-async
       (sly-cl-forms-call
        '(lambda ()
           (let ((f (and (find-package "TYPED-COMPLETION")
                         (find-symbol "UNINSTALL" "TYPED-COMPLETION"))))
             (when f (funcall f)))))
       #'ignore))))

(defvar typed-completion--path)

(defun typed-completion--define-contrib ()
  ;; Through `eval' so this file compiles and loads without SLY (SLIME).
  (eval '(define-sly-contrib typed-completion
           "Type-aware completion ranked by SBCL's type inference."
           (:on-load
            (typed-completion-sly-setup)
            (sly-cl-forms-contrib-hook #'typed-completion--load-lisp-side))
           (:on-unload
            (typed-completion-sly-teardown)
            (remove-hook 'sly-connected-hook #'typed-completion--load-lisp-side)
            (typed-completion--uninstall-lisp-side)))
        t)
  (setq typed-completion--path typed-completion--dir))

(with-eval-after-load 'sly (typed-completion--define-contrib))

(provide 'typed-completion)
;;; typed-completion.el ends here
