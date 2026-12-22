;;; typed-completion.el --- type-aware completion for SLY and SLIME  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Prototype.  Lisp side: typed-completion.lisp, loaded into the image.
;;
;; SLY:   (require 'typed-completion) (typed-completion-sly-setup)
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
         `(cl:let ((cl-user::f (cl:and (cl:find-package "TYPED-COMPLETION")
                              (cl:find-symbol "SLY-FLEX-COMPLETIONS"
                                              "TYPED-COMPLETION"))))
            (cl:if cl-user::f
                   (cl:funcall cl-user::f ,pattern ',(or pkg 'cl:nil) ,text)
                   (slynk-completion:flex-completions ,pattern ',(or pkg 'cl:nil))))))
    (funcall orig pattern slyfun)))

(defun typed-completion-sly-setup ()
  "Make SLY's flex completion type-aware."
  (advice-add 'sly--completion-request-completions :around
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
                  `(cl:let ((cl-user::f (cl:and (cl:find-package "TYPED-COMPLETION")
                                       (cl:find-symbol "COMPLETIONS"
                                                       "TYPED-COMPLETION"))))
                     (cl:if cl-user::f
                            (cl:funcall cl-user::f cl:nil ',(or pkg 'cl:nil) ,text)
                            (cl:list cl:nil
                                     (cl:mapcar (cl:lambda (cl-user::s) (cl:list cl-user::s cl:nil cl:nil))
                                                (cl:first (swank:simple-completions
                                                           ,(car (last (split-string text "[ ()'`]" t)))
                                                           ',(or pkg 'cl:nil))))))))))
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
             `(typed-completion:types-at-point ,(typed-completion--text) ',(or pkg 'cl:nil)))))
    (message "%s\n%s" (car r)
             (mapconcat (lambda (e) (format "%s: %s" (car e) (cadr e)))
                        (cadr r) "   "))
    r))

(provide 'typed-completion)
;;; typed-completion.el ends here
