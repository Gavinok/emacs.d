;;; purescript-flymake.el --- A purescript Flymake backend  -*- lexical-binding: t; -*-

;; Copyright (C) 2014  Gavin Jaeger-Freeborn

;; Author: Gavin Jaeger-Freeborn <gavinfreeborn@gmail.com>
;; Keywords: flymake
;; Version: 0.0.1

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary: Flymake backends building with iris (or spago),
;;; and purescript-linter for projects with a purs-lint.json.

;;; Code:
(require 'flymake)
(require 'ansi-color)
(require 'seq)
(require 'subr-x)

(defvar-local purescript--flymake-proc nil
  "The running build process for this buffer.
Used to tell whether a finished check's diagnostics are out of date.")

;;; Builds

(defun purescript--project-root (file)
  "The directory above FILE holding its Spago configuration."
  (or (locate-dominating-file file "spago.yaml")
      (locate-dominating-file file "spago.dhall")))

(defun purescript--with-node-bin (root fn)
  "Call FN with ROOT's node_modules/.bin first on the search path.
This finds a project's own iris and spago, and lets iris find the
project's spago rather than an older global one."
  (let* ((bin (expand-file-name "node_modules/.bin" root))
         (exec-path (if (file-directory-p bin) (cons bin exec-path) exec-path))
         (process-environment
          (if (file-directory-p bin)
              (cons (concat "PATH=" bin path-separator (getenv "PATH"))
                    process-environment)
            process-environment)))
    (funcall fn)))

(defun purescript--build-command ()
  "The build command and how to read its output, as (TOOL . COMMAND).
Prefers iris, then spago, from the project or the system."
  (cond ((executable-find "iris")
         (cons 'iris (list "iris" "build" "--color" "never")))
        ((executable-find "spago")
         (cons 'spago (list "spago" "build" "--json-errors")))))

(defun purescript--diag (source line col end-line end-col type msg)
  "A Flymake diagnostic in SOURCE from LINE:COL to END-LINE:END-COL."
  (with-current-buffer source
    (save-excursion
      (save-restriction
        (widen)
        (let ((beg (progn (goto-char (point-min))
                          (forward-line (1- line))
                          (forward-char (min (1- col) (- (line-end-position) (point))))
                          (point)))
              (end (when end-line
                     (goto-char (point-min))
                     (forward-line (1- end-line))
                     (forward-char (min (1- end-col) (- (line-end-position) (point))))
                     (point))))
          (if (and end (> end beg))
              (flymake-make-diagnostic source beg end type msg)
            (let ((region (flymake-diag-region source line col)))
              (flymake-make-diagnostic source (car region) (cdr region) type msg))))))))

(defun purescript--parse-iris (source root file)
  "Diagnostics for FILE in SOURCE from iris output in this buffer.
Iris prints each problem as `Error! · [Code] · path:LINE:COL'
followed by a box whose first non-empty `•' line is the message."
  (let (diags)
    (goto-char (point-min))
    (while (re-search-forward
            "^\\(Error\\|Warning\\)! · \\[\\([^]]+\\)\\] · \\(.+\\):\\([0-9]+\\):\\([0-9]+\\)$" nil t)
      (let ((type (if (string= (match-string 1) "Error") :error :warning))
            (code (match-string 2))
            (path (expand-file-name (match-string 3) root))
            (line (string-to-number (match-string 4)))
            (col (string-to-number (match-string 5))))
        (when (and (file-equal-p path file)
                   (re-search-forward "^  • \\(.+\\)$" nil t))
          (push (purescript--diag source line col nil nil type
                                  (format "%s [%s]" (string-trim (match-string 1)) code))
                diags))))
    (nreverse diags)))

(defun purescript--parse-spago (source root file)
  "Diagnostics for FILE in SOURCE from spago's --json-errors output."
  (goto-char (point-min))
  (when (re-search-forward "^{" nil t)
    (goto-char (match-beginning 0))
    (let ((json (ignore-errors (json-parse-buffer :object-type 'alist :null-object nil)))
          diags)
      (dolist (kind '((errors . :error) (warnings . :warning)))
        (seq-doseq (e (alist-get (car kind) json))
          (let-alist e
            (when (and .filename .position
                       (file-equal-p (expand-file-name .filename root) file))
              (push (purescript--diag
                     source .position.startLine .position.startColumn
                     .position.endLine .position.endColumn (cdr kind)
                     (format "%s [%s]"
                             (replace-regexp-in-string
                              "[ \n]+" " " (string-trim .message))
                             .errorCode))
                    diags)))))
      (nreverse diags))))

;;;###autoload
(defun purescript-flymake (report-fn &rest _args)
  "Flymake backend building the project with iris or spago.
Uses iris when available, otherwise spago, preferring those in the
project's node_modules.  Builds the saved files, so diagnostics
refresh on save.  REPORT-FN is Flymake's callback function."
  (let* ((source (current-buffer))
         (file (buffer-file-name))
         (root (and file (purescript--project-root file))))
    (when (process-live-p purescript--flymake-proc)
      (kill-process purescript--flymake-proc))
    (if (not root)
        (funcall report-fn nil)
      (purescript--with-node-bin
       root
       (lambda ()
         (pcase-let ((`(,tool . ,command) (or (purescript--build-command)
                                              (error "Cannot find iris or spago")))
                     (default-directory root))
           (setq purescript--flymake-proc
                 (make-process
                  :name "purescript-flymake" :noquery t :connection-type 'pipe
                  :coding 'utf-8
                  :buffer (generate-new-buffer " *purescript-flymake*")
                  :command command
                  :sentinel
                  (lambda (proc _event)
                    (when (memq (process-status proc) '(exit signal))
                      (unwind-protect
                          (cond
                           ((with-current-buffer source
                              (not (eq proc purescript--flymake-proc)))
                            (flymake-log :warning "Canceling obsolete check %s" proc))
                           ((eq (process-status proc) 'signal) nil)
                           (t
                            (with-current-buffer (process-buffer proc)
                              (funcall report-fn
                                       (if (eq tool 'iris)
                                           (purescript--parse-iris source root file)
                                         (purescript--parse-spago source root file))))))
                        (kill-buffer (process-buffer proc)))))))))))))

;;; Lint

(defvar-local purescript--lint-flymake-proc nil
  "The running purescript-linter process for this buffer.")

(defun purescript--lint-command (root)
  "The purescript-linter command for the project at ROOT."
  (let ((local (expand-file-name "node_modules/.bin/purescript-linter" root)))
    (if (file-executable-p local)
        (list local)
      (list "npx" "--no-install" "purescript-linter"))))

(defun purescript--lint-copy (root file)
  "Copy ROOT's purs-lint.json and this buffer, as FILE, to a temp directory.
The copy keeps FILE's path relative to ROOT, so the linter's globs
and module name checks see it as they would the real file.
Returns (DIRECTORY . COPY)."
  (let* ((dir (file-name-as-directory (make-temp-file "purescript-lint" t)))
         (copy (expand-file-name (file-relative-name file root) dir))
         (coding-system-for-write 'utf-8-unix))
    (copy-file (expand-file-name "purs-lint.json" root) dir)
    (make-directory (file-name-directory copy) t)
    (save-restriction
      (widen)
      (write-region nil nil copy nil 'silent))
    (cons dir copy)))

;;;###autoload
(defun purescript-lint-flymake (report-fn &rest _args)
  "Flymake backend running purescript-linter on the buffer's text.
Does nothing outside a project with a purs-lint.json.
REPORT-FN is Flymake's callback function."
  (let* ((source (current-buffer))
         (file (buffer-file-name))
         (root (and file (locate-dominating-file file "purs-lint.json"))))
    (when (process-live-p purescript--lint-flymake-proc)
      (kill-process purescript--lint-flymake-proc))
    (if (not root)
        (funcall report-fn nil)
      (pcase-let* ((`(,dir . ,copy) (purescript--lint-copy root file))
                   (default-directory dir))
        (setq purescript--lint-flymake-proc
              (make-process
               :name "purescript-lint-flymake" :noquery t :connection-type 'pipe
               :coding 'utf-8
               :buffer (generate-new-buffer " *purescript-lint-flymake*")
               ;; The linter only matches its globs against absolute paths
               :command (append (purescript--lint-command root)
                                (list "-f" copy))
               :sentinel
               (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   (unwind-protect
                       (if (with-current-buffer source
                             (not (eq proc purescript--lint-flymake-proc)))
                           (flymake-log :warning "Canceling obsolete check %s" proc)
                         (with-current-buffer (process-buffer proc)
                           (ansi-color-filter-region (point-min) (point-max))
                           (goto-char (point-min))
                           (let (diags)
                             (while (re-search-forward
                                     "^ *✗ [^:\n]+:\\([0-9]+\\):\\([0-9]+\\) - \\(.*\\)$" nil t)
                               (let ((msg (string-trim (match-string 3)))
                                     (region (flymake-diag-region
                                              source
                                              (string-to-number (match-string 1))
                                              (string-to-number (match-string 2)))))
                                 (when region
                                   (push (flymake-make-diagnostic
                                          source (car region) (cdr region)
                                          :warning msg)
                                         diags))))
                             (funcall report-fn (nreverse diags)))))
                     (kill-buffer (process-buffer proc))
                     (delete-directory dir t))))))))))

(defun purescript--flymake-follow-eglot ()
  "Use the build backend only while Eglot isn't managing the buffer.
The language server already reports compile errors as you type."
  (if (bound-and-true-p eglot--managed-mode)
      (remove-hook 'flymake-diagnostic-functions 'purescript-flymake t)
    (add-hook 'flymake-diagnostic-functions 'purescript-flymake nil t)))

;;;###autoload
(defun purescript-setup-flymake-backend ()
  "Add the Flymake backends to this buffer and turn on Flymake."
  (add-hook 'flymake-diagnostic-functions 'purescript-lint-flymake nil t)
  (purescript--flymake-follow-eglot)
  (add-hook 'eglot-managed-mode-hook #'purescript--flymake-follow-eglot nil t)
  (flymake-mode 1))

(provide 'purescript-flymake)
;;; purescript-flymake.el ends here
