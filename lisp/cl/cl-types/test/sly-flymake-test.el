;;; sly-flymake-test.el --- cl-types behind your sly-flymake, under a real SLY  -*- lexical-binding: t; -*-

;; Starts SLY with an inferior Lisp, turns on your sly-flymake-mode with
;; `sly-flymake-portable-directory' pointing here, and checks what Flymake
;; and the inlay hints show.  On SBCL that is your own checker; on any other
;; Lisp it is cl-types, answering in the same shape.
;;
;;   SLY_DIR=/path/to/sly SLY_FLYMAKE_DIR=/path/to/emacs.d/lisp/cl LISP=ccl \
;;     emacs -Q --batch -l test/sly-flymake-test.el
;;
;; Miser also needs SLY_MISER_DIR (the sly-miser branch's lisp/cl). The Lisp
;; has to find alexandria, closer-mop, eclector and ctype through ASDF or
;; Quicklisp: set CL_SOURCE_REGISTRY, or LISP_ARGS to load a setup file.
;; Exits 0 when every check passes.

(require 'cl-lib)

(defvar test-root (expand-file-name ".." (file-name-directory load-file-name)))
(add-to-list 'load-path (getenv "SLY_DIR"))
(add-to-list 'load-path (getenv "SLY_FLYMAKE_DIR"))
(require 'sly)
(require 'sly-flymake)
(require 'sly-flymake-hints)
(setq sly-flymake-portable-directory test-root
      sly-flymake-signals 'boundaries
      sly-flymake-inlay-hints-style 'bindings
      sly-flymake-hints-ascii nil
      sly-flymake-hints-hidden-types '("t" "dynamic"))
(sly-setup)

(defvar test-failures 0)
(defun test-check (name ok &optional detail)
  (princ (format "%s %s%s\n" (if ok "PASS" "FAIL") name (if detail (format ": %S" detail) "")))
  (unless ok (cl-incf test-failures)))

(defun test-wait (pred seconds)
  (let ((end (+ (float-time) seconds)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.1))
    (funcall pred)))

(defun test-buffer (name text)
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (lisp-mode)
      (erase-buffer)
      (insert text)
      (sly-editing-mode 1)
      (sly-flymake-mode 1)
      (sly-flymake-inlay-hints-mode 1))
    buf))

(defun test-diagnostics (buf &optional seconds)
  (with-current-buffer buf
    (flymake-start nil t)            ; not deferred: batch Emacs runs no commands
    (accept-process-output nil 0.2)
    (test-wait (lambda () (not sly-flymake--in-flight)) (or seconds 120))
    (accept-process-output nil 0.5)
    (flymake-diagnostics)))

(defun test-describe (d)
  (format "%s %S %s" (flymake-diagnostic-type d)
          (with-current-buffer (flymake-diagnostic-buffer d)
            (buffer-substring (flymake-diagnostic-beg d) (flymake-diagnostic-end d)))
          (flymake-diagnostic-text d)))

(defun test-hints (buf)
  (with-current-buffer buf
    (delq nil (mapcar (lambda (ov) (and (overlay-get ov 'sly-flymake-hint)
                                        (substring-no-properties
                                         (or (overlay-get ov 'after-string) (overlay-get ov 'before-string)))))
                      (overlays-in (point-min) (point-max))))))

(let* ((lisp (or (getenv "LISP") "sbcl"))
       (args (split-string (or (getenv "LISP_ARGS") "") " " t))
       (miser (string-match-p "miser" lisp))
       (sly-lisp-implementations
        (if miser
            (progn (add-to-list 'load-path (getenv "SLY_MISER_DIR"))
                   (require 'sly-miser)
                   `((test (,lisp ,@args) :init sly-miser-init :coding-system utf-8-unix)))
          `((test (,lisp ,@args))))))
  (sly 'test)
  (test-check "SLY connects" (test-wait #'sly-connected-p 180))
  (let* ((impl (sly-eval '(cl:lisp-implementation-type)))
         (sbcl (equal impl "SBCL")))
    (princ (format "implementation: %s, checked by %s\n" impl (if sbcl "slynk-flymake" "cl-types")))
    ;; One type error, with its hints
    (let* ((buf (test-buffer "types.lisp" "(defun label (p)
  (symbol-name p))

(defun total (points)
  (let ((name (label (first points))))
    (+ 1 name)))
"))
           (diags (test-diagnostics buf))
           (errs (cl-remove-if-not (lambda (d) (eq (flymake-diagnostic-type d) 'sly-flymake-type-error)) diags)))
      (mapc (lambda (d) (princ (format "  %s\n" (test-describe d)))) diags)
      (test-check "one type error" (= 1 (length errs)) (mapcar #'test-describe diags))
      (test-check "at NAME in (+ 1 name)"
                  (and errs (with-current-buffer buf
                              (string-match-p "name" (buffer-substring (flymake-diagnostic-beg (car errs))
                                                                       (flymake-diagnostic-end (car errs))))))
                  (and errs (test-describe (car errs))))
      (let ((hints (test-hints buf)))
        (princ (format "  hints: %S\n" hints))
        (test-check "→ hint for LABEL's result" (cl-some (lambda (h) (string-match-p "→ \\(simple-\\)?string" h)) hints))
        (test-check "∈ hint for NAME" (cl-some (lambda (h) (string-match-p "∈ \\(simple-\\)?string" h)) hints))))
    ;; Boundaries
    (let* ((buf (with-current-buffer (test-buffer "signals.lisp" "(defun parse-port (s) (parse-integer s))
(defun main (s) (parse-port s))
") (setq-local sly-flymake-boundaries '("main")) (current-buffer)))
           (diags (test-diagnostics buf)))
      (mapc (lambda (d) (princ (format "  %s\n" (test-describe d)))) diags)
      (test-check "an error that gets out of MAIN is reported"
                  (cl-some (lambda (d) (and (eq (flymake-diagnostic-type d) 'sly-flymake-signal-warning)
                                            (string-match-p "parse-error" (flymake-diagnostic-text d))))
                           diags)
                  (mapcar #'test-describe diags)))
    ;; Across buffers, and checking a caller again (cl-types only)
    (unless sbcl
      (let* ((lib (test-buffer "lib.lisp" "(defun helper-of-lib () \"text\")\n"))
             (user (test-buffer "user.lisp" "(defun use-it () (char-code (helper-of-lib)))\n")))
        (test-diagnostics lib)
        (let ((diags (test-diagnostics user)))
          (test-check "a result from another buffer is checked"
                      (cl-some (lambda (d) (string-match-p "char-code" (flymake-diagnostic-text d))) diags)
                      (mapcar #'test-describe diags)))
        (with-current-buffer lib
          (erase-buffer) (insert "(defun helper-of-lib () #\\c)\n"))
        (test-diagnostics lib)
        (test-check "changing it checks the caller's buffer again"
                    (test-wait (lambda () (with-current-buffer user
                                            (and (not sly-flymake--in-flight)
                                                 (not (cl-some (lambda (d) (string-match-p "char-code" (flymake-diagnostic-text d)))
                                                               (flymake-diagnostics))))))
                               60)
                    (with-current-buffer user (mapcar #'test-describe (flymake-diagnostics))))))))

(sly-quit-lisp t)
(accept-process-output nil 1)
(princ (format "%d failure(s)\n" test-failures))
(kill-emacs (if (zerop test-failures) 0 1))
