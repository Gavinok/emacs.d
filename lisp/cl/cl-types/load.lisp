;;;; load.lisp: load cl-types and its libraries (alexandria, eclector, ctype).
;;;;
;;;; With Quicklisp, they are fetched if needed.  Without it, ASDF has to find
;;;; them already, for example in ~/common-lisp/.  The Slynk module loads
;;;; this file the first time Emacs asks for a check.

(unless (find-package "ASDF") (require "asdf"))

(let ((here (make-pathname :name nil :type nil
                           :defaults (or *load-truename* *compile-file-truename*))))
  (pushnew here (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")) :test #'equal))

(handler-case
    (if (find-package "QL")
        (funcall (find-symbol "QUICKLOAD" "QL") "cl-types" :silent t)
        (funcall (find-symbol "LOAD-SYSTEM" "ASDF") "cl-types"))
  (error (e)
    (error "cl-types couldn't load, most likely because ASDF can't find one of ~
            alexandria, eclector or ctype (with Quicklisp: ~
            (ql:quickload \"cl-types\")). The error was: ~a" e)))
