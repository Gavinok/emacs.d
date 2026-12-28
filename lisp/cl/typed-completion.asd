;;;; Only for a Slynk loaded through ASDF: there SLYNK-REQUIRE is
;;;; ASDF:LOAD-SYSTEM, and Emacs adds this directory to the central registry
;;;; (see sly-cl-forms-require).  SBCL only.
(asdf:defsystem "typed-completion"
  :description "Lisp side of typed-completion.el, for SLY."
  :components ((:file "typed-completion")))
