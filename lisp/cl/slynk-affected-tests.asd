;;;; Only for a Slynk loaded through ASDF: there SLYNK-REQUIRE is
;;;; ASDF:LOAD-SYSTEM, and Emacs adds this directory to the central registry
;;;; (see sly-cl-forms-require).  SBCL only.
(asdf:defsystem "slynk-affected-tests"
  :description "Lisp side of sly-affected-tests.el, for SLY."
  :components ((:file "slynk-affected-tests")))
