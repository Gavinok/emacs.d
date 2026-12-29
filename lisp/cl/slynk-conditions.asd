;;;; Only for a Slynk loaded through ASDF: there SLYNK-REQUIRE is
;;;; ASDF:LOAD-SYSTEM, and Emacs adds this directory to the central registry
;;;; (see sly-cl-forms-require).  SBCL only.
(asdf:defsystem "slynk-conditions"
  :description "What code can signal, for slynk-types."
  :depends-on ("slynk-internals")
  :components ((:file "slynk-conditions")))
