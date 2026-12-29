;;;; Only for a Slynk loaded through ASDF: there SLYNK-REQUIRE is
;;;; ASDF:LOAD-SYSTEM, and Emacs adds this directory to the central registry
;;;; (see sly-cl-forms-require).  SBCL only.
(asdf:defsystem "slynk-types"
  :description "Type checker used by sly-flymake.el, for SLY."
  :depends-on ("slynk-internals" "slynk-conditions")
  :components ((:file "slynk-types")))
