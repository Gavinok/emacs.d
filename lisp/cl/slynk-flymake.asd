;;;; Only for a Slynk loaded through ASDF: there SLYNK-REQUIRE is
;;;; ASDF:LOAD-SYSTEM, and Emacs adds this directory to the central registry
;;;; (see sly-cl-forms-require).  SBCL only.
(asdf:defsystem "slynk-flymake"
  :description "Lisp side of sly-flymake.el and sly-sync-marks.el, for SLY."
  :depends-on ("slynk-internals")
  :components ((:file "slynk-flymake")))
