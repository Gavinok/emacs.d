;;;; Only for a Slynk loaded through ASDF: there SLYNK-REQUIRE is
;;;; ASDF:LOAD-SYSTEM, and Emacs adds this directory to the central registry
;;;; (see sly-cl-forms-require).  SBCL only.
(asdf:defsystem "slynk-internals"
  :description "What slynk-flymake and slynk-types need from inside SBCL."
  :components ((:file "slynk-internals")))
