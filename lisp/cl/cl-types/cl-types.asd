;;;; cl-types.asd: a gradual, extensible type checker for Common Lisp.
;;;;
;;;; The core is portable CL on three libraries: Eclector reads with source
;;;; positions, ctype answers subtype questions the same way everywhere, and
;;;; alexandria parses lambda lists.  What an implementation knows beyond
;;;; ANSI (function types, declaimed types) comes in through a client object;
;;;; see src/protocol.lisp.

(defsystem "cl-types"
  :description "A portable gradual type checker for Common Lisp, with an extension protocol."
  :author "Gavin Jaeger-Freeborn"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("alexandria" "closer-mop" "eclector" "ctype")
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "types")
                             (:file "protocol")
                             (:file "signatures")
                             (:file "reader")
                             (:file "store")
                             (:file "walker")
                             (:file "clos")
                             (:file "conditions")
                             (:file "check")
                             (:module "clients"
                              :components ((:file "sbcl" :if-feature :sbcl)
                                           (:file "ccl" :if-feature :ccl)
                                           (:file "ecl" :if-feature :ecl)
                                           (:file "miser" :if-feature :miser))))))
  :in-order-to ((test-op (test-op "cl-types/test"))))

(defsystem "cl-types/test"
  :depends-on ("cl-types")
  :components ((:module "test" :components ((:file "run-tests"))))
  ;; run-tests.lisp runs the tests when it is loaded.
  :perform (test-op (o c) nil))
