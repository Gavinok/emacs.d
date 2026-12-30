;;;; package.lisp

(defpackage #:cl-types
  (:use #:cl)
  (:export
   ;; entry points
   #:check-string #:check-file #:check-items #:read-source #:read-file-text
   #:scan-files #:scan-system #:forget-buffer #:reset-store #:*report-undefined*
   #:*boundaries* #:*known-signals* #:signature-signals
   #:diagnostic #:diagnostic-start #:diagnostic-end #:diagnostic-severity
   #:diagnostic-message #:diagnostic-form
   #:hint #:hint-kind #:hint-start #:hint-end #:hint-label #:hint-data
   #:print-diagnostics #:*strictness*
   #:reveal-type
   ;; gradual types
   #:dynamic #:dyn #:dyn-p #:dyn-base #:unknown-p #:show-type
   ;; the client protocol
   #:client #:portable-client #:sbcl-client #:ccl-client #:ecl-client #:miser-client #:*client* #:make-default-client
   #:function-signature #:variable-type #:infer-form #:narrow #:expand-p
   #:type-relation #:type-meet #:type-join #:type-minus #:literal-type
   ;; signatures
   #:signature #:make-signature #:signature-required #:signature-optional
   #:signature-rest #:signature-keys #:signature-allow-other-keys
   #:signature-result #:signature-source #:parse-function-type
   #:define-signature #:*bundled-signatures*
   ;; for INFER-FORM methods
   #:infer #:infer-body #:check-argument #:report #:add-hint))

(in-package #:cl-types)
