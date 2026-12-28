;;;; package.lisp --- the PICTURE package.
;;;;
;;;; Pictures are ordinary Lisp values, in the spirit of Racket's
;;;; 2htdp/image: you build them with RECTANGLE, CIRCLE, TEXT and friends,
;;;; combine them with BESIDE, ABOVE and OVERLAY, and attach the Lisp object
;;;; that a part of the picture stands for with PRESENTED.  This package
;;;; knows nothing about SLY or Emacs: it lays out, rasterizes into an
;;;; ARGB32 buffer and hit-tests.  slynk-pictures.lisp puts the results in
;;;; the REPL.

(defpackage #:picture
  (:use #:common-lisp)
  (:export
   ;; Images
   #:image #:imagep #:image-width #:image-height
   #:rectangle #:square #:circle #:ellipse #:triangle #:polygon #:line
   #:text #:empty-scene #:blank
   #:overlay #:underlay #:overlay/xy #:beside #:beside/align #:above
   #:above/align #:place-image #:frame #:pad #:scale #:presented
   ;; Colours
   #:rgb #:color
   ;; Display protocol
   #:display-object #:on-click #:on-key #:refresh #:*refresh-function*
   #:*redefinition-hook*
   ;; Rendering, for front ends
   #:render #:hit-test #:canvas #:make-canvas #:canvas-width
   #:canvas-height #:canvas-pixels))
