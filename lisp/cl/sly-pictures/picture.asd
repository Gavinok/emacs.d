;;;; picture.asd --- images as Lisp values, with no dependencies.

(defsystem :picture
  :description "Images as values (like Racket's 2htdp/image), a small
anti-aliased rasterizer and hit-testing.  Portable CL, no dependencies."
  :author "Gavin Jaeger-Freeborn"
  :serial t
  :components ((:file "package")
               (:file "font")
               (:file "raster")
               (:file "image")
               (:file "protocol")))
