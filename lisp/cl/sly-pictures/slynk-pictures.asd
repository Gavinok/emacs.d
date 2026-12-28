;;;; slynk-pictures.asd --- the Slynk half of sly-pictures.
;;;; SLY loads this itself when the sly-pictures contrib is enabled.

(defsystem :slynk-pictures
  :description "Show PICTURE images and DISPLAY-OBJECT values in SLY's REPL."
  :author "Gavin Jaeger-Freeborn"
  :depends-on (:slynk :slynk/mrepl :picture)
  :components ((:file "slynk-pictures")))
