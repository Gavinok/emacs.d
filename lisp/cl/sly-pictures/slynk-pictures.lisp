;;;; slynk-pictures.lisp --- show Lisp values as pictures in SLY's REPL.
;;;;
;;;; The Slynk half of sly-pictures.  It loads the PICTURE library (next to
;;;; this file) and then:
;;;;
;;;;  - wraps SLYNK-MREPL::MAKE-RESULTS, so a REPL value with a
;;;;    PICTURE:DISPLAY-OBJECT method carries its rendered pixels to Emacs
;;;;    along with its usual printed text;
;;;;  - keeps a table of live displays (the newest *LIVE-LIMIT*), re-renders
;;;;    them after each REPL evaluation, each C-c C-c / C-x C-e / load, and
;;;;    each change to a DISPLAY-OBJECT, ON-CLICK or ON-KEY method, and sends
;;;;    only the rectangles that changed;
;;;;  - hit-tests clicks and keys that Emacs sends back and calls
;;;;    PICTURE:ON-CLICK / PICTURE:ON-KEY, or hands the object under the
;;;;    pointer to SLY's inspector or REPL;
;;;;  - tells Emacs to freeze displays that fall out of the live set into
;;;;    plain images, so long REPL histories stay light.
;;;;
;;;; Updates travel on the REPL's own channel, so Emacs needs no
;;;; `sly-enable-evaluate-in-emacs'.

(defpackage #:slynk-pictures
  (:use #:cl)
  (:export #:configure #:click #:key #:picked #:watch #:unwatch
           #:*live-limit* #:*max-size* #:live-displays))

(in-package #:slynk-pictures)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (slynk:slynk-require :slynk-mrepl))

;;; Load the library from beside this file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *here* (or *compile-file-truename* *load-truename*))
  (unless (find-package '#:picture)
    (dolist (name '("package" "font" "raster" "image" "protocol"))
      (let ((source (make-pathname :name name :type "lisp" :defaults *here*)))
        (load (if (find-package '#:slynk-loader)
                  (compile-file source
                                :output-file (funcall (find-symbol "BINARY-PATHNAME" '#:slynk-loader)
                                                      source
                                                      (symbol-value (find-symbol "*FASL-DIRECTORY*" '#:slynk-loader)))
                                :verbose nil :print nil)
                  (compile-file source :verbose nil :print nil)))))))

;;; Settings Emacs sends

(defvar *background* #xFFFFFFFF "ARGB32 the pictures are drawn on.")
(defvar *format* :argb
  ":ARGB (raw pixels and changed rectangles, for Emacs's canvas images)
or :PPM (a whole PPM image per update, for Emacs without canvas).")
(defvar *live-limit* 16
  "How many of the newest pictures stay live.  Older ones freeze.")
(defvar *max-size* 2000 "Pictures are cut to at most this many pixels a side.")

(slynk::defslyfun configure (&key background format live-limit)
  "Called by Emacs when the REPL starts."
  (when background (setf *background* (picture:color background)))
  (when format (setf *format* format))
  (when live-limit (setf *live-limit* live-limit))
  t)

;;; Live displays

(defstruct display
  id object image canvas width height
  connection remote-id                  ; where to send updates
  (picked (make-array 0 :adjustable t :fill-pointer t))
  (lock nil))

(defvar *displays* (make-hash-table) "ID -> DISPLAY, live ones only.")
(defvar *order* '() "Live display IDs, newest first.")
(defvar *next-id* 0)
(defvar *lock* (slynk-backend:make-lock :name "slynk-pictures"))

(defun live-displays () (mapcar (lambda (id) (gethash id *displays*)) *order*))

(defmacro with-table-lock (&body body)
  `(slynk-backend:call-with-lock-held *lock* (lambda () ,@body)))

(defun picture-of (object)
  "OBJECT's image, or NIL.  An error in a DISPLAY-OBJECT method is shown
as a picture instead of breaking the REPL."
  (handler-case (picture:display-object object)
    (error (e)
      (picture:frame
       (picture:pad (picture:text (format nil "display-object: ~a" e) 13 :red) 4)
       :red))))

(defun draw (image)
  (let* ((w (max 1 (min *max-size* (ceiling (picture:image-width image)))))
         (h (max 1 (min *max-size* (ceiling (picture:image-height image)))))
         (canvas (picture:make-canvas w h *background*)))
    (picture:render image :canvas canvas)))

(defun register (object image)
  (let* ((canvas (draw image))
         (d (make-display :id (incf *next-id*) :object object :image image
                          :canvas canvas
                          :width (picture:canvas-width canvas)
                          :height (picture:canvas-height canvas)
                          :connection slynk::*emacs-connection*
                          :remote-id (slynk-mrepl::mrepl-remote-id slynk::*channel*)))
        (frozen '()))
    (with-table-lock
      (setf (gethash (display-id d) *displays*) d)
      (push (display-id d) *order*)
      (loop while (> (length *order*) *live-limit*)
            do (let ((old (car (last *order*))))
                 (setf *order* (butlast *order*))
                 (push (gethash old *displays*) frozen)
                 (remhash old *displays*))))
    (dolist (old frozen)
      (send old '(:freeze)))
    d))

(defun send (display message)
  "Send MESSAGE about DISPLAY to its REPL buffer in Emacs."
  (let ((conn (display-connection display)))
    (when conn
      (flet ((doit ()
               (slynk::send-to-remote-channel
                (display-remote-id display)
                `(:pictures ,(display-id display) ,@message))))
        (if (eq conn slynk::*emacs-connection*)
            (doit)
            (slynk::with-connection (conn) (doit)))))))

;;; Encoding

(defvar *base64-chars*
  (coerce "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
          'simple-base-string))

(defun base64 (bytes)
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (optimize speed (safety 0)))
  (let* ((n (length bytes))
         (out (make-string (* 4 (ceiling n 3)) :element-type 'base-char))
         (chars *base64-chars*)
         (o 0))
    (declare (type fixnum n o) (type simple-base-string chars))
    (loop for i of-type fixnum from 0 below n by 3
          do (let* ((rest (- n i))
                    (b0 (aref bytes i))
                    (b1 (if (> rest 1) (aref bytes (+ i 1)) 0))
                    (b2 (if (> rest 2) (aref bytes (+ i 2)) 0))
                    (word (logior (ash b0 16) (ash b1 8) b2)))
               (setf (schar out o) (schar chars (ldb (byte 6 18) word))
                     (schar out (+ o 1)) (schar chars (ldb (byte 6 12) word))
                     (schar out (+ o 2)) (if (> rest 1) (schar chars (ldb (byte 6 6) word)) #\=)
                     (schar out (+ o 3)) (if (> rest 2) (schar chars (ldb (byte 6 0) word)) #\=))
               (incf o 4)))
    out))

(defun rect-bytes (canvas x y rw rh)
  "The pixels of a rectangle as the bytes Emacs's canvas reads: ARGB32
words, little-endian (B G R A)."
  (let* ((w (picture:canvas-width canvas)) (px (picture:canvas-pixels canvas))
         (out (make-array (* 4 rw rh) :element-type '(unsigned-byte 8)))
         (i 0))
    (loop for yy from y below (+ y rh)
          do (loop for xx from x below (+ x rw)
                   for p = (aref px (+ xx (* yy w)))
                   do (setf (aref out i) (ldb (byte 8 0) p)
                            (aref out (+ i 1)) (ldb (byte 8 8) p)
                            (aref out (+ i 2)) (ldb (byte 8 16) p)
                            (aref out (+ i 3)) 255)
                      (incf i 4)))
    out))

(defun ppm-bytes (canvas)
  (let* ((w (picture:canvas-width canvas)) (h (picture:canvas-height canvas))
         (header (format nil "P6 ~d ~d 255~%" w h))
         (out (make-array (+ (length header) (* 3 w h)) :element-type '(unsigned-byte 8)))
         (i (length header)))
    (loop for c across header for j from 0 do (setf (aref out j) (char-code c)))
    (loop for p across (picture:canvas-pixels canvas)
          do (setf (aref out i) (ldb (byte 8 16) p)
                   (aref out (+ i 1)) (ldb (byte 8 8) p)
                   (aref out (+ i 2)) (ldb (byte 8 0) p))
             (incf i 3))
    out))

(defun full-payload (canvas)
  (ecase *format*
    (:argb (base64 (rect-bytes canvas 0 0 (picture:canvas-width canvas)
                               (picture:canvas-height canvas))))
    (:ppm (base64 (ppm-bytes canvas)))))

;;; Changed rectangles: 16-pixel tiles that differ, each shrunk to the
;;; pixels that really changed.

(defun dirty-rectangles (old new w h &optional (tile 16))
  (let ((rects '()))
    (loop for y0 from 0 below h by tile
          for y1 = (min h (+ y0 tile))
          do (loop for x0 from 0 below w by tile
                   for x1 = (min w (+ x0 tile))
                   do (let ((bx0 x1) (bx1 x0) (by0 y1) (by1 y0))
                        (loop for y from y0 below y1
                              do (loop for x from x0 below x1
                                       for i = (+ x (* y w))
                                       unless (= (aref old i) (aref new i))
                                         do (setf bx0 (min bx0 x) bx1 (max bx1 (1+ x))
                                                  by0 (min by0 y) by1 (max by1 (1+ y)))))
                        (when (< bx0 bx1)
                          (push (list bx0 by0 (- bx1 bx0) (- by1 by0)) rects)))))
    (nreverse rects)))

;;; Redrawing

(defun redraw (d)
  "Re-render D's object and send what changed.  Returns T if anything
did."
  (let* ((image (picture-of (display-object d)))
         (old (display-canvas d)))
    (when image
      (let* ((canvas (draw image))
             (w (picture:canvas-width canvas)) (h (picture:canvas-height canvas)))
        (setf (display-image d) image
              (display-canvas d) canvas)
        (cond ((or (/= w (display-width d)) (/= h (display-height d)))
               (setf (display-width d) w (display-height d) h)
               (send d `(:full ,w ,h ,*format* ,(full-payload canvas)))
               t)
              (t
               (let ((rects (dirty-rectangles (picture:canvas-pixels old)
                                              (picture:canvas-pixels canvas) w h)))
                 (when rects
                   (send d (if (eq *format* :argb)
                               `(:patch ,(loop for (x y rw rh) in rects
                                               collect (list x y rw rh
                                                             (base64 (rect-bytes canvas x y rw rh)))))
                               `(:full ,w ,h :ppm ,(full-payload canvas))))
                   t))))))))

(defvar *in-refresh* nil)

(defun refresh-displays (&optional object)
  "Redraw the live displays of OBJECT, or all of them."
  (unless *in-refresh*
    (let ((*in-refresh* t))
      (dolist (d (with-table-lock (live-displays)))
        (when (and d (or (null object) (eq object (display-object d))))
          (handler-case (redraw d)
            (error (e) (format *error-output* "~&;; slynk-pictures: ~a~%" e))))))))

(setf picture:*refresh-function* #'refresh-displays)
(pushnew 'refresh-displays picture:*redefinition-hook*)

;;; Hooking the REPL

(defun picture-result (object)
  "Extra data for a REPL result: (:picture ID W H FORMAT PAYLOAD), or NIL."
  (let ((image (and (not (typep object '(or number symbol string character)))
                    (picture-of object))))
    (when image
      (let ((d (register object image)))
        (list :picture (display-id d) (display-width d) (display-height d)
              *format* (full-payload (display-canvas d)))))))

(defvar *original-make-results*
  (or (get 'slynk-mrepl::make-results 'original)
      (setf (get 'slynk-mrepl::make-results 'original)
            (fdefinition 'slynk-mrepl::make-results))))

(defun make-results-with-pictures (objects)
  ;; The evaluation that produced OBJECTS may have changed what older
  ;; pictures show.
  (refresh-displays)
  (loop for result in (funcall *original-make-results* objects)
        for object in objects
        collect (let ((extra (and (in-repl-p) (picture-result object))))
                  (if extra (append result extra) result))))

(defun in-repl-p ()
  (and (boundp 'slynk::*channel*)
       (typep slynk::*channel* 'slynk-mrepl::mrepl)))

(setf (fdefinition 'slynk-mrepl::make-results) #'make-results-with-pictures)

;;; Redraw after the other ways code gets evaluated from Emacs.

(defparameter *refresh-after*
  '(slynk:compile-string-for-emacs slynk:interactive-eval
    slynk:interactive-eval-region slynk:eval-and-grab-output
    slynk:pprint-eval slynk:re-evaluate-defvar slynk:load-file
    slynk:compile-file-for-emacs))

(dolist (name *refresh-after*)
  (when (fboundp name)
    (let ((original (or (get name 'slynk-pictures-original)
                        (setf (get name 'slynk-pictures-original) (fdefinition name)))))
      (setf (fdefinition name)
            (lambda (&rest args)
              (multiple-value-prog1 (apply original args)
                (refresh-displays)))))))

;;; Clicks and keys from Emacs

(defun find-display (id)
  (or (with-table-lock (gethash id *displays*))
      (error "Picture ~a is no longer live." id)))

(defun pick (d object)
  "Remember OBJECT for D and return its index."
  (or (position object (display-picked d))
      (vector-push-extend object (display-picked d))))

(slynk::defslyfun picked (id index)
  "The object picked from picture ID by a click."
  (aref (display-picked (find-display id)) index))

(slynk::defslyfun click (id x y &optional (button :left))
  "A click at pixel X Y of picture ID.  With BUTTON :LEFT, ON-CLICK is
tried on the presented objects under the pointer, innermost first, then
on the picture's own object; if one handles it the pictures are redrawn
and (:HANDLED) is returned.  Otherwise returns (:OBJECT INDEX LABEL) for
Emacs to inspect or copy to the REPL."
  (let* ((d (find-display id))
         (root (display-object d))
         (objects (append (picture:hit-test (display-image d) x y) (list root))))
    (cond ((and (eq button :left)
                (loop for o in objects thereis (picture:on-click o root)))
           (refresh-displays)
           (list :handled))
          (t
           (let ((o (first objects)))
             (list :object (pick d o)
                   (slynk::slynk-pprint-to-line o)))))))

(slynk::defslyfun key (id key)
  "KEY (a string naming an Emacs key, like \"left\" or \"a\") sent to
picture ID.  Calls ON-KEY on its object and redraws if it returns true."
  (let ((d (find-display id))
        (k (intern (string-upcase key) :keyword)))
    (when (picture:on-key (display-object d) k)
      (refresh-displays)
      t)))

;;; Watching objects that change on their own

(defvar *watchers* (make-hash-table :test 'eq))

(defun watch (object &key (interval 0.1))
  "Redraw OBJECT's live pictures every INTERVAL seconds, from a thread of
its own, until UNWATCH or until all its pictures have frozen.  For objects changed by other threads or timers.
Returns OBJECT."
  (unwatch object)
  (let ((flag (list t)))
    (setf (gethash object *watchers*) flag)
    (slynk-backend:spawn
     (lambda ()
       (loop while (car flag)
             do (sleep interval)
                (let ((mine (remove-if-not (lambda (d) (and d (eq object (display-object d))))
                                           (with-table-lock (live-displays)))))
                  ;; Stop once every picture of OBJECT has frozen.
                  (unless mine (unwatch object))
                  (dolist (d mine) (ignore-errors (redraw d))))))
     :name "slynk-pictures watch"))
  object)

(defun unwatch (object)
  (let ((flag (gethash object *watchers*)))
    (when flag (setf (car flag) nil) (remhash object *watchers*)))
  object)

(provide :slynk-pictures)
