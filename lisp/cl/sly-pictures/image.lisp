;;;; image.lisp --- images as values: constructors, combinators, rendering
;;;; and hit-testing.
;;;;
;;;; An IMAGE is an immutable value with a width, a height and a paint
;;;; tree.  Combining images makes a new tree that shares the old ones, so
;;;; building is cheap and pixels only appear when RENDER is called.  The
;;;; names follow Racket's 2htdp/image where they can.

(in-package #:picture)

(defstruct (image (:constructor %image (width height node))
                  (:predicate imagep))
  (width 0 :type real :read-only t)
  (height 0 :type real :read-only t)
  (node nil :read-only t))

(defmethod print-object ((image image) stream)
  (print-unreadable-object (image stream :type t)
    (format stream "~ax~a" (image-width image) (image-height image))))

;;; Colours

(defparameter *colors*
  '((:black . #xFF000000) (:white . #xFFFFFFFF) (:red . #xFFE53935)
    (:green . #xFF43A047) (:blue . #xFF1E88E5) (:yellow . #xFFFDD835)
    (:orange . #xFFFB8C00) (:purple . #xFF8E24AA) (:pink . #xFFEC407A)
    (:brown . #xFF795548) (:gray . #xFF9E9E9E) (:grey . #xFF9E9E9E)
    (:light-gray . #xFFD6D6D6) (:dark-gray . #xFF505050) (:cyan . #xFF00ACC1)
    (:magenta . #xFFD81B60) (:teal . #xFF00897B) (:navy . #xFF1A237E)
    (:gold . #xFFFFB300) (:olive . #xFF827717) (:sky . #xFF81D4FA)
    (:transparent . #x00000000))
  "Named colours, as ARGB32.")

(defun rgb (r g b &optional (a 255))
  "A colour from 0-255 components."
  (logior (ash (logand a 255) 24) (ash (logand r 255) 16)
          (ash (logand g 255) 8) (logand b 255)))

(defun color (designator)
  "Turn a colour designator into ARGB32: a keyword or string naming one of
*COLORS*, \"#RRGGBB\", \"#AARRGGBB\", or an ARGB32 integer."
  (etypecase designator
    (integer designator)
    (keyword (or (cdr (assoc designator *colors*))
                 (error "Unknown colour ~s" designator)))
    (string
     (cond ((and (> (length designator) 0) (char= (char designator 0) #\#))
            (let ((n (parse-integer designator :start 1 :radix 16)))
              (if (= (length designator) 7) (logior #xFF000000 n) n)))
           (t (color (intern (string-upcase designator) :keyword)))))
    (symbol (color (intern (symbol-name designator) :keyword)))))

(defun paint (mode designator)
  "MODE is :SOLID, :OUTLINE, or an alpha 0-255 meaning solid at that
opacity.  Returns (values solid-p argb)."
  (let ((c (color designator)))
    (etypecase mode
      ((member :solid solid "solid") (values t c))
      ((member :outline outline "outline") (values nil c))
      ((integer 0 255) (values t (dpb mode (byte 8 24) c))))))

;;; Primitive images

(defun rectangle (width height mode color &key (pen 1))
  (multiple-value-bind (solid c) (paint mode color)
    (%image width height (list :rect solid c pen))))

(defun square (side mode color &key (pen 1))
  (rectangle side side mode color :pen pen))

(defun ellipse (width height mode color &key (pen 1))
  (multiple-value-bind (solid c) (paint mode color)
    (%image width height (list :ellipse solid c pen))))

(defun circle (radius mode color &key (pen 1))
  (ellipse (* 2 radius) (* 2 radius) mode color :pen pen))

(defun polygon (points mode color &key (pen 1))
  "A polygon through POINTS, a list of (X Y).  The image is the points'
bounding box."
  (multiple-value-bind (solid c) (paint mode color)
    (let* ((xs (mapcar #'first points)) (ys (mapcar #'second points))
           (x0 (reduce #'min xs)) (y0 (reduce #'min ys)))
      (%image (- (reduce #'max xs) x0) (- (reduce #'max ys) y0)
              (list :poly (loop for (x y) in points collect (cons (- x x0) (- y y0)))
                    solid c pen)))))

(defun triangle (side mode color &key (pen 1))
  "An upward-pointing equilateral triangle."
  (let ((h (* side (sqrt 3) 1/2)))
    (polygon `((0 ,h) (,side ,h) (,(/ side 2) 0)) mode color :pen pen)))

(defun line (dx dy color &key (pen 1))
  "A line from (0,0) to (DX,DY); the image is its bounding box."
  (let ((x0 (min 0 dx)) (y0 (min 0 dy)))
    (%image (abs dx) (abs dy)
            (list :line (list (cons (- x0) (- y0)) (cons (- dx x0) (- dy y0)))
                  (color color) pen))))

(defun text (string size color)
  "STRING in the built-in bitmap font.  SIZE is roughly the height in
pixels; it is rounded to a multiple of the font's 13 pixels so text stays
crisp."
  (let* ((string (princ-to-string string))
         (px (max 1 (round size +glyph-height+))))
    (%image (* px +glyph-width+ (length string)) (* px +glyph-height+)
            (list :text string px (color color)))))

(defun blank (width height)
  "A transparent image."
  (%image width height (list :blank)))

(defun empty-scene (width height &optional (color :white))
  "A WIDTH x HEIGHT background with a thin black border, to place images
on."
  (overlay (rectangle width height :outline :black)
           (rectangle width height :solid color)))

;;; Combinators

(defun group (width height &rest placements)
  "Placements are (DX DY IMAGE), painted first to last."
  (%image width height (cons :group placements)))

(defun %align (align space size)
  (floor (ecase align
           ((:top :left) 0)
           ((:center :middle) (/ (- space size) 2))
           ((:bottom :right) (- space size)))))

(defun beside/align (align &rest images)
  "IMAGES left to right, lined up by ALIGN (:TOP, :CENTER or :BOTTOM)."
  (if (null images)
      (blank 0 0)
      (let ((h (reduce #'max images :key #'image-height)) (x 0))
        (apply #'group (reduce #'+ images :key #'image-width) h
               (loop for i in images
                     collect (list x (%align align h (image-height i)) i)
                     do (incf x (image-width i)))))))

(defun beside (&rest images) (apply #'beside/align :center images))

(defun above/align (align &rest images)
  "IMAGES top to bottom, lined up by ALIGN (:LEFT, :CENTER or :RIGHT)."
  (if (null images)
      (blank 0 0)
      (let ((w (reduce #'max images :key #'image-width)) (y 0))
        (apply #'group w (reduce #'+ images :key #'image-height)
               (loop for i in images
                     collect (list (%align align w (image-width i)) y i)
                     do (incf y (image-height i)))))))

(defun above (&rest images) (apply #'above/align :center images))

(defun overlay (&rest images)
  "IMAGES centred on each other, the first on top."
  (if (null images)
      (blank 0 0)
      (let ((w (reduce #'max images :key #'image-width))
            (h (reduce #'max images :key #'image-height)))
        (apply #'group w h
               (loop for i in (reverse images)
                     collect (list (%align :center w (image-width i))
                                   (%align :center h (image-height i)) i))))))

(defun underlay (&rest images)
  "IMAGES centred on each other, the first at the bottom."
  (apply #'overlay (reverse images)))

(defun overlay/xy (top dx dy bottom)
  "TOP over BOTTOM, with BOTTOM's corner DX DY from TOP's.  The result
covers both."
  (let* ((x0 (min 0 dx)) (y0 (min 0 dy))
         (x1 (max (image-width top) (+ dx (image-width bottom))))
         (y1 (max (image-height top) (+ dy (image-height bottom)))))
    (group (- x1 x0) (- y1 y0)
           (list (- dx x0) (- dy y0) bottom)
           (list (- x0) (- y0) top))))

(defun place-image (image x y scene)
  "SCENE with IMAGE centred at X Y on it, cut to SCENE's size."
  (%image (image-width scene) (image-height scene)
          (list :clip (group (image-width scene) (image-height scene)
                             (list 0 0 scene)
                             (list (- x (/ (image-width image) 2))
                                   (- y (/ (image-height image) 2))
                                   image)))))

(defun frame (image &optional (color :black))
  "IMAGE with a one-pixel border."
  (overlay (rectangle (image-width image) (image-height image) :outline color)
           image))

(defun pad (image amount &optional (color :transparent))
  "IMAGE with AMOUNT pixels of COLOR around it."
  (let ((w (+ (image-width image) (* 2 amount)))
        (h (+ (image-height image) (* 2 amount))))
    (group w h (list 0 0 (rectangle w h :solid color)) (list amount amount image))))

(defun scale (factor image)
  (%image (* factor (image-width image)) (* factor (image-height image))
          (list :scale factor image)))

(defun presented (object image)
  "IMAGE, standing for OBJECT: a click on any part of it finds OBJECT.
Presentations nest; a click finds the innermost one first."
  (%image (image-width image) (image-height image) (list :present object image)))

;;; Rendering

(defun render (image &key (background 0) (canvas nil))
  "Rasterize IMAGE into a fresh canvas (or CANVAS) filled with BACKGROUND
and return it."
  (let ((canvas (or canvas
                    (make-canvas (max 1 (ceiling (image-width image)))
                                 (max 1 (ceiling (image-height image)))
                                 background))))
    (paint-image canvas image 0 0 1)
    canvas))

(defun paint-image (canvas image ox oy s)
  "Paint IMAGE with its top-left at OX OY, scaled by S."
  (let ((w (* s (image-width image))) (h (* s (image-height image)))
        (node (image-node image)))
    (ecase (first node)
      (:blank)
      (:rect
       (destructuring-bind (solid c pen) (rest node)
         (if solid
             (fill-box canvas ox oy (+ ox w) (+ oy h) c)
             (let ((p (* s pen)))
               (fill-box canvas ox oy (+ ox w) (+ oy p) c)
               (fill-box canvas ox (- (+ oy h) p) (+ ox w) (+ oy h) c)
               (fill-box canvas ox (+ oy p) (+ ox p) (- (+ oy h) p) c)
               (fill-box canvas (- (+ ox w) p) (+ oy p) (+ ox w) (- (+ oy h) p) c)))))
      (:ellipse
       (destructuring-bind (solid c pen) (rest node)
         (let ((cx (+ ox (/ w 2))) (cy (+ oy (/ h 2))) (p (* s pen)))
           (fill-inside canvas ox oy (+ ox w) (+ oy h)
                        (if solid
                            (ellipse-test cx cy (/ w 2) (/ h 2))
                            (ring-test cx cy (- (/ w 2) (/ p 2)) (- (/ h 2) (/ p 2)) p))
                        c))))
      (:poly
       (destructuring-bind (points solid c pen) (rest node)
         (let ((pts (loop for (x . y) in points collect (cons (+ ox (* s x)) (+ oy (* s y))))))
           (multiple-value-bind (x0 y0 x1 y1) (points-box pts (* s pen))
             (fill-inside canvas x0 y0 x1 y1
                          (if solid (polygon-test pts) (stroke-test pts t (* s pen)))
                          c)))))
      (:line
       (destructuring-bind (points c pen) (rest node)
         (let ((pts (loop for (x . y) in points collect (cons (+ ox (* s x)) (+ oy (* s y))))))
           (multiple-value-bind (x0 y0 x1 y1) (points-box pts (* s pen))
             (fill-inside canvas x0 y0 x1 y1 (stroke-test pts nil (max 1 (* s pen))) c)))))
      (:text
       (destructuring-bind (string px c) (rest node)
         (draw-glyphs canvas ox oy string (* s px) c)))
      (:group
       (loop for (dx dy child) in (rest node)
             do (paint-image canvas child (+ ox (* s dx)) (+ oy (* s dy)) s)))
      (:clip
       (with-clip (ox oy (+ ox w) (+ oy h))
         (paint-image canvas (second node) ox oy s)))
      (:present (paint-image canvas (third node) ox oy s))
      (:scale (paint-image canvas (third node) ox oy (* s (second node)))))))

;;; Hit-testing

(defun hit-test (image x y)
  "The objects presented at pixel X Y of IMAGE (as RENDER draws it),
innermost first, for the topmost part painted there.  NIL if nothing is
presented there."
  (nth-value 1 (hit image x y 0 0 1)))

(defun hit (image x y ox oy s)
  "Returns (values hit-p presented-objects)."
  (let* ((w (* s (image-width image))) (h (* s (image-height image)))
         (node (image-node image))
         (in-box (and (<= ox x (+ ox w)) (<= oy y (+ oy h)))))
    (ecase (first node)
      (:blank (values nil nil))
      ((:rect :text) (values in-box nil))
      (:ellipse
       (values (funcall (ellipse-test (+ ox (/ w 2)) (+ oy (/ h 2)) (/ w 2) (/ h 2)) x y)
               nil))
      (:poly
       (let ((pts (loop for (px . py) in (second node)
                        collect (cons (+ ox (* s px)) (+ oy (* s py))))))
         (values (or (funcall (polygon-test pts) x y)
                     (funcall (stroke-test pts t 4) x y))
                 nil)))
      (:line
       (let ((pts (loop for (px . py) in (second node)
                        collect (cons (+ ox (* s px)) (+ oy (* s py))))))
         (values (funcall (stroke-test pts nil (+ 4 (* s (fourth node)))) x y) nil)))
      (:group
       (loop for (dx dy child) in (reverse (rest node))
             do (multiple-value-bind (hitp objects)
                    (hit child x y (+ ox (* s dx)) (+ oy (* s dy)) s)
                  (when hitp (return (values t objects))))
             finally (return (values nil nil))))
      (:clip (if in-box (hit (second node) x y ox oy s) (values nil nil)))
      (:present
       (multiple-value-bind (hitp objects) (hit (third node) x y ox oy s)
         (if hitp
             (values t (append objects (list (second node))))
             (values nil nil))))
      (:scale (hit (third node) x y ox oy (* s (second node)))))))
