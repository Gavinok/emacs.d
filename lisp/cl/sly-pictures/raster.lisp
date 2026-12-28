;;;; raster.lisp --- a small anti-aliased rasterizer into an ARGB32 buffer.
;;;;
;;;; Plain portable Lisp, no native libraries.  Pixels are straight
;;;; (not premultiplied) ARGB32 words, so a fresh canvas is fully
;;;; transparent and the front end composites it onto whatever background it
;;;; shows.  Axis-aligned rectangles get exact area coverage; everything
;;;; else is filled from an inside test sampled 4x4 per pixel, and only
;;;; where the pixel's corners and centre disagree, so the cost is near one
;;;; test per pixel away from edges.

(in-package #:picture)

(deftype argb () '(unsigned-byte 32))
(deftype pixels () '(simple-array (unsigned-byte 32) (*)))

(defstruct (canvas (:constructor %make-canvas (width height pixels)))
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t)
  (pixels nil :type pixels :read-only t))

(defun make-canvas (width height &optional (color 0))
  (%make-canvas width height
                (make-array (* width height) :element-type '(unsigned-byte 32)
                                             :initial-element color)))

(defvar *clip* nil
  "NIL, or (X0 Y0 X1 Y1) in canvas pixels: drawing outside it is dropped.")

(defun clip-box (canvas)
  "The clip rectangle intersected with CANVAS, as four values."
  (let ((w (canvas-width canvas)) (h (canvas-height canvas)))
    (if *clip*
        (destructuring-bind (x0 y0 x1 y1) *clip*
          (values (max 0 x0) (max 0 y0) (min w x1) (min h y1)))
        (values 0 0 w h))))

(defmacro with-clip ((x0 y0 x1 y1) &body body)
  "Run BODY with drawing further limited to the rectangle X0 Y0 X1 Y1
(reals, rounded outwards)."
  (let ((a (gensym)) (b (gensym)) (c (gensym)) (d (gensym)))
    `(let* ((,a (floor ,x0)) (,b (floor ,y0)) (,c (ceiling ,x1)) (,d (ceiling ,y1))
            (*clip* (if *clip*
                        (destructuring-bind (p q r s) *clip*
                          (list (max p ,a) (max q ,b) (min r ,c) (min s ,d)))
                        (list ,a ,b ,c ,d))))
       ,@body)))

;;; Blending

(declaim (inline blend))
(defun blend (dst src coverage)
  "Straight-alpha SRC over DST, with SRC's alpha scaled by COVERAGE (0..1)."
  (declare (type argb dst src) (type single-float coverage)
           (optimize speed (safety 0)))
  (let ((sa (* (float (ldb (byte 8 24) src) 1.0) coverage (/ 1.0 255))))
    (declare (type single-float sa))
    (cond ((>= sa 0.999) src)
          ((<= sa 0.001) dst)
          (t
           (let* ((da (* (float (ldb (byte 8 24) dst) 1.0) (/ 1.0 255)))
                  (oa (+ sa (* da (- 1.0 sa))))
                  (k (/ (* da (- 1.0 sa)) oa))
                  (j (/ sa oa)))
             (declare (type single-float da oa k j))
             (flet ((ch (pos)
                      (min 255 (round (+ (* j (ldb (byte 8 pos) src))
                                         (* k (ldb (byte 8 pos) dst)))))))
               (logior (ash (min 255 (round (* oa 255))) 24)
                       (ash (ch 16) 16) (ash (ch 8) 8) (ch 0))))))))

(defun put (canvas x y color coverage)
  (declare (type fixnum x y) (type argb color) (type single-float coverage))
  (let ((px (canvas-pixels canvas)) (i (+ x (* y (canvas-width canvas)))))
    (setf (aref px i) (blend (aref px i) color coverage))))

;;; Rectangles with exact coverage

(defun fill-box (canvas x0 y0 x1 y1 color)
  "Fill the real rectangle [X0,X1) x [Y0,Y1), anti-aliasing its edges."
  (declare (type real x0 y0 x1 y1) (type argb color))
  (multiple-value-bind (cx0 cy0 cx1 cy1) (clip-box canvas)
    (let ((px0 (max cx0 (floor x0))) (px1 (min cx1 (ceiling x1)))
          (py0 (max cy0 (floor y0))) (py1 (min cy1 (ceiling y1)))
          (w (canvas-width canvas)) (px (canvas-pixels canvas))
          (opaque (= (ldb (byte 8 24) color) 255)))
      (loop for y from py0 below py1
            for cy = (float (- (min (1+ y) y1) (max y y0)) 1.0)
            do (loop for x from px0 below px1
                     for c = (* cy (float (- (min (1+ x) x1) (max x x0)) 1.0))
                     do (if (and opaque (>= c 0.999))
                            (setf (aref px (+ x (* y w))) color)
                            (put canvas x y color c)))))))

;;; Anything else, from an inside test

(defun fill-inside (canvas x0 y0 x1 y1 inside color)
  "Fill the points of the box X0 Y0 X1 Y1 for which (INSIDE X Y) is true."
  (declare (type function inside) (type argb color))
  (multiple-value-bind (cx0 cy0 cx1 cy1) (clip-box canvas)
    (let ((px0 (max cx0 (floor x0))) (px1 (min cx1 (ceiling x1)))
          (py0 (max cy0 (floor y0))) (py1 (min cy1 (ceiling y1))))
      (loop for y from py0 below py1
            do (loop for x from px0 below px1
                     do (let* ((a (funcall inside (+ x 0.05) (+ y 0.05)))
                               (b (funcall inside (+ x 0.95) (+ y 0.05)))
                               (c (funcall inside (+ x 0.05) (+ y 0.95)))
                               (d (funcall inside (+ x 0.95) (+ y 0.95)))
                               (m (funcall inside (+ x 0.5) (+ y 0.5))))
                          (cond ((and a b c d m) (put canvas x y color 1.0))
                                ((or a b c d m)
                                 (let ((n 0))
                                   (dotimes (i 4)
                                     (dotimes (j 4)
                                       (when (funcall inside (+ x (* 0.25 i) 0.125)
                                                      (+ y (* 0.25 j) 0.125))
                                         (incf n))))
                                   (put canvas x y color (/ n 16.0)))))))))))

;;; Inside tests

(defun ellipse-test (cx cy rx ry)
  (let ((rx2 (max 1e-6 (* rx rx))) (ry2 (max 1e-6 (* ry ry))))
    (lambda (x y)
      (let ((dx (- x cx)) (dy (- y cy)))
        (<= (+ (/ (* dx dx) rx2) (/ (* dy dy) ry2)) 1.0)))))

(defun ring-test (cx cy rx ry thick)
  (let ((outer (ellipse-test cx cy (+ rx (/ thick 2)) (+ ry (/ thick 2))))
        (inner (ellipse-test cx cy (- rx (/ thick 2)) (- ry (/ thick 2)))))
    (lambda (x y) (and (funcall outer x y) (not (funcall inner x y))))))

(defun polygon-test (points)
  "Even-odd inside test for POINTS, a list of (X . Y)."
  (let ((v (coerce points 'vector)))
    (lambda (x y)
      (let ((inside nil) (n (length v)))
        (loop for i below n
              for (xi . yi) = (aref v i)
              for (xj . yj) = (aref v (mod (1- i) n))
              when (and (not (eq (> yi y) (> yj y)))
                        (< x (+ xi (/ (* (- xj xi) (- y yi)) (- yj yi)))))
                do (setf inside (not inside)))
        inside))))

(defun segment-distance2 (x y ax ay bx by)
  (let* ((dx (- bx ax)) (dy (- by ay))
         (len2 (+ (* dx dx) (* dy dy)))
         (u (if (zerop len2) 0 (max 0 (min 1 (/ (+ (* (- x ax) dx) (* (- y ay) dy)) len2)))))
         (px (+ ax (* u dx))) (py (+ ay (* u dy))))
    (+ (expt (- x px) 2) (expt (- y py) 2))))

(defun stroke-test (points closed thick)
  "Inside test for a THICK pen along POINTS (closed back to the start if
CLOSED)."
  (let ((segs (loop for (a b) on (if closed (append points (list (first points))) points)
                    while b collect (list (car a) (cdr a) (car b) (cdr b))))
        (r2 (expt (/ thick 2) 2)))
    (lambda (x y)
      (loop for (ax ay bx by) in segs
            thereis (<= (segment-distance2 x y ax ay bx by) r2)))))

(defun points-box (points pad)
  (values (- (reduce #'min points :key #'car) pad)
          (- (reduce #'min points :key #'cdr) pad)
          (+ (reduce #'max points :key #'car) pad)
          (+ (reduce #'max points :key #'cdr) pad)))

;;; Text

(defun draw-glyphs (canvas x y string pixel color)
  "Draw STRING in the bitmap font with its top-left at X Y, each font
pixel PIXEL canvas pixels square."
  (let ((glyphs *glyphs*))
    (declare (type (simple-array (unsigned-byte 8) (*)) glyphs))
    (loop for ch across string
          for gx from 0
          do (let* ((code (char-code ch))
                    (code (if (<= 32 code 126) code (char-code #\?)))
                    (base (* (- code 32) +glyph-height+)))
               (dotimes (row +glyph-height+)
                 (let ((bits (aref glyphs (+ base row))))
                   (unless (zerop bits)
                     (dotimes (col +glyph-width+)
                       (when (logbitp (- +glyph-width+ 1 col) bits)
                         (let ((px (+ x (* pixel (+ col (* gx +glyph-width+)))))
                               (py (+ y (* pixel row))))
                           (fill-box canvas px py (+ px pixel) (+ py pixel) color)))))))))))
