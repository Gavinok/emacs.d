;;;; demo.lisp --- things to try in the SLY REPL with sly-pictures on.
;;;;
;;;; Evaluate the forms one at a time at the REPL (or C-c C-c the class
;;;; definitions in this buffer and watch the pictures already on screen
;;;; change).

(defpackage #:picture-demo
  (:use #:cl #:picture))
(in-package #:picture-demo)

;;; 1. Images are values.  Type these at the REPL:
;;;
;;;   (circle 20 :solid :red)
;;;   (beside (circle 20 :solid :red) (square 40 :outline :blue) (triangle 40 :solid :green))
;;;   (above (text "Hello, SLY" 26 :black) (ellipse 120 30 :solid :purple))

(defun flag (&optional (w 150))
  "A flag built from smaller images."
  (let ((h (* 2/3 w)))
    (overlay (circle (/ h 4) :solid :red)
             (rectangle w h :solid :white)
             (rectangle w h :outline :gray))))

(defun target (n)
  "N rings, each presenting its own number: click one to inspect it."
  (apply #'overlay
         (loop for i from 1 to n
               collect (presented i (circle (* 12 i) :solid
                                            (if (oddp i) :red :white))))))

;;; 2. Your own classes draw themselves.

(defclass traffic-light ()
  ((state :initarg :state :initform :red :accessor state)))

(defun lamp (light colour)
  (pad (circle 16 (if (eq (state light) colour) :solid 60) colour) 3))

(defmethod display-object ((light traffic-light))
  (frame
   (pad (above/align :center
                     (lamp light :red) (lamp light :yellow) (lamp light :green))
        6 :dark-gray)))

;;; Click the light to step it: ON-CLICK returns true, so it is redrawn.
(defmethod on-click ((light traffic-light) root)
  (declare (ignore root))
  (setf (state light) (ecase (state light)
                        (:red :green) (:green :yellow) (:yellow :red)))
  t)

;;;   (defparameter *light* (make-instance 'traffic-light))
;;;   *light*
;;;   (setf (state *light*) :green)     ; the picture above changes too

;;; 3. A data structure whose parts you can click.

(defstruct (node (:constructor node (value &optional left right)))
  value left right)

(defun draw-tree (n)
  (if (null n)
      (blank 0 0)
      (let* ((label (presented n (overlay (text (node-value n) 13 :black)
                                          (circle 14 :solid :sky))))
             (kids (remove nil (list (node-left n) (node-right n)))))
        (if (null kids)
            label
            (above label
                   (blank 1 12)
                   (apply #'beside
                          (loop for k in kids
                                collect (pad (draw-tree k) 4))))))))

(defmethod display-object ((n node))
  (draw-tree n))

;;;   (defparameter *tree* (node 5 (node 3 (node 1) (node 4)) (node 8 nil (node 9))))
;;;   *tree*          ; mouse-1 on a node inspects that node, mouse-3 copies it
;;;   (setf (node-value (node-left *tree*)) 33)   ; the picture updates

;;; 4. Live: a thread moves a ball; WATCH redraws its picture 20 times a
;;;    second.  (This is the seed of a game loop.)

(defclass ball-world ()
  ((x :initform 20 :accessor x) (dx :initform 3 :accessor dx)))

(defmethod display-object ((w ball-world))
  (place-image (circle 10 :solid :blue) (x w) 30 (empty-scene 200 60)))

(defmethod on-key ((w ball-world) key)
  (case key
    (:left (setf (dx w) (- (abs (dx w)))) t)
    (:right (setf (dx w) (abs (dx w))) t)))

(defun run-ball (world &key (seconds 10))
  (funcall (find-symbol "SPAWN" "SLYNK-BACKEND")
   (lambda ()
     (loop repeat (* seconds 50)
           do (sleep 0.02)
              (incf (x world) (dx world))
              (when (or (< (x world) 10) (> (x world) 190))
                (setf (dx world) (- (dx world))))))
   :name "ball"))

;;;   (defparameter *world* (make-instance 'ball-world))
;;;   *world*
;;;   (slynk-pictures:watch *world* :interval 0.05)
;;;   (run-ball *world*)
;;;   ;; M-x sly-pictures-interact with point on the picture: left/right turn it
