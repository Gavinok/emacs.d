;;;; protocol.lisp --- how any Lisp object becomes a picture.
;;;;
;;;; Define a DISPLAY-OBJECT method for your class and the REPL shows its
;;;; instances as pictures.  ON-CLICK and ON-KEY make them interactive.
;;;; REFRESH redraws the pictures already on screen; a front end sets
;;;; *REFRESH-FUNCTION* to do the work.

(in-package #:picture)

(defvar *refresh-function* nil
  "Called by REFRESH with the object to redraw, or NIL for every live
picture.  Set by a front end such as slynk-pictures.")

(defvar *redefinition-hook* nil
  "Functions called with no arguments after a method is added to or
removed from DISPLAY-OBJECT, ON-CLICK or ON-KEY.  Front ends redraw live
pictures from here, so redefining a method updates what is on screen.")

(defun refresh (&optional object)
  "Redraw the live pictures of OBJECT, or all live pictures.  Call it after
changing an object from code that the front end doesn't watch (another
thread, a timer)."
  (when *refresh-function* (funcall *refresh-function* object))
  object)

;;; On SBCL the protocol's generic functions are of a subclass that runs
;;; *REDEFINITION-HOOK* when their methods change.  Elsewhere they are
;;; plain generic functions and REFRESH (or the next REPL evaluation) does
;;; the redraw.

#+sbcl
(progn
  (defclass display-generic-function (standard-generic-function) ()
    (:metaclass sb-mop:funcallable-standard-class))
  (defun run-redefinition-hook ()
    (dolist (fn *redefinition-hook*)
      (ignore-errors (funcall fn))))
  (defmethod add-method :after ((gf display-generic-function) method)
    (declare (ignore method))
    (run-redefinition-hook))
  (defmethod remove-method :after ((gf display-generic-function) method)
    (declare (ignore method))
    (run-redefinition-hook)))

(defmacro define-display-function (name lambda-list &body options)
  `(defgeneric ,name ,lambda-list
     #+sbcl (:generic-function-class display-generic-function)
     ,@options))

(define-display-function display-object (object)
  (:documentation "An IMAGE that shows OBJECT, or NIL to print it as text.
Specialize this on your classes.  Images display themselves.")
  (:method ((object t)) nil)
  (:method ((object image)) object))

(define-display-function on-click (object root)
  (:documentation "Called when the user clicks the part of a picture
presenting OBJECT; ROOT is the object the whole picture shows.  Return true
to say the click was handled: the picture is then redrawn.  The default
returns NIL, and the front end opens OBJECT in the inspector.")
  (:method ((object t) root) (declare (ignore root)) nil))

(define-display-function on-key (object key)
  (:documentation "Called with a key the user sent to the picture of
OBJECT, as a keyword such as :LEFT, :SPACE or :A.  Return true to redraw.")
  (:method ((object t) key) (declare (ignore key)) nil))
