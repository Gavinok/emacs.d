;;;; reader.lisp: read a buffer's text with source positions, with Eclector.
;;;;
;;;; Eclector's parse-result reader gives the range of every form, atoms
;;;; included, and lets the checker read without side effects:
;;;;  * symbols the image doesn't have are made uninterned (one per name and
;;;;    package), so nothing new is interned in the user's packages;
;;;;  * #. reads its form and stands in an unknown value, without running it;
;;;;  * #+ and #- are evaluated against *FEATURES* by Eclector;
;;;;  * after a read error Eclector's RECOVER restart carries on, so one typo
;;;;    doesn't hide the rest of the buffer.
;;;;
;;;; The cost: Eclector has its own readtable, so reader macros that the
;;;; user's image added to the host readtable aren't seen.

(in-package #:cl-types)

(defclass source-reader (eclector.parse-result:parse-result-client)
  ((package :initarg :package :accessor reader-package)
   (symbols :initform (make-hash-table :test 'equal) :reader reader-symbols
            :documentation "\"PACKAGE:NAME\" -> the uninterned symbol standing in for it.")))

(defstruct (node (:constructor make-node (expr source children))) expr source children)

(defmethod eclector.reader:state-value ((client source-reader) (aspect (eql '*package*)))
  (reader-package client))

(defmethod eclector.reader:state-value ((client source-reader) (aspect (eql '*read-eval*)))
  t) ; so #. reaches EVALUATE-EXPRESSION below, which runs nothing

(defmethod eclector.reader:evaluate-expression ((client source-reader) expression)
  (declare (ignore expression))
  '(%opaque))

(defmethod eclector.reader:interpret-symbol ((client source-reader) stream indicator name internp)
  (declare (ignore stream internp))
  (if (eq indicator :keyword)
      (intern name :keyword)
      (let ((package (if (eq indicator :current) (reader-package client) (find-package indicator))))
        (or (and package (find-symbol name package))
            (let ((key (format nil "~a:~a" (if package (package-name package) indicator) name)))
              (or (gethash key (reader-symbols client))
                  (setf (gethash key (reader-symbols client)) (stand-in name key))))))))

(defun stand-in (name key)
  "An uninterned symbol for NAME, remembering the PACKAGE:NAME it stands for,
so other reads of the same name can be matched to it (see STORE-KEY)."
  (let ((s (make-symbol name)))
    (setf (get s 'source-key) key)
    s))

(defmethod eclector.parse-result:make-expression-result
    ((client source-reader) expression children source)
  (make-node expression source (remove nil children)))

(defmethod eclector.parse-result:make-skipped-input-result
    ((client source-reader) stream reason children source)
  (declare (ignore stream reason children source))
  nil)

(defun note-node (node map)
  "Record NODE's cons and the sources of its elements in MAP:
cons -> (SOURCE . ELEMENT-SOURCES), ELEMENT-SOURCES in the cons's own order."
  (let ((expr (node-expr node)) (children (node-children node)))
    (when (and (consp expr) (not (gethash expr map)))
      (let ((left children) (element-sources '()))
        (loop for tail = expr then (cdr tail)
              while (consp tail)
              do (let ((child (find (car tail) left :key #'node-expr)))
                   (push (and child (node-source child)) element-sources)
                   (when child (setf left (remove child left :count 1)))))
        (setf (gethash expr map) (cons (node-source node) (nreverse element-sources)))))
    (dolist (c children) (note-node c map))))

(defun source-of (form map)
  "FORM's (START . END), if it is a cons the reader made."
  (car (gethash form map)))

(defun element-source (parent n map)
  "The (START . END) of element N of the cons PARENT."
  (nth n (cdr (gethash parent map))))

(defun resolve-package (name)
  (let ((s (string-trim " \"" (if (packagep name) (package-name name) (or name "")))))
    (when (and (> (length s) 1) (string= "#:" s :end2 2)) (setf s (subseq s 2)))
    (when (and (> (length s) 0) (char= (char s 0) #\:)) (setf s (subseq s 1)))
    (or (and (plusp (length s)) (or (find-package s) (find-package (string-upcase s))))
        (find-package "CL-USER"))))

(defun read-source (text &key (package "CL-USER") map)
  "Read TEXT's top-level forms. Returns (values ITEMS PROBLEMS MAP), where
ITEMS is a list of (FORM START END PACKAGE) with 0-based offsets, PROBLEMS a
list of (START END MESSAGE) for read errors, and MAP what NOTE-NODE records."
  (let* ((map (or map (make-hash-table :test 'eq)))
         (client (make-instance 'source-reader :package (resolve-package package)))
         (items '()) (problems '()))
    (with-input-from-string (s text)
      (handler-bind ((error (lambda (e)
                              (let ((r (find-restart 'eclector.reader:recover e)))
                                (when r
                                  (let ((p (min (max 0 (1- (file-position s))) (max 0 (1- (length text))))))
                                    (push (list p (1+ p) (format nil "Read error: ~a" e)) problems))
                                  (invoke-restart r))))))
        (loop
          (let ((node (handler-case (eclector.parse-result:read client s nil s)
                        (error (e)
                          (let ((p (max 0 (1- (file-position s)))))
                            (push (list p (1+ p) (format nil "Read error: ~a" e)) problems))
                          s))))
            (when (eq node s) (return))
            (when node
              (note-node node map)
              (let ((form (node-expr node)) (src (node-source node)))
                (push (list form (car src) (cdr src) (reader-package client)) items)
                (when (and (consp form) (eq (car form) 'in-package) (consp (cdr form)))
                  (let ((pkg (find-package (second form))))
                    (if pkg
                        (setf (reader-package client) pkg)
                        (progn
                          (push (list (car src) (cdr src)
                                      (format nil "Package ~a is not in the image; load its DEFPACKAGE to check the rest"
                                              (second form)))
                                problems)
                          (return)))))))))))
    ;; Kept with the map, so names the checker makes up (a DEFSTRUCT's
    ;; accessors) are the same symbols the reader made.
    (setf (gethash :symbols map) (reader-symbols client))
    (values (nreverse items) (nreverse problems) map)))

(defvar *reader-symbols* (make-hash-table :test 'equal))

(defun source-symbol (name package)
  "The symbol the reader would have read for NAME in PACKAGE, without interning."
  (or (find-symbol name package)
      (let ((key (format nil "~a:~a" (package-name package) name)))
        (or (gethash key *reader-symbols*)
            (setf (gethash key *reader-symbols*) (stand-in name key))))))
