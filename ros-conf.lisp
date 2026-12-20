#|
This is just the config I have roswell load before every repl
|#
(setq *print-case* :downcase)
(declaim (optimize (speed 3) (debug 3) (safety 0)))
(defun my/table (&rest key-and-value &key &allow-other-keys)
  (let ((new-table (make-hash-table)))
    (loop for (sym num) on key-and-value by #'cddr
          do (setf (gethash sym new-table) num))
    new-table))

(defmacro \ (args &body forms)
  `(function (lambda ,args ,@forms)))

(deftype seq-or-fn0 ()
  '(or sequence
    (function () t)))

(declaim (ftype (function ((function (&rest t) t)
                           seq-or-fn0
                           &rest seq-or-fn0)
                          list)
                fmap))
(require "asdf")
(defun my/add-to-local-project ()
  (pushnew (uiop:getcwd) asdf:*central-registry*))

