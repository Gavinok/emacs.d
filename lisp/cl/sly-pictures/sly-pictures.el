;;; sly-pictures.el --- Lisp values as pictures in the SLY REPL  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Keywords: languages, lisp, sly, images

;;; Commentary:

;; DrRacket-style pictures in SLY's REPL.  A REPL value whose class has a
;; PICTURE:DISPLAY-OBJECT method shows up as its picture, drawn by the Lisp
;; image (see picture's image.lisp: CIRCLE, BESIDE, ABOVE, OVERLAY and
;; friends), instead of its printed text.  The picture is still SLY's
;; result button, so RET, M-RET and the usual part commands work on it.
;;
;; Pictures stay live: after each REPL evaluation, C-c C-c, C-x C-e, load,
;; or redefinition of a DISPLAY-OBJECT / ON-CLICK / ON-KEY method, the Lisp
;; side re-renders the newest pictures and sends only the rectangles that
;; changed.  Older pictures freeze into plain images.
;;
;; This file is thin glue.  It never draws: it copies the pixels Lisp sends
;; into a canvas image (Emacs 31+, the master branch) and sends clicks and
;; keys back.  Without canvas support it falls back to whole PPM images
;; per update (slower, but any graphical Emacs).
;;
;; Setup:
;;
;;   (add-to-list 'load-path "/path/to/lisp/cl/")               ; sly-cl-forms
;;   (add-to-list 'load-path "/path/to/lisp/cl/sly-pictures/")
;;   (add-to-list 'sly-contribs 'sly-pictures 'append)   ; before M-x sly
;;
;; SLY loads it with its other contribs (it needs sly-mrepl, which SLY puts
;; on the load path then).  Each connection loads slynk-pictures.lisp as a
;; Slynk module; if the Lisp can't see or load that file (Docker, another
;; host), its REPL works as usual, without pictures.
;;
;; Bindings.  The only bindings this file makes are on the pictures
;; themselves (`sly-pictures-image-map', a text-property keymap, like
;; SLY's own buttons):
;;
;;   mouse-1  on-click on the object under the pointer, else inspect it
;;   mouse-3  copy the object under the pointer to the REPL
;;
;; Commands left unbound; suggested keys:
;;
;;   (define-key sly-mrepl-mode-map (kbd "C-c C-k") #'sly-pictures-interact)
;;   (define-key sly-mrepl-mode-map (kbd "C-c M-r") #'sly-pictures-refresh)
;;
;; `sly-pictures-interact' sends keys to the picture at point (PICTURE:ON-KEY)
;; until C-g; `sly-pictures-refresh' redraws all live pictures.

;;; Code:

(require 'sly)
(require 'cl-lib)
(require 'sly-cl-forms)

(defconst sly-pictures--lisp-file
  (expand-file-name "slynk-pictures.lisp"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The Lisp side; it loads the PICTURE library from the same directory.")

(define-sly-contrib sly-pictures
  "Lisp values as pictures in the SLY REPL."
  (:authors "Gavin Jaeger-Freeborn")
  (:sly-dependencies sly-mrepl)
  ;; No :slynk-dependencies: SLY would signal an error on connecting to a
  ;; Lisp that can't load the module.
  (:on-load
   (advice-add 'sly-mrepl--make-result-button :around #'sly-pictures--result-button)
   (add-hook 'sly-mrepl-hook #'sly-pictures--configure)
   (add-hook 'kill-emacs-hook #'sly-pictures--cleanup)
   (sly-cl-forms-contrib-hook #'sly-pictures--require-module))
  (:on-unload
   (advice-remove 'sly-mrepl--make-result-button #'sly-pictures--result-button)
   (remove-hook 'sly-mrepl-hook #'sly-pictures--configure)
   (remove-hook 'sly-connected-hook #'sly-pictures--require-module)))


(defgroup sly-pictures nil
  "Lisp values as pictures in the SLY REPL."
  :group 'sly)

(defcustom sly-pictures-backend 'auto
  "How pictures are shown.
`canvas' uses Emacs's canvas images (Emacs 31+) and changed rectangles;
`ppm' sends whole PPM images; `auto' picks `canvas' when available."
  :type '(choice (const auto) (const canvas) (const ppm)))

(defcustom sly-pictures-live-limit 16
  "How many of the newest pictures in a REPL stay live."
  :type 'integer)

(defvar sly-pictures-image-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'sly-pictures-click)
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-3] #'sly-pictures-copy-to-repl)
    (define-key map [down-mouse-3] #'ignore)
    ;; SLY's buttons turn mouse-1 into a "follow link" press; on a picture
    ;; a click means the shape under the pointer instead.
    (define-key map [follow-link] #'ignore)
    map)
  "Keymap on the text of each picture.")

(defun sly-pictures--canvas-p ()
  (pcase sly-pictures-backend
    ('canvas t)
    ('ppm nil)
    (_ (and (fboundp 'canvas-refresh) (image-type-available-p 'canvas)))))

;;; Per-picture state, in the REPL buffer

(cl-defstruct (sly-pictures--pic (:constructor sly-pictures--make-pic))
  id spec width height pixels file frozen)

(defvar-local sly-pictures--pics nil "Hash table ID -> `sly-pictures--pic'.")

(defun sly-pictures--table ()
  (or sly-pictures--pics
      (setq sly-pictures--pics (make-hash-table))))

(defvar sly-pictures--all-files nil "Pixel files to delete when Emacs exits.")

(defun sly-pictures--decode (b64)
  "A unibyte string from base64 B64."
  (base64-decode-string b64))

(defun sly-pictures--write (pic)
  (with-current-buffer (sly-pictures--pic-pixels pic)
    (let ((coding-system-for-write 'no-conversion))
      (write-region nil nil (sly-pictures--pic-file pic) nil 'silent))))

(defun sly-pictures--new (id w h format payload)
  "Make the picture for ID and return its image spec."
  (let ((pic (sly-pictures--make-pic :id id :width w :height h)))
    (if (eq format :argb)
        (let ((file (make-temp-file "sly-picture-" nil ".argb"))
              (buffer (generate-new-buffer (format " *sly-picture-%d*" id))))
          (push file sly-pictures--all-files)
          (with-current-buffer buffer
            (set-buffer-multibyte nil)
            (insert (sly-pictures--decode payload)))
          (setf (sly-pictures--pic-pixels pic) buffer
                (sly-pictures--pic-file pic) file)
          (sly-pictures--write pic)
          (setf (sly-pictures--pic-spec pic)
                (list 'image :type 'canvas
                      :id (intern (format "sly-picture-%s-%d"
                                          (sly-connection-name) id))
                      :data-width w :data-height h :file file)))
      (setf (sly-pictures--pic-spec pic)
            (create-image (sly-pictures--decode payload) 'pbm t)))
    (puthash id pic (sly-pictures--table))
    (sly-pictures--pic-spec pic)))

(defun sly-pictures--region (id)
  "Start and end of picture ID's text in this buffer, or nil."
  (let ((start (text-property-any (point-min) (point-max) 'sly-pictures-id id)))
    (when start
      (list start (or (next-single-property-change start 'sly-pictures-id)
                      (point-max))))))

(defun sly-pictures--set-display (id spec)
  (pcase (sly-pictures--region id)
    (`(,start ,end)
     (let ((inhibit-read-only t))
       (with-silent-modifications
         (put-text-property start end 'display spec))))))

(defun sly-pictures--patch (pic patches)
  (let ((stride (* 4 (sly-pictures--pic-width pic))))
    (with-current-buffer (sly-pictures--pic-pixels pic)
      (dolist (p patches)
        (pcase-let* ((`(,x ,y ,w ,h ,b64) p)
                     (bytes (sly-pictures--decode b64))
                     (rowlen (* 4 w)))
          (dotimes (r h)
            (goto-char (+ 1 (* (+ y r) stride) (* 4 x)))
            (delete-char rowlen)
            (insert (substring bytes (* r rowlen) (* (1+ r) rowlen))))))))
  (sly-pictures--write pic)
  (canvas-refresh (sly-pictures--pic-spec pic) 'reload-data))

(defun sly-pictures--full (pic w h format payload)
  (if (eq format :argb)
      (let ((spec (sly-pictures--pic-spec pic)))
        (with-current-buffer (sly-pictures--pic-pixels pic)
          (erase-buffer)
          (insert (sly-pictures--decode payload)))
        (sly-pictures--write pic)
        (setf (sly-pictures--pic-width pic) w (sly-pictures--pic-height pic) h)
        (plist-put (cdr spec) :data-width w)
        (plist-put (cdr spec) :data-height h)
        (canvas-refresh spec 'reload-data))
    (let ((spec (create-image (sly-pictures--decode payload) 'pbm t)))
      (setf (sly-pictures--pic-spec pic) spec)
      (sly-pictures--set-display (sly-pictures--pic-id pic) spec))))

(defun sly-pictures--freeze (pic)
  "Turn PIC into a plain image: its pixels move into the spec, its
buffer and file go away."
  (unless (sly-pictures--pic-frozen pic)
    (setf (sly-pictures--pic-frozen pic) t)
    (when (sly-pictures--pic-pixels pic)
      (let* ((old (sly-pictures--pic-spec pic))
             (data (with-current-buffer (sly-pictures--pic-pixels pic)
                     (buffer-string)))
             (spec (list 'image :type 'canvas
                         :id (intern (format "%s-frozen" (plist-get (cdr old) :id)))
                         :data-width (sly-pictures--pic-width pic)
                         :data-height (sly-pictures--pic-height pic)
                         :data data)))
        (kill-buffer (sly-pictures--pic-pixels pic))
        (ignore-errors (delete-file (sly-pictures--pic-file pic)))
        (setf (sly-pictures--pic-pixels pic) nil
              (sly-pictures--pic-spec pic) spec)
        (sly-pictures--set-display (sly-pictures--pic-id pic) spec)))))

(defun sly-pictures--message (id msg)
  "Handle MSG from Lisp about picture ID."
  (let ((pic (gethash id (sly-pictures--table))))
    (when (and pic (not (sly-pictures--pic-frozen pic)))
      (pcase msg
        (`(:patch ,patches) (sly-pictures--patch pic patches))
        (`(:full ,w ,h ,format ,payload) (sly-pictures--full pic w h format payload))
        (`(:freeze) (sly-pictures--freeze pic))))))

(sly-define-channel-method listener :pictures (id &rest msg)
  (with-current-buffer (sly-channel-get self 'buffer)
    (sly-pictures--message id msg)))

;;; Results

(defun sly-pictures--result-button (orig result idx)
  "Around advice for `sly-mrepl--make-result-button'."
  (let ((button (funcall orig result idx)))
    (pcase (nthcdr 3 result)
      (`(:picture ,id ,w ,h ,format ,payload)
       (let ((spec (sly-pictures--new id w h format payload))
             (keymap (make-composed-keymap
                      sly-pictures-image-map
                      (get-text-property 0 'keymap button))))
         (add-text-properties 0 (length button)
                              (list 'display spec 'sly-pictures-id id
                                    'keymap keymap 'follow-link nil
                                    'mouse-face nil 'help-echo nil)
                              button)
         button))
      (_ button))))

;;; Clicks and keys

(defun sly-pictures--at (event)
  "Picture ID and pixel X Y under mouse EVENT, or nil."
  (let* ((posn (event-start event))
         (id (and (posn-point posn)
                  (with-current-buffer (window-buffer (posn-window posn))
                    (get-text-property (posn-point posn) 'sly-pictures-id))))
         (xy (posn-object-x-y posn)))
    (and id xy (list id (car xy) (cdr xy)))))

(defun sly-pictures--live-p (id)
  (let ((pic (gethash id (sly-pictures--table))))
    (and pic (not (sly-pictures--pic-frozen pic)))))

(defun sly-pictures--with-object (event button then)
  (pcase (sly-pictures--at event)
    (`(,id ,x ,y)
     (with-current-buffer (window-buffer (posn-window (event-start event)))
       (if (not (sly-pictures--live-p id))
           (message "This picture is frozen; RET on it still works on the value.")
         (sly-eval-async `(slynk-pictures:click ,id ,x ,y ,button)
           (lambda (reply)
             (pcase reply
               (`(:object ,index ,label) (funcall then id index label))))))))))

(defun sly-pictures-click (event)
  "Click the picture: ON-CLICK on the object under the pointer, or inspect it."
  (interactive "e")
  (sly-pictures--with-object
   event :left
   (lambda (id index _label)
     (sly-inspect (format "(slynk-pictures:picked %d %d)" id index)))))

(defun sly-pictures-copy-to-repl (event)
  "Copy the object under the pointer in a picture to the REPL."
  (interactive "e")
  (let ((repl (current-buffer)))
    (sly-pictures--with-object
     event :right
     (lambda (id index _label)
       (with-current-buffer repl
         (sly-mrepl--save-and-copy-for-repl
          `(slynk-pictures:picked ,id ,index)
          :repl repl
          :before (format "Picked from a picture")))))))

(defun sly-pictures-interact ()
  "Send keys to the picture at point (PICTURE:ON-KEY) until \\[keyboard-quit]."
  (interactive)
  (let ((id (or (get-text-property (point) 'sly-pictures-id)
                (and (> (point) (point-min))
                     (get-text-property (1- (point)) 'sly-pictures-id))
                (user-error "No picture at point"))))
    (unless (sly-pictures--live-p id) (user-error "That picture is frozen"))
    (let (key)
      (while (not (memq (setq key (read-key "Keys go to the picture (C-g stops)"))
                        '(?\C-g)))
        (sly-eval-async `(slynk-pictures:key ,id ,(string-trim (single-key-description key) "<" ">")))))))

(defun sly-pictures-refresh ()
  "Redraw every live picture."
  (interactive)
  (unless (sly-pictures--loaded-p)
    (user-error "This Lisp hasn't loaded slynk-pictures"))
  (sly-eval-async '(picture:refresh)))

;;; Setup

(defun sly-pictures--color-hex (color)
  (let ((rgb (and color (color-values color))))
    (if rgb
        (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (ash c -8)) rgb))
      "#ffffff")))

(defun sly-pictures--loaded-p ()
  "Non-nil if this connection's Lisp has the slynk-pictures module."
  (member "SLYNK-PICTURES" (sly-lisp-modules)))

(defun sly-pictures--require-module ()
  "Load the Lisp side into this connection, if it can, and configure it."
  (sly-cl-forms-require (list sly-pictures--lisp-file) 'any-lisp)
  (sly-pictures--configure))

(defun sly-pictures--configure ()
  "Tell the Lisp how to send pictures, if it has the Lisp side."
  (when (sly-pictures--loaded-p)
    (sly-eval-async
        `(slynk-pictures:configure
          :background ,(sly-pictures--color-hex (face-background 'default nil t))
          :format ,(if (sly-pictures--canvas-p) :argb :ppm)
          :live-limit ,sly-pictures-live-limit))))

(defun sly-pictures--cleanup ()
  (dolist (f sly-pictures--all-files) (ignore-errors (delete-file f))))

(provide 'sly-pictures)
;;; sly-pictures.el ends here
