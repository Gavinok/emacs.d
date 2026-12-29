;;; sly-flymake-signals.el --- What conditions can this code let out?  -*- lexical-binding: t; -*-

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, lisp, tools

;;; Commentary:

;; Prototype.  Commands on top of what slynk-types says about conditions,
;; which comes with each of sly-flymake's checks:
;;
;;   `sly-flymake-signals-at-point'    what can come out of the form here
;;   `sly-flymake-wrap-handler-case'   wrap it in a HANDLER-CASE for the
;;                                     conditions you choose, each clause's
;;                                     body a typed hole
;;   `sly-flymake-wrap-restart'        wrap it in a HANDLER-BIND that recovers
;;                                     with a restart its code offers, such as
;;                                     dexador's `retry-request'
;;
;; You choose from the condition hierarchy, a section per library, parents
;; above their children: handle `http-request-failed' for any bad response or
;; just the one for a 404.  Choose several by putting commas between them.
;; The sections are standard completion metadata (`group-function'), shown by
;; Vertico, Icomplete and the *Completions* buffer (`completions-group').
;;
;; Nothing is bound.  Name the functions that should handle every error in
;; `sly-flymake-boundaries', usually in the file's own line:
;;   ;; -*- sly-flymake-boundaries: ("main"); -*-
;; and what they miss is a Flymake warning.  See `sly-flymake-signals' too.
;;
;; It can say that a condition may come out, never that none will: a function
;; is known only if it is in this buffer, in a buffer checked earlier whose
;; code is loaded, in a scanned library (`sly-flymake-scan-libraries'), or in
;; slynk-types:*known-signals*.
;;
;; Where refactor.el is installed, wrapping is also a `refactor-quickfix'.

;;; Code:

(require 'cl-lib)
(require 'sly-flymake)

(defun sly-flymake-signals--current ()
  "The sites of the last check, or an error if they no longer fit the buffer."
  (unless (eql sly-flymake--signals-tick (buffer-chars-modified-tick))
    (user-error (if sly-flymake--signals-tick
                    "Edited since the last check; try again after the next one"
                  "Not checked yet")))
  sly-flymake--signal-sites)

(defun sly-flymake-signals--site (beg end)
  "What the code between BEG and END lets out: (BEG END CONDITIONS MESSAGES
RESTARTS), RESTARTS an alist of condition -> list of (restart arguments-needed).
With BEG = END, that is the smallest form around it that lets something out;
otherwise everything inside the region.  Nil if nothing known does."
  (cl-flet ((start (site) (plist-get site :start))
            (end (site) (plist-get site :end)))
    (let* ((sites (sly-flymake-signals--current))
           (found (if (= beg end)
                      (let ((around (cl-remove-if-not
                                     (lambda (s) (and (<= (start s) beg) (< beg (end s)))) sites)))
                        (and around
                             (list (car (sort around (lambda (a b) (< (- (end a) (start a))
                                                                      (- (end b) (start b)))))))))
                    (cl-remove-if-not (lambda (s) (and (<= beg (start s)) (<= (end s) end))) sites)))
           ranked restarts)
      (when found
        (dolist (c (cl-loop for s in found append (plist-get s :conditions)))
          (let ((name (plist-get c :name)))
            (cl-pushnew (cons (plist-get c :rank) name) ranked :test #'equal)
            (setf (alist-get name restarts nil nil #'equal)
                  (seq-union (alist-get name restarts nil nil #'equal) (plist-get c :restarts)))))
        (list (if (= beg end) (start (car found)) beg)
              (if (= beg end) (end (car found)) end)
              ;; The Lisp ranks a condition before its supertypes, the order in
              ;; which HANDLER-CASE needs its clauses.
              (mapcar #'cdr (sort ranked (lambda (a b) (< (car a) (car b)))))
              (delete-dups (mapcar (lambda (s) (plist-get s :message)) found))
              restarts)))))

(defun sly-flymake-signals--bounds ()
  "The region without the blank space around it, or point twice."
  (if (not (use-region-p))
      (list (point) (point))
    (save-excursion
      ;; Both before moving: they go by where point is.
      (let ((beg (region-beginning)) (end (region-end)))
        (setq end (progn (goto-char end) (skip-chars-backward " \t\n") (point))
              beg (progn (goto-char beg) (skip-chars-forward " \t\n") (point)))
        (list (min beg end) end)))))

(defun sly-flymake-signals--one-form-p (beg end)
  "Is the text between BEG and END exactly one form?"
  (save-excursion
    (goto-char beg)
    (and (ignore-errors (forward-sexp) t) (= (point) end))))

;; A definition can't go inside a handler: that would guard defining the
;; function, not calling it.  Its body can.

(defun sly-flymake-signals--definition-p (pos)
  "Does a definition start at POS?"
  (save-excursion
    (goto-char pos)
    (let ((case-fold-search t))
      (or (looking-at-p (concat "(\\(?:[^][ \t\n():\"]+::?\\)?"
                                "def\\(?:un\\|method\\|macro\\|generic\\|var\\|parameter\\|constant\\|struct"
                                "\\|class\\|type\\|setf\\|package\\|ine-[^ \t\n()]+\\)[ \t\n()]"))
          ;; Someone's own, like DEFTEST; further in it could be a function.
          (and (zerop (car (syntax-ppss pos)))
               (looking-at-p "(\\(?:[^][ \t\n():\"]+::?\\)?def"))))))

(defun sly-flymake-signals--body (pos)
  "The bounds (BEG END) of the forms in the body of the definition at POS.
They start after the docstring and declarations.  Nil for a definition other
than a DEFUN or DEFMETHOD, or without a body."
  (save-excursion
    (goto-char pos)
    (when (let ((case-fold-search t))
            (looking-at "(\\(?:cl:\\)?\\(?:defun\\|\\(defmethod\\)\\)[ \t\n]"))
      (let ((method (match-beginning 1))
            (next (lambda () (forward-comment (buffer-size)) (not (memq (char-after) '(?\) nil)))))
            beg end)
        (ignore-errors
          (down-list) (forward-sexp 2)  ; the operator and the name
          (funcall next)
          (when method                  ; qualifiers
            (while (not (eq (char-after) ?\()) (forward-sexp) (funcall next)))
          (forward-sexp)                ; the lambda list
          (while (and (funcall next)
                      (or (looking-at-p "(\\(?:cl:\\)?declare[ \t\n()]")
                          ;; A string that comes last is the value.
                          (and (eq (char-after) ?\")
                               (save-excursion (forward-sexp) (funcall next)))))
            (forward-sexp))
          (setq beg (point))
          (while (funcall next) (forward-sexp) (setq end (point))))
        (and end (list beg end))))))

(defun sly-flymake-signals--header-at (pos)
  "Where the DEFUN or DEFMETHOD starts whose part before the body has POS."
  (save-excursion
    (let* ((starts (append (nth 9 (syntax-ppss pos))
                           (and (eq (char-after pos) ?\() (list pos))))
           (start (cl-find-if #'sly-flymake-signals--definition-p starts :from-end t))
           (body (and start (sly-flymake-signals--body start))))
      (and body (< pos (car body)) start))))

(defun sly-flymake-signals--wrap-site (beg end)
  "What to wrap for BEG and END: as `sly-flymake-signals--site', but the body
where that is a definition, or BEG = END is in the part before its body.
An error for a definition that has no body to wrap."
  (let* ((site (sly-flymake-signals--site beg end))
         (definition (cond ((and site (sly-flymake-signals--definition-p (car site))) (car site))
                           ((and (null site) (= beg end)) (sly-flymake-signals--header-at beg))))
         (body (and definition (sly-flymake-signals--body definition))))
    (cond (body (or (apply #'sly-flymake-signals--site body)
                    ;; Known only of the definition as a whole.
                    (and site (append body (nthcdr 2 site)))))
          (definition (user-error "This would wrap the definition itself; go to a form inside it"))
          ((and site (not (sly-flymake-signals--one-form-p (nth 0 site) (nth 1 site))))
           (user-error "Select exactly one form"))
          (t site))))

(defun sly-flymake-signals--indented (beg end by)
  "The text from BEG to END with its lines after the first BY columns further
right, except those that start inside a string."
  (save-excursion
    (goto-char beg)
    (let ((lines (list (buffer-substring-no-properties beg (min end (line-end-position))))))
      (while (and (zerop (forward-line 1)) (< (point) end))
        (push (concat (if (or (nth 3 (syntax-ppss)) (looking-at-p "$")) "" (make-string by ?\s))
                      (buffer-substring-no-properties (point) (min end (line-end-position))))
              lines))
      (string-join (nreverse lines) "\n"))))

(defvar sly-flymake-signals-retries 3
  "How often the code of `sly-flymake-wrap-restart' retries at most.")

(defun sly-flymake-signals--restart-edit (site restart)
  "The edit (BEG END NEWTEXT) that recovers from SITE's conditions by RESTART,
a list (NAME ARGUMENTS-NEEDED).
A restart that tries again gets a limit: what failed once may fail forever.
The condition goes on to the next handler after that, and whenever the
restart isn't there, since not every way to signal it need offer one."
  (pcase-let* ((`(,beg ,end ,conditions) site)
               (`(,name ,arguments) restart)
               (retry (string-match-p "retry\\|try-again" name))
               (type (if (cdr conditions) (format "(or %s)" (string-join conditions " ")) (car conditions)))
               (call (concat "(invoke-restart restart"
                             (apply #'concat (make-list arguments " _")) ")"))
               (pad (save-excursion (goto-char beg) (make-string (current-column) ?\s)))
               (lines `(,(format "(handler-bind ((%s" type)
                        "                (lambda (e)"
                        ,(format "                  (let ((restart (find-restart '%s e)))" name)
                        ,@(if retry
                              `("                    (when (and restart (plusp retries))"
                                "                      (decf retries)"
                                ,(concat "                      " call "))))"))
                            `(,(concat "                    (when restart " call "))))"))))))
    ;; Close the binding list, and nest it all in the LET that counts.
    (setcar (last lines) (concat (car (last lines)) ")"))
    (when retry
      (setq lines (cons (format "(let ((retries %d))" sly-flymake-signals-retries)
                        (mapcar (lambda (l) (concat "  " l)) lines))))
    (list beg end
          (concat (string-join lines (concat "\n" pad)) "\n"
                  pad (if retry "    " "  ")
                  (sly-flymake-signals--indented beg end (if retry 4 2))
                  (if retry "))" ")")))))

(defun sly-flymake-signals--wrap-edit (site)
  "The edit (BEG END NEWTEXT) that puts SITE in a HANDLER-CASE."
  (pcase-let ((`(,beg ,end ,conditions) site))
    (save-excursion
      (goto-char beg)
      (let ((pad (make-string (current-column) ?\s)))
        (list beg end
              (concat "(handler-case\n" pad "    "
                      ;; It takes one form; a body can have more.
                      (if (sly-flymake-signals--one-form-p beg end)
                          (sly-flymake-signals--indented beg end 4)
                        (concat "(progn\n" pad "      "
                                (sly-flymake-signals--indented beg end 6) ")"))
                      (mapconcat (lambda (c) (format "\n%s  (%s (e)\n%s    _)" pad c pad)) conditions "")
                      ")"))))))

;;;###autoload
(defun sly-flymake-signals-at-point ()
  "Say which conditions the form at point, or the region, can let out."
  (interactive)
  (let ((site (apply #'sly-flymake-signals--site (sly-flymake-signals--bounds))))
    (message "%s" (if site (string-join (nth 3 site) "; ")
                    "No condition known to come out of here"))))

;;;; Choosing

(defvar sly-flymake-signals-history nil "Conditions chosen before.")

(defun sly-flymake-signals--package ()
  "The Lisp package at point, as a string."
  (or (pcase (sly-flymake--backend)
        ('sly (sly-current-package))
        ('slime (slime-current-package)))
      (sly-flymake--initial-package)))

(defun sly-flymake-signals--operators (beg end)
  "Names of the functions called by the sites between BEG and END."
  (delete-dups
   (cl-loop for site in sly-flymake--signal-sites
            for b = (plist-get site :start) for e = (plist-get site :end)
            when (<= beg b e end)
            collect (save-excursion (goto-char b)
                                    (skip-chars-forward "(")
                                    (buffer-substring-no-properties
                                     (point) (progn (skip-chars-forward "^ \t\n()") (point)))))))

;; A tree of conditions, from the Lisp: property lists with a :name, its :depth,
;; :lastp when no sibling follows, :library, :parent, :documentation and
;; :specificity, every parent followed by its children.

(defun sly-flymake-signals--find (name tree)
  (cl-find name tree :key (lambda (c) (plist-get c :name)) :test #'equal))

(defun sly-flymake-signals--branches (tree)
  "Alist of each name in TREE -> the lines drawn before it."
  (let (more)                           ; per depth: does a sibling follow?
    (cl-loop for c in tree
             for depth = (plist-get c :depth) for lastp = (plist-get c :lastp)
             do (setq more (append (take depth more) (list (not lastp))))
             collect (cons (plist-get c :name)
                           (if (zerop depth) ""
                             (concat (mapconcat (lambda (m) (if m "│  " "   "))
                                                (take (1- depth) (cdr more)) "")
                                     (if lastp "└─ " "├─ ")))))))

(defun sly-flymake-signals--table (tree)
  "A completion table of TREE's names that shows it as a tree, by library."
  (let ((branches (sly-flymake-signals--branches tree))
        (names (sly-flymake--names tree)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata
            (category . sly-condition)
            ;; Sorted, it would be no tree.
            (display-sort-function . identity)
            (cycle-sort-function . identity)
            (group-function
             . ,(lambda (name transform) (if transform name (plist-get (sly-flymake-signals--find name tree) :library))))
            (affixation-function
             . ,(lambda (candidates)
                  (mapcar
                   (lambda (name)
                     (let* ((c (sly-flymake-signals--find name tree))
                            (parent (plist-get c :parent)) (doc (plist-get c :documentation)))
                       (list name
                             (propertize (or (cdr (assoc name branches)) "") 'face 'shadow)
                             ;; The parent too: narrowing may hide its line.
                             (propertize
                              (concat (and parent (concat "  < " parent))
                                      (cond ((equal name "error") "  any error, these included")
                                            (doc (concat "  " (truncate-string-to-width doc 60 nil nil t)))))
                              'face 'completions-annotations))))
                   candidates))))
        (complete-with-action action names string predicate)))))

(defun sly-flymake-signals--read (tree)
  "Ask which conditions in TREE to handle; return them, most specific first."
  (let* ((chosen (delete-dups
                  (completing-read-multiple "Handle (commas between several): "
                                            (sly-flymake-signals--table tree)
                                            nil t nil 'sly-flymake-signals-history)))
         (specificity (lambda (name) (plist-get (sly-flymake-signals--find name tree) :specificity))))
    (or (sort (delete "" chosen)
              (lambda (a b) (> (funcall specificity a) (funcall specificity b))))
        (user-error "Nothing chosen"))))

(defun sly-flymake-signals--choose (site function)
  "Ask which of SITE's conditions to handle, then call FUNCTION with SITE
holding only those.  It doesn't ask when there is only one."
  (pcase-let ((`(,beg ,end ,conditions) site)
              (buffer (current-buffer))
              (tick (buffer-chars-modified-tick)))
    (sly-flymake--eval-async
     (sly-flymake--remote-call "CONDITION-TREE" `(cl:quote ,conditions)
                               (sly-flymake-signals--package)
                               `(cl:quote ,(sly-flymake-signals--operators beg end)))
     (lambda (tree)
       ;; From a timer: this runs in the connection's process filter, where
       ;; asking something would hold up every other reply.
       (run-at-time
        0 nil
        (lambda ()
          (cond ((eq (car-safe tree) :failed) (message "%s" (cadr tree)))
                ((buffer-live-p buffer)
                 (with-current-buffer buffer
                   (let ((chosen (if (cdr tree) (sly-flymake-signals--read tree)
                                   (sly-flymake--names tree))))
                     (unless (eql tick (buffer-chars-modified-tick))
                       (user-error "Edited since; try again"))
                     (funcall function (list beg end chosen))
                     ;; Flymake waits for Emacs to become idle after an edit,
                     ;; and it already is: check now, not at the next key.
                     (when flymake-mode (flymake-start))))))))))))

;;;###autoload
(defun sly-flymake-wrap-handler-case ()
  "Wrap the form at point, or the region, in a HANDLER-CASE.
Asks which of the conditions known to come out of it to handle.  A clause's
body is `_', a typed hole for you to fill in.
For a whole DEFUN or DEFMETHOD, or point before its body, wrap the body."
  (interactive "*")
  (let ((site (apply #'sly-flymake-signals--wrap-site (sly-flymake-signals--bounds))))
    (unless site (user-error "No condition known to come out of here"))
    (sly-flymake-signals--choose site #'sly-flymake-signals--wrap)))

;;;; Restarts

(defun sly-flymake-signals--restarts (site)
  "The restarts that SITE's conditions can come with, as (NAME ARGUMENTS
CONDITION...), those for the most conditions first."
  (let (all)
    (dolist (name (nth 2 site))
      (dolist (restart (cdr (assoc name (nth 4 site))))
        (let ((entry (assoc (car restart) all)))
          (if entry (nconc entry (list name))
            (push (list (car restart) (cadr restart) name) all)))))
    (sort all (lambda (a b) (> (length a) (length b))))))

(defun sly-flymake-signals--read-restart (restarts)
  "Ask which of RESTARTS to recover with, unless there is only one."
  (if (null (cdr restarts)) (car restarts)
    (assoc (completing-read
            "Recover with the restart: "
            (lambda (string predicate action)
              (if (eq action 'metadata)
                  `(metadata
                    (category . sly-restart) (display-sort-function . identity)
                    (annotation-function
                     . ,(lambda (name)
                          (format "  for %s" (string-join (cddr (assoc name restarts)) ", ")))))
                (complete-with-action action (mapcar #'car restarts) string predicate)))
            nil t)
           restarts)))

(defun sly-flymake-signals--for-restart (site restart)
  "SITE with only the conditions that can come with RESTART."
  (list (nth 0 site) (nth 1 site) (cddr restart)))

;;;###autoload
(defun sly-flymake-wrap-restart ()
  "Make the form at point, or the region, recover by itself with a restart.
Asks which of the restarts set up by the code it calls to use, then for which
conditions.  Unlike a HANDLER-CASE this doesn't unwind: the code that failed
carries on, or tries again (at most `sly-flymake-signals-retries' times).
For a whole DEFUN or DEFMETHOD, or point before its body, wrap the body."
  (interactive "*")
  (let* ((site (or (apply #'sly-flymake-signals--wrap-site (sly-flymake-signals--bounds))
                   (user-error "No condition known to come out of here")))
         (restarts (or (sly-flymake-signals--restarts site)
                       (user-error "No restart known for what comes out of here"))))
    (let ((restart (sly-flymake-signals--read-restart restarts)))
      (sly-flymake-signals--choose
       (sly-flymake-signals--for-restart site restart)
       (lambda (site)
         (pcase-let ((`(,beg ,end ,new) (sly-flymake-signals--restart-edit site restart)))
           (goto-char beg)
           (delete-region beg end)
           (insert new)
           (goto-char beg)))))))

(defun sly-flymake-signals--wrap (site)
  "Wrap SITE, and go to the first clause's hole."
  (pcase-let ((`(,beg ,end ,new) (sly-flymake-signals--wrap-edit site)))
    (goto-char beg)
    (delete-region beg end)
    (insert new)
    ;; Backwards from the end: the form may have an "(e)" of its own.
    (dotimes (_ (length (nth 2 site)))
      (re-search-backward "^ *_" beg))
    (skip-chars-forward " ")))

;;;; refactor.el, when there is one (GNU ELPA, or Emacs's own)
;;
;; Its interface is new and may still change, so this is all that uses it.

(declare-function sly-current-package "ext:sly")
(declare-function slime-current-package "ext:slime")
(declare-function refactor-action "ext:refactor")
(declare-function refactor-file-edit "ext:refactor")
(declare-function refactor-kind-matches-p "ext:refactor" (kind filter))
(declare-function refactor-apply-changeset "ext:refactor" (operations &rest args))
(declare-function refactor-apply-text-edits "ext:refactor" (edits &rest args))
(defvar refactor-backend-functions)

(defun sly-flymake-signals-refactor-backend ()
  "For `refactor-backend-functions'."
  (and (bound-and-true-p sly-flymake-mode) 'sly-flymake))

(defun sly-flymake-signals--define-refactor-backend ()
  ;; Through `eval' so this file compiles without refactor.el.
  (eval
   '(progn
      (cl-defmethod refactor-backend-kinds ((_backend (eql 'sly-flymake))) '(quickfix))
      (cl-defmethod refactor-backend-actions ((_backend (eql 'sly-flymake)) beg end
                                              &key rkind &allow-other-keys)
        (when (refactor-kind-matches-p 'quickfix rkind)
          ;; refactor.el often passes the bounds of a word or diagnostic.
          (let ((site (ignore-errors
                        (or (and (< beg end) (sly-flymake-signals--one-form-p beg end)
                                 (sly-flymake-signals--wrap-site beg end))
                            (sly-flymake-signals--wrap-site beg beg)))))
            (when site
              (cons (make-instance 'refactor-action
                                   :title (if (cdr (nth 2 site))
                                              (format "Handle some of %d conditions..."
                                                      (length (nth 2 site)))
                                            (format "Handle %s" (car (nth 2 site))))
                                   :kind 'quickfix :backend 'sly-flymake
                                   :data (list (buffer-chars-modified-tick) site))
                    (mapcar (lambda (restart)
                              (make-instance 'refactor-action
                                             :title (if (cdddr restart)
                                                        (format "Recover with %s from..." (car restart))
                                                      (format "Recover with %s from %s"
                                                              (car restart) (nth 2 restart)))
                                             :kind 'quickfix :backend 'sly-flymake
                                             :data (list (buffer-chars-modified-tick)
                                                         (sly-flymake-signals--for-restart site restart)
                                                         restart)))
                            (sly-flymake-signals--restarts site)))))))
      (cl-defmethod refactor-backend-execute ((_backend (eql 'sly-flymake)) action)
        (pcase-let ((`(,tick ,site ,restart) (slot-value action 'data)))
          (unless (eql tick (buffer-chars-modified-tick))
            (user-error "Edited since; ask again"))
          (sly-flymake-signals--choose
           site
           (lambda (site)
             (let ((edits (list (if restart (sly-flymake-signals--restart-edit site restart)
                                  (sly-flymake-signals--wrap-edit site)))))
               (if buffer-file-name
                   (refactor-apply-changeset
                    (list (make-instance 'refactor-file-edit :file buffer-file-name :edits edits)))
                 (refactor-apply-text-edits edits))))))))
   t)
  (add-hook 'refactor-backend-functions #'sly-flymake-signals-refactor-backend))

(with-eval-after-load 'refactor (sly-flymake-signals--define-refactor-backend))

(provide 'sly-flymake-signals)
;;; sly-flymake-signals.el ends here
