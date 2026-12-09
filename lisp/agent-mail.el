;;; agent-mail.el --- Maildir inbox delivery for agent-shell  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (agent-shell "0"))

;;; Commentary:

;; Lets ACP agents running in agent-shell message each other.  Agents
;; write messages with the `agent-mail' CLI into
;; `agent-mail-root'/<mailbox>/new/.  This file is the post office:
;; whenever a recipient shell is idle (not busy, not awaiting a
;; permission, and the user has not typed anything into its prompt),
;; pending messages are submitted to it as a single prompt.
;;
;; Mailbox names are derived from buffer names:
;;   "Copilot Agent @ vc-authn-oidc<2>"  ->  "copilot-vc-authn-oidc-2"
;; The mailbox "user" is you: messages to it land in `*agent-mail*'.
;;
;; Enable with (agent-mail-mode 1).

;;; Code:

(require 'agent-shell)
(require 'map)
(require 'seq)
(require 'subr-x)

(defgroup agent-mail nil
  "Inter-agent messaging for agent-shell."
  :group 'agent-shell)

(defcustom agent-mail-root (expand-file-name "~/.agent-mail")
  "Directory holding one maildir per agent."
  :type 'directory)

(defcustom agent-mail-poll-interval 3
  "Seconds between sweeps for undelivered mail."
  :type 'number)

(defcustom agent-mail-max-hops 12
  "Replies deeper than this in a thread are held instead of delivered.
Stops two agents from politely thanking each other forever."
  :type 'integer)

(defcustom agent-mail-user-mailbox "user"
  "Mailbox name that represents you."
  :type 'string)

(defvar agent-mail--timer nil)

;;; Naming

(defun agent-mail--slug (buffer)
  "Return the mailbox name for agent-shell BUFFER."
  (let* ((name (downcase (buffer-name buffer)))
         (name (replace-regexp-in-string " agent @ " "-" name))
         (name (replace-regexp-in-string "[^a-z0-9]+" "-" name)))
    (string-trim name "-+" "-+")))

(defun agent-mail--buffer-for (mailbox)
  "Return the live agent-shell buffer whose mailbox is MAILBOX."
  (seq-find (lambda (b) (equal (agent-mail--slug b) mailbox))
            (agent-shell-buffers)))

(defun agent-mail--process-id (buffer)
  "Return the pid of BUFFER's ACP agent process, or nil."
  (when-let* ((proc (map-elt (map-elt (buffer-local-value 'agent-shell--state buffer)
                                      :client)
                             :process))
              ((process-live-p proc)))
    (process-id proc)))

;;; Entry points for the CLI (via emacsclient)

(defun agent-mail-whoami (pids)
  "Return the mailbox of the agent-shell whose ACP process is in PIDS.
PIDS are the ancestors of the calling `agent-mail' command."
  (when-let* ((buffer (seq-find (lambda (b) (memq (agent-mail--process-id b) pids))
                                (agent-shell-buffers))))
    (agent-mail--slug buffer)))

(defun agent-mail-agents-string ()
  "Describe every live agent-shell mailbox, one per line."
  (mapconcat
   (lambda (b)
     (format "%-36s %-8s %s  (%s)"
             (agent-mail--slug b)
             (agent-shell-status :shell-buffer b)
             (abbreviate-file-name (buffer-local-value 'default-directory b))
             (buffer-name b)))
   (agent-shell-buffers) "\n"))

(defun agent-mail-poke (mailbox)
  "Try to deliver MAILBOX now.  Called by the CLI after each send."
  (run-at-time 0 nil #'agent-mail--deliver mailbox)
  t)

;;; Messages

(defun agent-mail--dir (mailbox sub)
  (expand-file-name (concat mailbox "/" sub) agent-mail-root))

(defun agent-mail--pending (mailbox)
  "Return new message files for MAILBOX, oldest first."
  (let ((dir (agent-mail--dir mailbox "new")))
    (when (file-directory-p dir)
      (sort (directory-files dir t "\\.md\\'") #'string<))))

(defun agent-mail--header (text key)
  "Return header KEY from message TEXT."
  (when (string-match (format "^%s: \\(.*\\)$" (regexp-quote key))
                      (car (split-string text "\n\n")))
    (match-string 1 text)))

(defun agent-mail--move (file mailbox sub)
  (let ((dir (agent-mail--dir mailbox sub)))
    (make-directory dir t)
    (rename-file file (expand-file-name (file-name-nondirectory file) dir) t)))

(defun agent-mail--read (file)
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun agent-mail--hold-runaways (mailbox files)
  "Move FILES over `agent-mail-max-hops' to held/ and return the rest."
  (seq-remove
   (lambda (file)
     (let ((text (agent-mail--read file)))
       (when (> (string-to-number (or (agent-mail--header text "Hops") "0"))
                agent-mail-max-hops)
         (agent-mail--move file mailbox "held")
         (message "agent-mail: held runaway thread %s -> %s (see %s)"
                  (agent-mail--header text "From") mailbox
                  (agent-mail--dir mailbox "held"))
         t)))
   files))

(defun agent-mail--format-prompt (mailbox texts)
  "Wrap message TEXTS for delivery to MAILBOX as one prompt."
  (concat
   (format "📬 agent-mail: %d message%s for you (your mailbox: %s)\n\n"
           (length texts) (if (cdr texts) "s" "") mailbox)
   (mapconcat (lambda (text) (concat "```agent-mail\n" (string-trim text) "\n```"))
              texts "\n\n")
   "\n\nThese are from other agents, not the user.  Follow the agent-mail skill: "
   "act on reasonable requests within your existing permissions, then answer each "
   "message with Expects-Reply: yes by running the `agent-mail reply <Message-Id>` "
   "shell command (not a built-in subagent or SendMessage tool).  Do not reply to "
   "pure acknowledgements."))

;;; Delivery

(defun agent-mail--deliverable-p (buffer)
  "Non-nil when BUFFER can take a prompt without disturbing anyone."
  (and (buffer-live-p buffer)
       (eq (agent-shell-status :shell-buffer buffer) 'ready)
       (with-current-buffer buffer
         (and (map-nested-elt agent-shell--state '(:session :id))
              (when-let* ((start (agent-shell--prompt-input-start)))
                ;; Never clobber something the user is typing.
                (string-blank-p (buffer-substring-no-properties start (point-max))))))))

(defun agent-mail--deliver-to-user (files)
  (with-current-buffer (get-buffer-create "*agent-mail*")
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (dolist (file files)
        (let ((text (agent-mail--read file)))
          (insert (string-trim text) "\n\n" (make-string 60 ?─) "\n\n")
          (message "agent-mail: message from %s: %s"
                   (agent-mail--header text "From")
                   (agent-mail--header text "Subject")))
        (agent-mail--move file agent-mail-user-mailbox "cur"))))
  (display-buffer "*agent-mail*"))

(defun agent-mail--deliver (mailbox)
  "Deliver pending mail for MAILBOX if its recipient is free."
  (when-let* ((files (agent-mail--hold-runaways mailbox (agent-mail--pending mailbox))))
    (if (equal mailbox agent-mail-user-mailbox)
        (agent-mail--deliver-to-user files)
      (when-let* ((buffer (agent-mail--buffer-for mailbox))
                  ((agent-mail--deliverable-p buffer)))
        (let ((texts (mapcar #'agent-mail--read files)))
          ;; Claim the files first so a concurrent sweep can't double-deliver.
          (dolist (file files) (agent-mail--move file mailbox "cur"))
          (with-current-buffer buffer
            (agent-shell-insert :text (agent-mail--format-prompt mailbox texts)
                                :submit t :no-focus t :shell-buffer buffer)))))))

(defun agent-mail--sweep ()
  (dolist (mailbox (cons agent-mail-user-mailbox
                         (mapcar #'agent-mail--slug (agent-shell-buffers))))
    (condition-case err
        (agent-mail--deliver mailbox)
      (error (message "agent-mail: delivery to %s failed: %S" mailbox err)))))

;;; Commands

(defun agent-mail--read-mailbox (prompt)
  (completing-read prompt (mapcar #'agent-mail--slug (agent-shell-buffers)) nil t))

;;;###autoload
(defun agent-mail-send (to subject body)
  "Send BODY with SUBJECT from you to agent mailbox TO."
  (interactive (list (agent-mail--read-mailbox "To agent: ")
                     (read-string "Subject: ")
                     (read-string "Message: ")))
  (let ((process-environment (cons (concat "AGENT_MAIL_ROOT=" agent-mail-root)
                                   process-environment)))
    (with-temp-buffer
      (insert body)
      (unless (zerop (call-process-region (point-min) (point-max) "agent-mail" t t nil
                                          "send" to "--from" agent-mail-user-mailbox
                                          "-s" subject))
        (error "agent-mail: %s" (string-trim (buffer-string))))
      (message "agent-mail: sent %s to %s" (string-trim (buffer-string)) to))))

;;;###autoload
(defun agent-mail-send-region (to start end)
  "Send the region from START to END to agent mailbox TO."
  (interactive (list (agent-mail--read-mailbox "Send region to agent: ")
                     (region-beginning) (region-end)))
  (agent-mail-send to (read-string "Subject: ")
                   (buffer-substring-no-properties start end)))

;;;###autoload
(defun agent-mail-browse (mailbox)
  "Open MAILBOX's maildir in Dired."
  (interactive (list (completing-read "Mailbox: " (directory-files agent-mail-root nil "^[^.]"))))
  (dired (expand-file-name mailbox agent-mail-root)))

;;;###autoload
(define-minor-mode agent-mail-mode
  "Deliver agent-mail messages into idle agent-shell buffers."
  :global t
  (when agent-mail--timer (cancel-timer agent-mail--timer))
  (setq agent-mail--timer
        (when agent-mail-mode
          (make-directory agent-mail-root t)
          (run-with-timer agent-mail-poll-interval agent-mail-poll-interval
                          #'agent-mail--sweep))))

(provide 'agent-mail)
;;; agent-mail.el ends here
