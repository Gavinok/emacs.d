;;; buzz.el --- Collaborative workspace with channels  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Gavin Jaeger-Freeborn

;; Author: Gavin Jaeger-Freeborn
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: comm, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Buzz is an Emacs-native collaborative workspace where humans and AI
;; agents interact as equals in channels.  Built on native SQLite for
;; persistence, with agent-shell/ACP for agent integration.
;;
;; Inspired by block/buzz, but replacing external services with
;; Emacs-native equivalents: SQLite instead of Postgres+Redis, Emacs
;; buffers instead of Tauri/Flutter clients.

;;; Ideas:

;; I was thinking we could implement the following
;; - [x] Allow existing agent shells to join a session
;; - [ ] Allow the deletion of shells
;; - [ ] Allow the use of gptel?
;; - [ ] reuse irc backend?
;; - [ ] for readability print as:
;; Name time
;; <response-here>
;; - [ ] reuse agent-shell and shell makers markdown rendering
;;; Code:

(require 'cl-lib)

;;;; Domain Types

(cl-deftype buzz-event-kind ()
  "Valid event kinds for buzz events."
  '(member message join leave topic reaction))

(cl-deftype buzz-participant-kind ()
  "Valid participant kinds."
  '(member human agent))

;;;; Customization

(defgroup buzz nil
  "Collaborative workspace with channels."
  :group 'tools
  :prefix "buzz-")

(defcustom buzz-database-file (locate-user-emacs-file "buzz.db")
  "Path to the buzz SQLite database file."
  :type 'file
  :group 'buzz)

(defcustom buzz-user-name (user-login-name)
  "Display name for the current human user."
  :type 'string
  :group 'buzz)

(defcustom buzz-default-history-count 100
  "Number of messages to load when opening a channel."
  :type 'natnum
  :group 'buzz)

(defcustom buzz-poll-interval 2
  "Seconds between polling the database for new events."
  :type 'number
  :group 'buzz)

(defcustom buzz-timestamp-format "%Y-%m-%d %H:%M"
  "Format string for displaying message timestamps."
  :type 'string
  :group 'buzz)

(defcustom buzz-broadcast-policy 'all
  "How to dispatch messages without @mentions in multi-agent channels.
`all'     - send to all agents (current behavior).
`primary' - send to first-invited agent only.
`none'    - require explicit @mention."
  :type '(choice (const :tag "All agents" all)
                 (const :tag "Primary agent only" primary)
                 (const :tag "Require @mention" none))
  :group 'buzz)

(defcustom buzz-max-dispatch-depth 2
  "Maximum agent-to-agent dispatch chain depth.
0 = human message triggers agents, 1 = agent response dispatches to
mentioned agent, 2 = that agent can dispatch once more, then STOP.
Human must re-engage to continue."
  :type 'natnum
  :group 'buzz)

(defcustom buzz-worktree-directory
  (expand-file-name "buzz-worktrees"
                    (or (getenv "XDG_CACHE_HOME")
                        (expand-file-name "~/.cache")))
  "Directory where per-agent git worktrees are created.
Each agent in a branch channel gets its own worktree under this path."
  :type 'directory
  :group 'buzz)

;;;; Internal State

(defvar buzz--db nil
  "The active SQLite database handle.")

;;;; Data Structures

(cl-defstruct (buzz-participant (:constructor buzz--make-participant)
                                (:copier nil))
  "A channel participant (human or agent)."
  (id nil :type string :read-only t)
  (display-name nil :type string :read-only t)
  (kind 'human :type symbol :read-only t)
  (agent-config nil :read-only t)
  (created-at nil :type number :read-only t))

(defun buzz-participant-create (&rest args)
  "Create a `buzz-participant' with validation.
ARGS are keyword arguments: :id, :display-name, :kind, :agent-config, :created-at."
  (let ((p (apply #'buzz--make-participant args)))
    (cl-check-type (buzz-participant-id p) string)
    (cl-check-type (buzz-participant-display-name p) string)
    (cl-check-type (buzz-participant-kind p) buzz-participant-kind)
    (cl-check-type (buzz-participant-created-at p) number)
    p))

(cl-defstruct (buzz-event (:constructor buzz--make-event)
                          (:copier nil))
  "An event in the buzz event store."
  (id nil :type (or null integer))
  (channel nil :type string)
  (kind nil :type symbol)
  (author nil :type string)
  (body nil :type (or null string))
  (parent-id nil :type (or null integer))
  (timestamp nil :type number)
  (signature nil :type (or null string)))

(defun buzz-event-create (&rest args)
  "Create a `buzz-event' with validation.
ARGS are keyword arguments: :id, :channel, :kind, :author, :body,
:parent-id, :timestamp, :signature."
  (let ((e (apply #'buzz--make-event args)))
    (cl-check-type (buzz-event-channel e) string)
    (cl-check-type (buzz-event-kind e) buzz-event-kind)
    (cl-check-type (buzz-event-author e) string)
    (cl-check-type (buzz-event-timestamp e) number)
    (cl-assert (not (string-empty-p (buzz-event-channel e))) nil
               "Event channel must be non-empty")
    (cl-assert (not (string-empty-p (buzz-event-author e))) nil
               "Event author must be non-empty")
    (when (buzz-event-id e)
      (cl-check-type (buzz-event-id e) integer))
    (when (buzz-event-parent-id e)
      (cl-check-type (buzz-event-parent-id e) integer))
    (when (buzz-event-body e)
      (cl-check-type (buzz-event-body e) string))
    (when (buzz-event-signature e)
      (cl-check-type (buzz-event-signature e) string))
    e))

(cl-defstruct (buzz-channel (:constructor buzz--make-channel)
                            (:copier nil))
  "A buzz channel."
  (name nil :type string :read-only t)
  (topic "" :type string)
  (buffer nil :type (or null buffer))
  (project-root nil :type (or null string))
  (branch nil :type (or null string))
  (participants nil :type list))

(defun buzz-channel-create (&rest args)
  "Create a `buzz-channel' with validation.
ARGS are keyword arguments: :name, :topic, :buffer, :project-root,
:branch, :participants."
  (let ((c (apply #'buzz--make-channel args)))
    (cl-check-type (buzz-channel-name c) string)
    (cl-assert (not (string-empty-p (buzz-channel-name c))) nil
               "Channel name must be non-empty")
    (cl-check-type (buzz-channel-topic c) string)
    (when (buzz-channel-buffer c)
      (cl-check-type (buzz-channel-buffer c) buffer))
    (when (buzz-channel-project-root c)
      (cl-check-type (buzz-channel-project-root c) string))
    (when (buzz-channel-branch c)
      (cl-check-type (buzz-channel-branch c) string))
    (cl-check-type (buzz-channel-participants c) list)
    (dolist (p (buzz-channel-participants c))
      (cl-check-type p buzz-participant))
    c))

;;;; Faces

(defface buzz-author-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for message author names."
  :group 'buzz)

(defface buzz-self-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for current user's name in messages."
  :group 'buzz)

(defface buzz-agent-face
  '((t :inherit font-lock-type-face :weight bold))
  "Face for agent author names."
  :group 'buzz)

(defface buzz-timestamp-face
  '((t :inherit font-lock-comment-face))
  "Face for message timestamps."
  :group 'buzz)

(defface buzz-system-face
  '((t :inherit font-lock-comment-face :slant italic))
  "Face for system events (join, leave, topic)."
  :group 'buzz)

(defface buzz-separator-face
  '((t :inherit font-lock-comment-delimiter-face))
  "Face for input separator line."
  :group 'buzz)

(defface buzz-permission-face
  '((t :inherit (warning)))
  "Face for permission request events."
  :group 'buzz)

;;;; Identity

(defun buzz-current-participant ()
  "Return a `buzz-participant' for the current user."
  (buzz-participant-create
   :id buzz-user-name
   :display-name buzz-user-name
   :kind 'human
   :created-at (float-time)))

;;;; SQLite Schema & Database

(defconst buzz--schema-statements
  '("CREATE TABLE IF NOT EXISTS events (
  id        INTEGER PRIMARY KEY AUTOINCREMENT,
  channel   TEXT    NOT NULL,
  kind      TEXT    NOT NULL,
  author    TEXT    NOT NULL,
  body      TEXT,
  parent_id INTEGER REFERENCES events(id),
  timestamp REAL    NOT NULL,
  signature TEXT)"

    "CREATE INDEX IF NOT EXISTS idx_events_channel
  ON events(channel, timestamp)"

    "CREATE INDEX IF NOT EXISTS idx_events_author
  ON events(author)"

    "CREATE VIRTUAL TABLE IF NOT EXISTS events_fts USING fts5(
  body, content='events', content_rowid='id')"

    "CREATE TRIGGER IF NOT EXISTS events_ai AFTER INSERT ON events BEGIN
  INSERT INTO events_fts(rowid, body) VALUES (new.id, new.body);
END"

    "CREATE TABLE IF NOT EXISTS channels (
  name       TEXT PRIMARY KEY,
  topic      TEXT DEFAULT '',
  project_root TEXT,
  branch     TEXT,
  created_at REAL NOT NULL)"

    "CREATE TABLE IF NOT EXISTS channel_participants (
  channel        TEXT NOT NULL REFERENCES channels(name),
  participant_id TEXT NOT NULL,
  display_name   TEXT NOT NULL,
  kind           TEXT NOT NULL DEFAULT 'human',
  joined_at      REAL NOT NULL,
  PRIMARY KEY (channel, participant_id))")
  "SQL statements to initialize the buzz database schema.")

(defun buzz--assert-db (db)
  "Assert that DB is a live sqlite handle."
  (cl-assert (sqlitep db) nil "Expected a sqlite handle, got %S" db))

(defun buzz-db-open (&optional file)
  "Open the buzz SQLite database at FILE.
FILE defaults to `buzz-database-file'.  Stores handle in `buzz--db'
and returns it."
  (let ((path (or file buzz-database-file)))
    (cl-check-type path string)
    (setq buzz--db (sqlite-open path))
    (buzz--assert-db buzz--db)
    ;; Enable WAL mode for concurrent readers
    (sqlite-execute buzz--db "PRAGMA journal_mode=WAL")
    (sqlite-execute buzz--db "PRAGMA foreign_keys=ON")
    buzz--db))

(defun buzz-db-close ()
  "Close the buzz database if open."
  (when (and buzz--db (sqlitep buzz--db))
    (sqlite-close buzz--db)
    (setq buzz--db nil)))

(defun buzz-db-init (db)
  "Initialize DB with the buzz schema.
Creates tables, indexes, FTS virtual table, and triggers."
  (buzz--assert-db db)
  (dolist (stmt buzz--schema-statements)
    (sqlite-execute db stmt)))

;;;; Event Store

(defun buzz-db-insert-event (db event)
  "Insert buzz-event EVENT into DB.
Returns the new row id."
  (buzz--assert-db db)
  (cl-check-type event buzz-event)
  (cl-assert (buzz-event-channel event) nil "Event must have a channel")
  (cl-assert (buzz-event-author event) nil "Event must have an author")
  (cl-check-type (buzz-event-kind event) buzz-event-kind)
  (sqlite-execute db
                  "INSERT INTO events (channel, kind, author, body, parent_id, timestamp, signature)
VALUES (?, ?, ?, ?, ?, ?, ?)"
                  (list (buzz-event-channel event)
                        (symbol-name (buzz-event-kind event))
                        (buzz-event-author event)
                        (buzz-event-body event)
                        (buzz-event-parent-id event)
                        (buzz-event-timestamp event)
                        (buzz-event-signature event)))
  (caar (sqlite-select db "SELECT last_insert_rowid()")))

(defun buzz--row-to-event (row)
  "Convert a database ROW (list) to a `buzz-event'.
ROW is (id channel kind author body parent_id timestamp signature)."
  (cl-assert (= (length row) 8) nil
             "Expected 8 columns in event row, got %d" (length row))
  (buzz-event-create
   :id (nth 0 row)
   :channel (nth 1 row)
   :kind (intern (nth 2 row))
   :author (nth 3 row)
   :body (nth 4 row)
   :parent-id (nth 5 row)
   :timestamp (nth 6 row)
   :signature (nth 7 row)))

(defun buzz-db-get-events (db channel &optional limit offset)
  "Retrieve events for CHANNEL from DB.
Returns list of `buzz-event' structs ordered by timestamp ascending.
LIMIT defaults to `buzz-default-history-count'.  OFFSET defaults to 0."
  (buzz--assert-db db)
  (cl-check-type channel string)
  (let* ((lim (or limit buzz-default-history-count))
         (off (or offset 0)))
    (cl-check-type lim integer)
    (cl-check-type off integer)
    (let ((rows (sqlite-select db
                               "SELECT id, channel, kind, author, body, parent_id, timestamp, signature
FROM events WHERE channel = ? ORDER BY timestamp ASC LIMIT ? OFFSET ?"
                               (list channel lim off))))
      (mapcar #'buzz--row-to-event rows))))

(defun buzz-db-get-events-after (db channel after-id)
  "Retrieve events for CHANNEL with id > AFTER-ID.
Returns list of `buzz-event' structs ordered by timestamp ascending."
  (buzz--assert-db db)
  (cl-check-type channel string)
  (cl-check-type after-id integer)
  (let ((rows (sqlite-select db
                             "SELECT id, channel, kind, author, body, parent_id, timestamp, signature
FROM events WHERE channel = ? AND id > ? ORDER BY timestamp ASC"
                             (list channel after-id))))
    (mapcar #'buzz--row-to-event rows)))

(defun buzz-db-search (db query &optional channel)
  "Full-text search for QUERY across events in DB.
Optionally restrict results to CHANNEL.
Returns list of `buzz-event' structs."
  (buzz--assert-db db)
  (cl-check-type query string)
  (cl-assert (not (string-empty-p query)) nil "Search query must be non-empty")
  (when channel
    (cl-check-type channel string))
  (let ((rows (if channel
                  (sqlite-select db
                                 "SELECT e.id, e.channel, e.kind, e.author, e.body,
       e.parent_id, e.timestamp, e.signature
FROM events_fts f JOIN events e ON f.rowid = e.id
WHERE events_fts MATCH ? AND e.channel = ?
ORDER BY e.timestamp DESC"
                                 (list query channel))
                (sqlite-select db
                               "SELECT e.id, e.channel, e.kind, e.author, e.body,
       e.parent_id, e.timestamp, e.signature
FROM events_fts f JOIN events e ON f.rowid = e.id
WHERE events_fts MATCH ?
ORDER BY e.timestamp DESC"
                               (list query)))))
    (mapcar #'buzz--row-to-event rows)))

;;;; Channel Database Operations

(defun buzz-db-create-channel (db name &optional topic project-root branch)
  "Create a new channel with NAME in DB.
Optional TOPIC, PROJECT-ROOT, and BRANCH metadata."
  (buzz--assert-db db)
  (cl-check-type name string)
  (cl-assert (not (string-empty-p name)) nil "Channel name must be non-empty")
  (when topic (cl-check-type topic string))
  (when project-root (cl-check-type project-root string))
  (when branch (cl-check-type branch string))
  (sqlite-execute db
                  "INSERT INTO channels (name, topic, project_root, branch, created_at)
VALUES (?, ?, ?, ?, ?)"
                  (list name
                        (or topic "")
                        project-root
                        branch
                        (float-time))))

(defun buzz-db-list-channels (db)
  "Return list of channel name strings from DB."
  (buzz--assert-db db)
  (mapcar #'car (sqlite-select db "SELECT name FROM channels ORDER BY name")))

(defun buzz-db-get-channel (db name)
  "Retrieve channel metadata for NAME from DB.
Returns a `buzz-channel' struct or nil."
  (buzz--assert-db db)
  (cl-check-type name string)
  (let ((row (car (sqlite-select db
                                 "SELECT name, topic, project_root, branch
FROM channels WHERE name = ?"
                                 (list name)))))
    (when row
      (buzz-channel-create
       :name (nth 0 row)
       :topic (or (nth 1 row) "")
       :project-root (nth 2 row)
       :branch (nth 3 row)))))

(defun buzz-db-add-participant (db channel-name participant)
  "Add PARTICIPANT to channel CHANNEL-NAME in DB."
  (buzz--assert-db db)
  (cl-check-type channel-name string)
  (cl-check-type participant buzz-participant)
  (sqlite-execute db
                  "INSERT OR IGNORE INTO channel_participants
(channel, participant_id, display_name, kind, joined_at)
VALUES (?, ?, ?, ?, ?)"
                  (list channel-name
                        (buzz-participant-id participant)
                        (buzz-participant-display-name participant)
                        (symbol-name (buzz-participant-kind participant))
                        (buzz-participant-created-at participant))))

(defun buzz-db-get-participants (db channel-name)
  "Return list of `buzz-participant' structs for CHANNEL-NAME from DB."
  (buzz--assert-db db)
  (cl-check-type channel-name string)
  (let ((rows (sqlite-select db
                             "SELECT participant_id, display_name, kind, joined_at
FROM channel_participants WHERE channel = ?"
                             (list channel-name))))
    (mapcar (lambda (row)
              (buzz-participant-create
               :id (nth 0 row)
               :display-name (nth 1 row)
               :kind (intern (nth 2 row))
               :created-at (nth 3 row)))
            rows)))

(defun buzz-db-update-channel-topic (db channel-name topic)
  "Update TOPIC for channel CHANNEL-NAME in DB."
  (buzz--assert-db db)
  (cl-check-type channel-name string)
  (cl-check-type topic string)
  (sqlite-execute db "UPDATE channels SET topic = ? WHERE name = ?"
                  (list topic channel-name)))

;;;; Agent Link Keymap

(defvar buzz-agent-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'buzz-follow-link-at-click)
    (define-key map (kbd "RET") #'buzz-follow-link-at-point)
    map)
  "Keymap active on agent message text in buzz buffers.")

;;;; Message Rendering

(defun buzz--format-timestamp (timestamp)
  "Format TIMESTAMP (a float-time number) for display."
  (cl-check-type timestamp number)
  (propertize (format-time-string buzz-timestamp-format
                                  (seconds-to-time timestamp))
              'face 'buzz-timestamp-face
              'read-only t))

(defun buzz--find-agent-session (author)
  "Find active agent session for AUTHOR in current buffer, or nil."
  (cl-find-if (lambda (s)
                (string= (buzz-participant-id
                          (buzz-agent-session-participant s))
                         author))
              buzz--agents))

(defun buzz--author-face (author)
  "Return appropriate face for AUTHOR string."
  (cl-check-type author string)
  (cond
   ((string= author buzz-user-name) 'buzz-self-face)
   ((buzz--find-agent-session author) 'buzz-agent-face)
   (t 'buzz-author-face)))

(defun buzz--render-message (event)
  "Render a message EVENT into a formatted string.
Returns string with text properties applied.
If AUTHOR matches an active agent session, adds `buzz-agent-shell-buffer'
text property to the author name and message body, enabling navigation
to the agent's shell buffer via `buzz-follow-link-at-point'."
  (cl-check-type event buzz-event)
  (cl-assert (eq (buzz-event-kind event) 'message) nil
             "Expected message event, got %s" (buzz-event-kind event))
  (let* ((agent-session (buzz--find-agent-session (buzz-event-author event)))
         (shell-buf (when agent-session
                      (buzz-agent-session-shell-buffer agent-session)))
         (ts (buzz--format-timestamp (buzz-event-timestamp event)))
         (author (propertize (buzz-event-author event)
                             'face (buzz--author-face (buzz-event-author event))))
         (body (or (buzz-event-body event) "")))
    (when shell-buf
      (let ((link-props (list 'buzz-agent-shell-buffer shell-buf
                              'mouse-face 'highlight
                              'pointer 'hand
                              'help-echo (format "mouse-1/RET: open %s shell"
                                                 (buzz-event-author event))
                              'keymap buzz-agent-link-map)))
        (setq author (apply #'propertize author link-props))
        (setq body (with-temp-buffer
                     (insert (apply #'propertize body link-props))
                     (agent-shell-markdown-replace-markup)
                     (buffer-string)))))
    (format "<%s> %s\n %s\n" author ts body)))

(defun buzz--render-system-event (event)
  "Render a system EVENT (join/leave/topic) into a formatted string."
  (cl-check-type event buzz-event)
  (let ((ts (buzz--format-timestamp (buzz-event-timestamp event)))
        (kind (buzz-event-kind event))
        (author (buzz-event-author event)))
    (propertize
     (format "%s *** %s %s\n"
             ts
             author
             (pcase kind
               ('join "has joined")
               ('leave "has left")
               ('topic (format "set topic: %s" (or (buzz-event-body event) "")))
               (_ (format "(%s)" kind))))
     'face 'buzz-system-face)))

(defun buzz-render-event (event)
  "Render buzz-event EVENT into a formatted string.
Dispatches on event kind to appropriate renderer."
  (cl-check-type event buzz-event)
  (pcase (buzz-event-kind event)
    ('message (buzz--render-message event))
    ((or 'join 'leave 'topic 'reaction)
     (buzz--render-system-event event))
    (kind (error "Unknown event kind: %s" kind))))

(defun buzz--render-permission-event (agent-name title shell-buffer timestamp)
  "Render a permission request from AGENT-NAME with TITLE.
SHELL-BUFFER is the agent's shell buffer for navigation.
TIMESTAMP is float-time."
  (let* ((ts (buzz--format-timestamp timestamp))
         (desc (format "%s requests permission: %s" agent-name (or title "unknown")))
         (link-props (list 'buzz-agent-shell-buffer shell-buffer
                           'mouse-face 'highlight
                           'pointer 'hand
                           'help-echo "mouse-1/RET: review permission in agent shell"
                           'keymap buzz-agent-link-map)))
    (concat ts " "
            (apply #'propertize
                   (format "*** %s" desc)
                   'face 'buzz-permission-face
                   'read-only t
                   link-props)
            "\n")))

(defun buzz--insert-permission-event (agent-name title shell-buffer)
  "Insert a permission notification into the buzz buffer.
AGENT-NAME is the requesting agent, TITLE describes the permission,
SHELL-BUFFER is the target for navigation."
  (buzz--assert-buzz-mode)
  (let ((inhibit-read-only t))
    (save-excursion
      (let ((sep-pos (buzz--find-separator)))
        (cl-assert sep-pos nil "No separator found in buzz buffer")
        (goto-char sep-pos)
        (insert (buzz--render-permission-event
                 agent-name title shell-buffer (float-time)))))))

(defun buzz--insert-system-event (author text)
  "Insert a system notification into the buzz buffer.
AUTHOR is the participant name, TEXT is the status message."
  (buzz--assert-buzz-mode)
  (let* ((inhibit-read-only t)
         (ts (buzz--format-timestamp (float-time)))
         (msg (propertize (format "%s *** %s %s\n" ts author text)
                          'face 'buzz-system-face
                          'read-only t)))
    (save-excursion
      (let ((sep-pos (buzz--find-separator)))
        (cl-assert sep-pos nil "No separator found in buzz buffer")
        (goto-char sep-pos)
        (insert msg)))))

(defun buzz--render-separator ()
  "Return separator line string."
  (propertize (concat "\n" (make-string 40 ?─) "\n")
              'face 'buzz-separator-face
              'buzz-separator t))

;;;; Major Mode

(defvar-local buzz--channel-name nil
  "Name of the channel displayed in this buffer.")

(defvar-local buzz--input-marker nil
  "Marker at the start of the input area.")

(defvar-local buzz--last-event-id 0
  "ID of the last event rendered in this buffer.")

(defvar-local buzz--poll-timer nil
  "Timer for polling new events in this buffer.")

(defvar-local buzz--agents nil
  "List of active `buzz-agent-session' in this channel.")

(defvar-local buzz--dispatch-depth 0
  "Current depth in the agent dispatch chain.
Reset to 0 when a human sends a message.")

(defvar-keymap buzz-mode-map
  :doc "Keymap for `buzz-mode'."
  "RET"     #'buzz-ret
  "C-c C-s" #'buzz-channel-switch
  "C-c C-n" #'buzz-channel-create-interactive
  "C-c C-f" #'buzz-search-interactive
  "C-c C-t" #'buzz-channel-set-topic-interactive
  "C-c C-a" #'buzz-invite-agent
  "C-c C-j" #'buzz-join-agent
  "C-c C-b" #'buzz-branch-channel)

(define-derived-mode buzz-mode fundamental-mode "Buzz"
  "Major mode for buzz collaborative channels.

Each buffer represents one channel.  Messages are rendered read-only
above the input area via text properties.  The input area at the
bottom is writable."
  :group 'buzz
  (setq-local buzz--channel-name nil)
  (setq-local buzz--input-marker (make-marker))
  (setq-local buzz--last-event-id 0)
  (setq-local buzz--poll-timer nil)
  (setq-local buzz--agents nil)
  (setq truncate-lines nil)
  (setq word-wrap t)
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'buzz--on-kill-buffer nil t))

(defun buzz--on-kill-buffer ()
  "Clean up when a buzz buffer is killed."
  (buzz--stop-polling)
  (dolist (agent buzz--agents)
    (ignore-errors (buzz--agent-cleanup agent))))

(defun buzz--assert-buzz-mode ()
  "Assert current buffer is in `buzz-mode'."
  (cl-assert (derived-mode-p 'buzz-mode) nil
             "Not in a buzz-mode buffer"))

;;;; Buffer Layout

(defun buzz--setup-buffer (channel-name)
  "Set up buffer layout for CHANNEL-NAME.
Renders history, separator, and input area."
  (cl-check-type channel-name string)
  (buzz--assert-buzz-mode)
  (buzz--ensure-db)
  (setq buzz--channel-name channel-name)
  (let ((inhibit-read-only t))
    (erase-buffer)
    ;; Render channel header
    (let ((ch (buzz-db-get-channel buzz--db channel-name)))
      (when (and ch (not (string-empty-p (buzz-channel-topic ch))))
        (insert (propertize (format "Topic: %s\n" (buzz-channel-topic ch))
                            'face 'buzz-system-face
                            'read-only t))))
    ;; Render history
    (let ((events (buzz-db-get-events buzz--db channel-name)))
      (dolist (event events)
        (insert (propertize (buzz-render-event event) 'read-only t))
        (setq buzz--last-event-id (max buzz--last-event-id
                                       (or (buzz-event-id event) 0)))))
    ;; Separator — use front-sticky read-only so it doesn't bleed forward
    (let ((sep-start (point)))
      (insert (buzz--render-separator))
      (add-text-properties sep-start (point)
                           '(read-only t rear-nonsticky (read-only))))
    ;; Input marker — positioned after separator boundary
    (set-marker buzz--input-marker (point)))
  ;; Set default-directory to project root if channel has one
  (when-let ((ch (buzz-db-get-channel buzz--db channel-name))
             (root (buzz-channel-project-root ch))
             ((file-directory-p root)))
    (setq default-directory root))
  (goto-char (point-max))
  (buzz--update-header-line))

(defun buzz--ensure-db ()
  "Ensure buzz database is open and initialized."
  (unless (and buzz--db (sqlitep buzz--db))
    (buzz-db-open)
    (buzz-db-init buzz--db)))

;;;; Input Handling

(defun buzz-follow-link-at-point ()
  "Follow the agent shell link at point, if any.
If point has `buzz-agent-shell-buffer' text property, switch to
that agent's shell buffer."
  (interactive)
  (if-let ((shell-buf (get-text-property (point) 'buzz-agent-shell-buffer))
           ((buffer-live-p shell-buf)))
      (pop-to-buffer shell-buf)
    (user-error "No agent link at point")))

(defun buzz-follow-link-at-click (event)
  "Follow agent shell link at mouse click EVENT."
  (interactive "e")
  (let* ((pos (posn-point (event-end event))))
    (when pos
      (goto-char pos)
      (buzz-follow-link-at-point))))

(defun buzz-ret ()
  "In input area, send message.  In history area, follow agent link."
  (interactive)
  (buzz--assert-buzz-mode)
  (if (and buzz--input-marker (>= (point) buzz--input-marker))
      (buzz-send-input)
    (if (get-text-property (point) 'buzz-agent-shell-buffer)
        (buzz-follow-link-at-point)
      (user-error "Nothing to follow at point"))))

(defun buzz-send-input ()
  "Send the text in the input area as a message."
  (interactive)
  (buzz--assert-buzz-mode)
  (cl-assert buzz--channel-name nil "No channel set in this buffer")
  (let ((text (string-trim
               (buffer-substring-no-properties
                buzz--input-marker (point-max)))))
    (when (string-empty-p text)
      (user-error "Cannot send empty message"))
    ;; Clear input area and reset marker
    (let ((inhibit-read-only t))
      (delete-region buzz--input-marker (point-max))
      (goto-char buzz--input-marker)
      (set-marker buzz--input-marker (point)))
    ;; Create and store event
    (let* ((event (buzz-event-create
                   :channel buzz--channel-name
                   :kind 'message
                   :author buzz-user-name
                   :body text
                   :timestamp (float-time)))
           (id (buzz-db-insert-event buzz--db event)))
      ;; Render immediately
      (buzz--append-event (buzz-event-create
                           :id id
                           :channel buzz--channel-name
                           :kind 'message
                           :author buzz-user-name
                           :body text
                           :timestamp (buzz-event-timestamp event)))
      ;; Dispatch to any agents in this channel
      (when buzz--agents
        (setq buzz--dispatch-depth 0)
        (buzz--dispatch-to-agents buzz--channel-name text))
      (goto-char (point-max)))))

(defun buzz--find-separator ()
  "Return position of the separator line, or nil."
  (let ((pos (point-min)))
    (while (and pos (< pos (point-max))
                (not (get-text-property pos 'buzz-separator)))
      (setq pos (next-single-property-change pos 'buzz-separator)))
    (when (and pos (< pos (point-max))
               (get-text-property pos 'buzz-separator))
      pos)))

(defun buzz--append-event (event)
  "Append rendered EVENT to the history area (before separator)."
  (cl-check-type event buzz-event)
  (buzz--assert-buzz-mode)
  (let ((inhibit-read-only t))
    (save-excursion
      (let ((sep-pos (buzz--find-separator)))
        (cl-assert sep-pos nil "No separator found in buzz buffer")
        (goto-char sep-pos)
        (insert (propertize (buzz-render-event event) 'read-only t)))))
  (setq buzz--last-event-id (max buzz--last-event-id
                                 (or (buzz-event-id event) 0))))

;;;; Channel Management Commands

(defun buzz-channel-open (name)
  "Open or switch to channel NAME."
  (interactive
   (list (completing-read "Channel: " (buzz--available-channels)
                          nil nil nil 'buzz-channel-history)))
  (cl-check-type name string)
  (cl-assert (not (string-empty-p name)) nil "Channel name must be non-empty")
  (buzz--ensure-db)
  ;; Create channel in DB if it doesn't exist
  (unless (buzz-db-get-channel buzz--db name)
    (buzz-db-create-channel buzz--db name))
  ;; Join as participant
  (buzz-db-add-participant buzz--db name (buzz-current-participant))
  ;; Create or switch to buffer
  (let ((buf-name (format "*buzz: #%s*" name)))
    (let ((buf (get-buffer-create buf-name)))
      (with-current-buffer buf
        (unless (derived-mode-p 'buzz-mode)
          (buzz-mode))
        (unless (string= buzz--channel-name name)
          (buzz--setup-buffer name))
        (buzz--start-polling))
      (pop-to-buffer buf))))

(defun buzz-channel-create-interactive ()
  "Interactively create and open a new channel."
  (interactive)
  (let ((name (read-string "New channel name: "))
        (topic (read-string "Topic (optional): ")))
    (when (string-empty-p name)
      (user-error "Channel name cannot be empty"))
    (buzz--ensure-db)
    (when (buzz-db-get-channel buzz--db name)
      (user-error "Channel '%s' already exists" name))
    (buzz-db-create-channel buzz--db name
                            (unless (string-empty-p topic) topic))
    (buzz-channel-open name)))

(defun buzz-channel-switch ()
  "Switch to another channel via completing-read."
  (interactive)
  (buzz--ensure-db)
  (let ((channels (buzz-db-list-channels buzz--db)))
    (if (null channels)
        (user-error "No channels exist yet")
      (buzz-channel-open
       (completing-read "Switch to channel: " channels nil t)))))

(defun buzz-channel-set-topic-interactive ()
  "Set topic for current channel."
  (interactive)
  (buzz--assert-buzz-mode)
  (cl-assert buzz--channel-name nil "No channel set")
  (let ((topic (read-string "New topic: ")))
    (buzz-db-update-channel-topic buzz--db buzz--channel-name topic)
    ;; Insert topic change event
    (let* ((event (buzz-event-create
                   :channel buzz--channel-name
                   :kind 'topic
                   :author buzz-user-name
                   :body topic
                   :timestamp (float-time)))
           (id (buzz-db-insert-event buzz--db event)))
      (buzz--append-event (buzz-event-create
                           :id id
                           :channel buzz--channel-name
                           :kind 'topic
                           :author buzz-user-name
                           :body topic
                           :timestamp (buzz-event-timestamp event))))
    ;; Update header
    (buzz--update-header-line)))

(defun buzz-search-interactive ()
  "Search messages across channels."
  (interactive)
  (buzz--ensure-db)
  (let* ((query (read-string "Search: "))
         (_ (when (string-empty-p query)
              (user-error "Search query cannot be empty")))
         (channel (when (and (derived-mode-p 'buzz-mode) buzz--channel-name)
                    (when (y-or-n-p (format "Restrict to #%s? " buzz--channel-name))
                      buzz--channel-name)))
         (results (buzz-db-search buzz--db query channel)))
    (if (null results)
        (message "No results for \"%s\"" query)
      (with-current-buffer (get-buffer-create "*buzz-search*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (propertize (format "Search results for \"%s\"%s:\n\n"
                                      query
                                      (if channel
                                          (format " in #%s" channel)
                                        ""))
                              'face 'buzz-system-face))
          (dolist (event results)
            (insert (format "[#%s] " (buzz-event-channel event)))
            (insert (buzz-render-event event))))
        (special-mode)
        (goto-char (point-min))
        (pop-to-buffer (current-buffer))))))

(defun buzz--available-channels ()
  "Return list of available channel names for completion."
  (buzz--ensure-db)
  (buzz-db-list-channels buzz--db))

(defvar buzz-channel-history nil
  "History list for channel name completion.")

;;;; Status Indicator

(defface buzz-typing-face
  '((t :inherit font-lock-warning-face :slant italic))
  "Face for typing indicator in header line."
  :group 'buzz)

(defun buzz--typing-agents ()
  "Return list of display names of busy agents in current channel."
  (mapcar (lambda (s)
            (buzz-participant-display-name
             (buzz-agent-session-participant s)))
          (cl-remove-if-not #'buzz-agent-session-busy-p buzz--agents)))

(defun buzz--update-header-line ()
  "Update header-line to reflect current channel, project/branch, and typing status."
  (when buzz--channel-name
    (let* ((ch (when (and buzz--db (sqlitep buzz--db))
                 (buzz-db-get-channel buzz--db buzz--channel-name)))
           (topic (when ch
                    (unless (string-empty-p (buzz-channel-topic ch))
                      (buzz-channel-topic ch))))
           (proj-root (when ch (buzz-channel-project-root ch)))
           (branch (when ch (buzz-channel-branch ch)))
           (proj-name (when proj-root
                        (file-name-nondirectory
                         (directory-file-name proj-root))))
           (typing (buzz--typing-agents))
           (parts (list (format " #%s" buzz--channel-name))))
      (when (and proj-name branch)
        (nconc parts (list (propertize (format " [%s @ %s]" proj-name branch)
                                       'face 'font-lock-comment-face))))
      (when topic
        (nconc parts (list (format " — %s" topic))))
      (when typing
        (let ((indicator (if (= (length typing) 1)
                             (format "%s is typing..." (car typing))
                           (format "%s are typing..."
                                   (string-join typing ", ")))))
          (nconc parts (list " "
                             (propertize indicator 'face 'buzz-typing-face)))))
      (setq header-line-format (mapconcat #'identity parts "")))))

;;;; Entry Point

;;;###autoload
(defun buzz ()
  "Open the buzz collaborative workspace.
If channels exist, pick one.  Otherwise create a new one."
  (interactive)
  (buzz--ensure-db)
  (let ((channels (buzz-db-list-channels buzz--db)))
    (if channels
        (buzz-channel-open
         (completing-read "Open channel: " channels nil nil nil
                          'buzz-channel-history))
      (call-interactively #'buzz-channel-create-interactive))))

;;;; Polling

(defun buzz--start-polling ()
  "Start a repeating timer to check for new events in current channel."
  (buzz--assert-buzz-mode)
  (buzz--stop-polling)
  (when (and buzz--channel-name (> buzz-poll-interval 0))
    (let ((buf (current-buffer)))
      (setq buzz--poll-timer
            (run-at-time buzz-poll-interval buzz-poll-interval
                         #'buzz--poll-for-updates buf)))))

(defun buzz--stop-polling ()
  "Cancel the polling timer for this buffer."
  (when buzz--poll-timer
    (cancel-timer buzz--poll-timer)
    (setq buzz--poll-timer nil)))

(defun buzz--poll-for-updates (buffer)
  "Check for new events in BUFFER's channel and render them.
Called by the poll timer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and buzz--db (sqlitep buzz--db)
                 buzz--channel-name)
        (let ((new-events (buzz-db-get-events-after
                           buzz--db buzz--channel-name buzz--last-event-id)))
          (dolist (event new-events)
            (buzz--append-event event)))))))

;;;; Project/Branch Mapping

(defun buzz--current-branch ()
  "Return current git branch name, or nil if not in a git repo."
  (let ((default-directory (or (when-let ((proj (project-current)))
                                 (project-root proj))
                               default-directory)))
    (when (and (executable-find "git")
               (= 0 (call-process "git" nil nil nil
                                  "rev-parse" "--is-inside-work-tree")))
      (string-trim
       (with-output-to-string
         (call-process "git" nil standard-output nil
                       "rev-parse" "--abbrev-ref" "HEAD"))))))

(defun buzz--project-channel-name ()
  "Derive a channel name from current project and branch.
Returns a string like \"project-name/branch\" or just \"project-name\"."
  (let* ((proj (project-current))
         (proj-name (when proj
                      (file-name-nondirectory
                       (directory-file-name (project-root proj)))))
         (branch (buzz--current-branch)))
    (cl-assert proj-name nil "No project found for current directory")
    (if (and branch (not (string= branch "main"))
             (not (string= branch "master")))
        (format "%s/%s" proj-name branch)
      proj-name)))

;;;###autoload
(defun buzz-project-channel ()
  "Open or create a channel tied to the current project and branch."
  (interactive)
  (let ((name (buzz--project-channel-name)))
    (buzz--ensure-db)
    (unless (buzz-db-get-channel buzz--db name)
      (buzz-db-create-channel buzz--db name nil
                              (when-let ((proj (project-current)))
                                (project-root proj))
                              (buzz--current-branch)))
    (buzz-channel-open name)))

;;;###autoload
(defun buzz-branch-channel (branch)
  "Open or create a channel tied to BRANCH in the current project.
Uses `magit-read-branch' when available, otherwise prompts for branch name.
Channel stores project-root and branch metadata so invited agents get
isolated git worktrees on that branch."
  (interactive
   (list (if (fboundp 'magit-read-branch)
             (magit-read-branch "Channel for branch")
           (read-string "Branch: " (buzz--current-branch)))))
  (cl-check-type branch string)
  (when (string-empty-p branch)
    (user-error "Branch name cannot be empty"))
  (let* ((proj (project-current))
         (proj-root (when proj (project-root proj)))
         (proj-name (when proj-root
                      (file-name-nondirectory
                       (directory-file-name proj-root))))
         (channel-name (if proj-name
                           (format "%s/%s" proj-name branch)
                         branch)))
    (cl-assert proj-name nil "No project found for current directory")
    (buzz--ensure-db)
    (unless (buzz-db-get-channel buzz--db channel-name)
      (buzz-db-create-channel buzz--db channel-name nil proj-root branch))
    (buzz-channel-open channel-name)))

;;;; Agent Integration

;; Forward declarations — agent-shell is an optional dependency
(declare-function agent-shell--start "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function agent-shell-select-config "agent-shell")
(declare-function acp-subscribe-to-notifications "acp")
(declare-function shell-maker-submit "shell-maker")
(declare-function agent-shell-markdown-replace-markup "agent-shell-markdown")
(declare-function magit-read-branch "magit-branch")
(defvar agent-shell--state)
(defvar agent-shell-agent-configs)

(cl-defstruct (buzz-agent-session (:constructor buzz--make-agent-session)
                                  (:copier nil))
  "An active agent session in a buzz channel."
  (participant nil :type buzz-participant :read-only t)
  (shell-buffer nil :type (or null buffer))
  (channel nil :type string :read-only t)
  (turn-complete-token nil :type (or null integer))
  (clean-up-token nil :type (or null integer))
  (permission-request-token nil :type (or null integer))
  (input-submitted-token nil :type (or null integer))
  (pending-text "" :type string)
  (prompted-p nil :type boolean)
  (capture-setup-p nil :type boolean)
  (no-context-p nil :type boolean)
  (busy-p nil :type boolean)
  (worktree-path nil :type (or null string))
  (owned-p t :type boolean)
  (last-seen-event-id 0 :type integer)
  (current-parent-id nil :type (or null integer)))

(defun buzz-agent-session-create (&rest args)
  "Create a `buzz-agent-session' with validation.
ARGS are keyword arguments: :participant, :shell-buffer, :channel,
:turn-complete-token, :clean-up-token, :pending-text, :worktree-path."
  (let ((s (apply #'buzz--make-agent-session args)))
    (cl-check-type (buzz-agent-session-participant s) buzz-participant)
    (cl-check-type (buzz-agent-session-channel s) string)
    (cl-assert (not (string-empty-p (buzz-agent-session-channel s))) nil
               "Agent session channel must be non-empty")
    (when (buzz-agent-session-shell-buffer s)
      (cl-check-type (buzz-agent-session-shell-buffer s) buffer))
    (cl-check-type (buzz-agent-session-pending-text s) string)
    (when (buzz-agent-session-worktree-path s)
      (cl-check-type (buzz-agent-session-worktree-path s) string))
    s))

(defun buzz--agent-available-p ()
  "Return non-nil if agent-shell is loaded and configured."
  (and (featurep 'agent-shell)
       (boundp 'agent-shell-agent-configs)
       agent-shell-agent-configs))

(defun buzz--agent-setup-capture (session)
  "Set up ACP notification capture for agent SESSION.
Subscribes to the ACP client's notifications to accumulate
agent_message_chunk text into SESSION's pending-text.
Idempotent — only sets up capture once per session."
  (unless (buzz-agent-session-capture-setup-p session)
    (when-let ((shell-buf (buzz-agent-session-shell-buffer session))
               ((buffer-live-p shell-buf)))
      (with-current-buffer shell-buf
        (when-let ((client (map-elt agent-shell--state :client)))
          (setf (buzz-agent-session-capture-setup-p session) t)
          (acp-subscribe-to-notifications
           :client client
           :on-notification
           (lambda (notification)
             (when (equal (map-nested-elt notification
                                          '(params update sessionUpdate))
                          "agent_message_chunk")
               (when-let ((text (map-nested-elt notification
                                                '(params update content text))))
                 (setf (buzz-agent-session-pending-text session)
                       (concat (buzz-agent-session-pending-text session)
                               text)))))))))))

(defun buzz--agent-subscribe-input-submitted (session shell-buf buzz-buf)
  "Subscribe to input-submitted events on SHELL-BUF for SESSION.
Sets busy-p and updates header line in BUZZ-BUF so the typing
indicator works even when the agent receives input directly
in its shell buffer (not via buzz dispatch)."
  (setf (buzz-agent-session-input-submitted-token session)
        (agent-shell-subscribe-to
         :shell-buffer shell-buf
         :event 'input-submitted
         :on-event (lambda (_event)
                     (setf (buzz-agent-session-busy-p session) t)
                     (when (buffer-live-p buzz-buf)
                       (with-current-buffer buzz-buf
                         (buzz--update-header-line)))))))

(defun buzz--agent-on-turn-complete (session buzz-buf)
  "Handle turn completion for agent SESSION.
Flushes accumulated text as a message event in BUZZ-BUF.
If the agent's response contains @mentions of other agents,
dispatches to those agents."
  (setf (buzz-agent-session-busy-p session) nil)
  (when (buffer-live-p buzz-buf)
    (with-current-buffer buzz-buf
      (buzz--update-header-line)))
  (let ((text (string-trim (buzz-agent-session-pending-text session))))
    (setf (buzz-agent-session-pending-text session) "")
    (when (and (not (string-empty-p text))
               (buffer-live-p buzz-buf))
      (with-current-buffer buzz-buf
        (let* ((channel (buzz-agent-session-channel session))
               (author (buzz-participant-id
                        (buzz-agent-session-participant session)))
               (parent-id (buzz-agent-session-current-parent-id session))
               (event (buzz-event-create
                       :channel channel :kind 'message
                       :author author :body text
                       :parent-id parent-id
                       :timestamp (float-time)))
               (id (buzz-db-insert-event buzz--db event)))
          ;; Clear parent-id after use
          (setf (buzz-agent-session-current-parent-id session) nil)
          ;; Track what this agent has seen
          (setf (buzz-agent-session-last-seen-event-id session) id)
          (buzz--append-event (buzz-event-create
                               :id id :channel channel :kind 'message
                               :author author :body text
                               :parent-id parent-id
                               :timestamp (buzz-event-timestamp event)))
          ;; Chain: if agent @mentions other agents, dispatch to them
          (when-let ((mentions (buzz--parse-mentions text)))
            (buzz--dispatch-to-agents channel text author id)))))))

(defun buzz--agent-on-shell-cleanup (session buzz-buf)
  "Handle agent shell being killed for SESSION.
Inserts a leave event and removes SESSION from BUZZ-BUF's agent list."
  (when (buffer-live-p buzz-buf)
    (with-current-buffer buzz-buf
      (let* ((channel (buzz-agent-session-channel session))
             (author (buzz-participant-id
                      (buzz-agent-session-participant session)))
             (event (buzz-event-create
                     :channel channel :kind 'leave
                     :author author :timestamp (float-time)))
             (id (buzz-db-insert-event buzz--db event)))
        (buzz--append-event (buzz-event-create
                             :id id :channel channel :kind 'leave
                             :author author
                             :timestamp (buzz-event-timestamp event))))
      (setq buzz--agents (delq session buzz--agents)))))

(defun buzz--agent-cleanup (session)
  "Clean up agent SESSION: unsubscribe events, optionally kill shell buffer.
Only kills the shell buffer if the session owns it (i.e. was not joined
from an existing shell via `buzz-join-agent')."
  (when-let ((buf (buzz-agent-session-shell-buffer session))
             ((buffer-live-p buf)))
    (when-let ((token (buzz-agent-session-turn-complete-token session)))
      (ignore-errors
        (with-current-buffer buf
          (agent-shell-unsubscribe :subscription token))))
    (when-let ((token (buzz-agent-session-clean-up-token session)))
      (ignore-errors
        (with-current-buffer buf
          (agent-shell-unsubscribe :subscription token))))
    (when-let ((token (buzz-agent-session-permission-request-token session)))
      (ignore-errors
        (with-current-buffer buf
          (agent-shell-unsubscribe :subscription token))))
    (when-let ((token (buzz-agent-session-input-submitted-token session)))
      (ignore-errors
        (with-current-buffer buf
          (agent-shell-unsubscribe :subscription token))))
    (when (buzz-agent-session-owned-p session)
      (kill-buffer buf)))
  ;; Delete worktree after shell is gone
  (when-let ((wt-path (buzz-agent-session-worktree-path session)))
    (ignore-errors
      (when (and buzz--db (sqlitep buzz--db))
        (when-let* ((ch (buzz-db-get-channel
                         buzz--db (buzz-agent-session-channel session)))
                    (proj-root (buzz-channel-project-root ch)))
          (buzz--worktree-delete proj-root wt-path))))))

;;;; Worktree Lifecycle

(defun buzz--worktree-path (project-name branch agent-name)
  "Compute worktree path for AGENT-NAME on BRANCH in PROJECT-NAME.
Returns an absolute path string under `buzz-worktree-directory'."
  (cl-check-type project-name string)
  (cl-check-type branch string)
  (cl-check-type agent-name string)
  (expand-file-name
   (replace-regexp-in-string "[^A-Za-z0-9_-]" "_"
                             (format "%s--%s--%s" project-name branch agent-name))
   buzz-worktree-directory))

(defun buzz--find-worktree-for-branch (project-root branch)
  "Find existing worktree path for BRANCH in PROJECT-ROOT.
Parses `git worktree list --porcelain' output.
Returns path string or nil."
  (let* ((default-directory project-root)
         (list-buf (generate-new-buffer " *buzz-worktree-list*")))
    (unwind-protect
        (progn
          (call-process "git" nil list-buf nil "worktree" "list" "--porcelain")
          (with-current-buffer list-buf
            (goto-char (point-min))
            (let (current-path found)
              (while (and (not found) (not (eobp)))
                (cond
                 ((looking-at "worktree \\(.+\\)")
                  (setq current-path (match-string 1)))
                 ((looking-at (concat "branch refs/heads/"
                                      (regexp-quote branch)
                                      "$"))
                  (setq found current-path)))
                (forward-line 1))
              found)))
      (kill-buffer list-buf))))

(defun buzz--worktree-create (project-root branch worktree-path)
  "Create a git worktree at WORKTREE-PATH for BRANCH in PROJECT-ROOT.
Returns WORKTREE-PATH (or an existing worktree path if branch already
checked out elsewhere).  Signals error on unrecoverable failure."
  (cl-check-type project-root string)
  (cl-check-type branch string)
  (cl-check-type worktree-path string)
  (make-directory (file-name-directory worktree-path) t)
  (let* ((default-directory project-root)
         (result (call-process "git" nil nil nil
                               "worktree" "add" worktree-path branch)))
    (if (= result 0)
        worktree-path
      ;; Branch may already be checked out — find its existing worktree
      (let ((existing (buzz--find-worktree-for-branch project-root branch)))
        (or existing
            (error "Failed to create worktree for branch %s at %s"
                   branch worktree-path))))))

(defun buzz--worktree-delete (project-root worktree-path)
  "Remove git worktree at WORKTREE-PATH from PROJECT-ROOT repo.
Silently ignores errors."
  (when (and (stringp project-root)
             (stringp worktree-path)
             (file-directory-p worktree-path))
    (let ((default-directory project-root))
      (call-process "git" nil nil nil
                    "worktree" "remove" "--force" worktree-path))))

(defun buzz--parse-mentions (text)
  "Extract @mentions from TEXT.
Returns list of mentioned names.  Handles names like @Claude, @Claude<2>."
  (cl-check-type text string)
  (let ((mentions nil)
        (start 0))
    (while (string-match "@\\([A-Za-z0-9_-]+\\(?:<[0-9]+>\\)?\\)" text start)
      (push (match-string 1 text) mentions)
      (setq start (match-end 0)))
    (nreverse mentions)))

(defun buzz--agent-context-prompt (channel text agent-name)
  "Build prompt with recent CHANNEL context for an agent named AGENT-NAME.
TEXT is the latest human message to respond to."
  (cl-check-type channel string)
  (cl-check-type text string)
  (cl-check-type agent-name string)
  (let* ((recent (buzz-db-get-events buzz--db channel 10))
         (ch (buzz-db-get-channel buzz--db channel))
         (participants (buzz-db-get-participants buzz--db channel))
         (proj-root (when ch (buzz-channel-project-root ch)))
         (branch (when ch (buzz-channel-branch ch)))
         (proj-name (when proj-root
                      (file-name-nondirectory (directory-file-name proj-root)))))
    (concat
     (format "[You: %s | Channel: #%s | Participants: %s"
             agent-name channel
             (mapconcat (lambda (p)
                          (format "%s(%s)"
                                  (buzz-participant-display-name p)
                                  (buzz-participant-kind p)))
                        participants ", "))
     (if (and proj-name branch)
         (format " | Project: %s @ %s]\n" proj-name branch)
       "]\n")
     (format "Output appears as <%s>. Don't prefix with your name. Don't @mention unless you have a question. Be concise.\n"
             agent-name)
     "\n"
     (mapconcat (lambda (e)
                  (format "<%s> %s" (buzz-event-author e)
                          (or (buzz-event-body e) "")))
                (seq-filter (lambda (e) (eq (buzz-event-kind e) 'message))
                            recent)
                "\n")
     "\n")))

(defun buzz--participant-list-string (channel)
  "Return formatted participant list for CHANNEL."
  (let ((participants (buzz-db-get-participants buzz--db channel)))
    (mapconcat (lambda (p)
                 (format "%s(%s)"
                         (buzz-participant-display-name p)
                         (buzz-participant-kind p)))
               participants ", ")))

(defun buzz--unseen-messages (channel session &optional limit)
  "Return message events in CHANNEL unseen by SESSION.
Excludes agent's own messages (already in its shell history).
Returns at most LIMIT events (default 10)."
  (let* ((after-id (buzz-agent-session-last-seen-event-id session))
         (agent-id (buzz-participant-id
                    (buzz-agent-session-participant session)))
         (events (if (> after-id 0)
                     (buzz-db-get-events-after buzz--db channel after-id)
                   (buzz-db-get-events buzz--db channel (or limit 10)))))
    (let ((msgs (seq-filter (lambda (e)
                              (and (eq (buzz-event-kind e) 'message)
                                   (not (string= (buzz-event-author e)
                                                 agent-id))))
                            events)))
      (if (and limit (> (length msgs) limit))
          (seq-take msgs limit)
        msgs))))

(defun buzz--lightweight-preamble (channel agent-name)
  "Build lightweight one-line preamble for ongoing dispatch in CHANNEL.
AGENT-NAME is the name of the receiving agent."
  (format "[#%s | You: %s | Participants: %s]\n"
          channel agent-name (buzz--participant-list-string channel)))

(defun buzz--dispatch-with-preamble (channel agent-name from text session)
  "Build dispatch prompt with lightweight preamble for SESSION.
CHANNEL is the channel name, AGENT-NAME is the receiving agent,
FROM is the sender, TEXT is the message body."
  (let* ((unseen (buzz--unseen-messages channel session 10))
         (preamble (buzz--lightweight-preamble channel agent-name))
         (unseen-text (when unseen
                        (concat
                         (mapconcat (lambda (e)
                                     (format "<%s> %s"
                                             (buzz-event-author e)
                                             (or (buzz-event-body e) "")))
                                   unseen "\n")
                         "\n---\n"))))
    (concat preamble (or unseen-text "") (format "<%s> %s" from text))))

(defun buzz--dispatch-to-agents (channel text &optional from-author parent-id)
  "Send TEXT from CHANNEL to active agents.
If TEXT contains @mentions, only dispatch to mentioned agents.
Otherwise dispatch to all agents in the channel.
FROM-AUTHOR is the name of the message sender (for formatting).
PARENT-ID, when non-nil, links dispatched responses to a parent event."
  (cl-check-type channel string)
  (cl-check-type text string)
  ;; Depth limit — prevent infinite agent-to-agent chains
  (if (>= buzz--dispatch-depth buzz-max-dispatch-depth)
      (buzz--insert-system-event
       "system" "dispatch depth limit reached — send a message to continue")
    (cl-incf buzz--dispatch-depth)
    (let* ((mentions (buzz--parse-mentions text))
           (from (or from-author buzz-user-name))
           (targets (if mentions
                        (cl-remove-if-not
                         (lambda (s)
                           (member (buzz-participant-id
                                    (buzz-agent-session-participant s))
                                   mentions))
                         buzz--agents)
                      (pcase buzz-broadcast-policy
                        ('all buzz--agents)
                        ('primary (last buzz--agents))
                        ('none nil)))))
      ;; Warn about unresolved mentions
      (when mentions
        (let ((unresolved (cl-set-difference
                           mentions
                           (mapcar (lambda (s)
                                     (buzz-participant-id
                                      (buzz-agent-session-participant s)))
                                   buzz--agents)
                           :test #'string=)))
          (dolist (name unresolved)
            (buzz--insert-system-event
             "system" (format "@%s not found in channel agents" name)))))
      (let ((dispatched 0))
        (dolist (session targets)
          (when (and (string= (buzz-agent-session-channel session) channel)
                     (buzz-agent-session-shell-buffer session)
                     (buffer-live-p (buzz-agent-session-shell-buffer session)))
            (when parent-id
              (setf (buzz-agent-session-current-parent-id session) parent-id))
            (let* ((agent-name (buzz-participant-id
                                (buzz-agent-session-participant session)))
                   (prompt (cond
                            ((buzz-agent-session-no-context-p session)
                             (format "<%s> %s" from text))
                            ((not (buzz-agent-session-prompted-p session))
                             (buzz--agent-context-prompt channel text agent-name))
                            (t
                             (buzz--dispatch-with-preamble
                              channel agent-name from text session)))))
              (setf (buzz-agent-session-prompted-p session) t)
              (setf (buzz-agent-session-busy-p session) t)
              ;; Update last-seen to current max event ID
              (let ((max-id (or (caar (sqlite-select
                                       buzz--db
                                       "SELECT MAX(id) FROM events WHERE channel = ?"
                                       (list channel)))
                                0)))
                (setf (buzz-agent-session-last-seen-event-id session) max-id))
              (cl-incf dispatched)
              (with-current-buffer (buzz-agent-session-shell-buffer session)
                (shell-maker-submit :input prompt)))))
        ;; Warn if mentions matched sessions but none dispatched (dead buffer etc.)
        (when (and mentions targets (zerop dispatched))
          (buzz--insert-system-event
           "system" (format "dispatch to %s failed (dead shell or channel mismatch)"
                            (string-join
                             (mapcar (lambda (s)
                                       (buzz-participant-id
                                        (buzz-agent-session-participant s)))
                                     targets)
                             ", "))))))
    (buzz--update-header-line)))

(defun buzz--agent-default-name (config)
  "Derive a default agent name from CONFIG."
  (or (map-elt config :mode-line-name)
      (map-elt config :buffer-name)
      (and (map-elt config :identifier)
           (symbol-name (map-elt config :identifier)))
      "agent"))

(defun buzz--agent-unique-name (desired-name channel)
  "Return DESIRED-NAME uniquified among agents in CHANNEL.
If DESIRED-NAME is already taken, appends <2>, <3>, etc."
  (cl-check-type desired-name string)
  (cl-check-type channel string)
  (let ((existing (mapcar (lambda (s)
                            (buzz-participant-id
                             (buzz-agent-session-participant s)))
                          (cl-remove-if-not
                           (lambda (s)
                             (string= (buzz-agent-session-channel s) channel))
                           buzz--agents))))
    (if (not (member desired-name existing))
        desired-name
      (let ((n 2))
        (while (member (format "%s<%d>" desired-name n) existing)
          (cl-incf n))
        (format "%s<%d>" desired-name n)))))

;;;###autoload
(defun buzz-invite-agent (&optional no-context)
  "Invite an AI agent to the current channel.
Selects an agent from `agent-shell-agent-configs', prompts for a
name (defaulting to the agent type), and starts it in the background.
On a branch channel (one with project-root and branch metadata), the agent
gets an isolated git worktree so it can write code without touching the
user's working tree.
With prefix arg NO-CONTEXT, agent receives messages without channel
history context on first dispatch, and skips worktree creation."
  (interactive "P")
  (buzz--assert-buzz-mode)
  (unless (buzz--agent-available-p)
    (user-error "agent-shell not available; install the agent-shell package"))
  (cl-assert buzz--channel-name nil "No channel set")
  (let* ((config (agent-shell-select-config :prompt "Invite agent: "))
         (default-name (buzz--agent-unique-name
                        (buzz--agent-default-name config)
                        buzz--channel-name))
         (agent-name (let ((input (read-string
                                   (format "Agent name (default %s): "
                                           default-name)
                                   nil nil default-name)))
                       (if (string-empty-p input) default-name input)))
         (agent-name (buzz--agent-unique-name agent-name buzz--channel-name))
         (channel buzz--channel-name)
         (channel-meta (buzz-db-get-channel buzz--db channel))
         (proj-root (when channel-meta (buzz-channel-project-root channel-meta)))
         (ch-branch (when channel-meta (buzz-channel-branch channel-meta)))
         (proj-name (when proj-root
                      (file-name-nondirectory (directory-file-name proj-root))))
         ;; Create worktree only for branch channels without C-u prefix
         (worktree-path
          (when (and proj-root ch-branch proj-name (not no-context))
            (let ((path (buzz--worktree-path proj-name ch-branch agent-name)))
              (condition-case err
                  (buzz--worktree-create proj-root ch-branch path)
                (error
                 (message "buzz: worktree creation failed: %s"
                          (error-message-string err))
                 nil)))))
         (buzz-buf (current-buffer))
         (shell-buf (let ((agent-shell-buffer-name-format
                           (lambda (a-name p-name)
                             (format " %s: %s Agent @ %s"
                                     agent-name a-name p-name)))
                          (default-directory
                           (or worktree-path proj-root default-directory)))
                      (agent-shell--start :config config
                                          :no-focus t
                                          :new-session t)))
         (participant (buzz-participant-create
                       :id agent-name
                       :display-name agent-name
                       :kind 'agent
                       :created-at (float-time)))
         (session (buzz-agent-session-create
                   :participant participant
                   :shell-buffer shell-buf
                   :channel channel
                   :worktree-path worktree-path
                   :no-context-p (and no-context t))))
    ;; Track agent in channel
    (push session buzz--agents)
    ;; Register participant in DB
    (buzz-db-add-participant buzz--db channel participant)
    ;; Insert join event
    (let* ((event (buzz-event-create
                   :channel channel :kind 'join
                   :author agent-name :timestamp (float-time)))
           (id (buzz-db-insert-event buzz--db event)))
      (buzz--append-event (buzz-event-create
                           :id id :channel channel :kind 'join
                           :author agent-name
                           :timestamp (buzz-event-timestamp event))))
    ;; Set up ACP message capture after init completes + announce ready
    (agent-shell-subscribe-to
     :shell-buffer shell-buf
     :event 'init-finished
     :on-event (lambda (_event)
                 (buzz--agent-setup-capture session)
                 (when (buffer-live-p buzz-buf)
                   (with-current-buffer buzz-buf
                     (buzz--insert-system-event agent-name "is ready")))))
    ;; Typing indicator — track when agent receives any input
    (buzz--agent-subscribe-input-submitted session shell-buf buzz-buf)
    ;; Capture turn completions → flush text to buzz event
    (setf (buzz-agent-session-turn-complete-token session)
          (agent-shell-subscribe-to
           :shell-buffer shell-buf
           :event 'turn-complete
           :on-event (lambda (_event)
                       (buzz--agent-on-turn-complete session buzz-buf))))
    ;; Handle agent shell death
    (setf (buzz-agent-session-clean-up-token session)
          (agent-shell-subscribe-to
           :shell-buffer shell-buf
           :event 'clean-up
           :on-event (lambda (_event)
                       (buzz--agent-on-shell-cleanup session buzz-buf))))
    ;; Surface permission requests in buzz channel
    (setf (buzz-agent-session-permission-request-token session)
          (agent-shell-subscribe-to
           :shell-buffer shell-buf
           :event 'permission-request
           :on-event (lambda (event)
                       (when (buffer-live-p buzz-buf)
                         (with-current-buffer buzz-buf
                           (let* ((data (alist-get :data event))
                                  (tool-call (alist-get :tool-call data))
                                  (title (map-elt tool-call :title)))
                             (buzz--insert-permission-event
                              agent-name title shell-buf)))))))
    (message "Invited %s to #%s%s" agent-name channel
             (if no-context " (no history)" ""))))

(defun buzz--running-agent-shells ()
  "Return alist of (DISPLAY-NAME . BUFFER) for running agent-shell buffers.
Excludes buffers already joined to the current channel."
  (let ((already (mapcar #'buzz-agent-session-shell-buffer buzz--agents)))
    (cl-loop for buf in (agent-shell-buffers)
             unless (memq buf already)
             when (buffer-live-p buf)
             collect (cons (buffer-name buf) buf))))

;;;###autoload
(defun buzz-join-agent ()
  "Join an already-running agent-shell session to the current channel.
Unlike `buzz-invite-agent', this does not start a new shell — it hooks
into an existing one.  The shell buffer is not killed when the channel
closes (the session does not own it)."
  (interactive)
  (buzz--assert-buzz-mode)
  (unless (buzz--agent-available-p)
    (user-error "agent-shell not available; install the agent-shell package"))
  (cl-assert buzz--channel-name nil "No channel set")
  (let ((candidates (buzz--running-agent-shells)))
    (when (null candidates)
      (user-error "No running agent-shell sessions available to join"))
    (let* ((choice (completing-read "Join agent shell: "
                                    (mapcar #'car candidates) nil t))
           (shell-buf (alist-get choice candidates nil nil #'string=))
           (default-name
            (buzz--agent-unique-name
             (with-current-buffer shell-buf
               (or (map-nested-elt agent-shell--state
                                   '(:agent-config :mode-line-name))
                   (buffer-name shell-buf)))
             buzz--channel-name))
           (agent-name (let ((input (read-string
                                     (format "Agent name (default %s): "
                                             default-name)
                                     nil nil default-name)))
                         (if (string-empty-p input) default-name input)))
           (agent-name (buzz--agent-unique-name agent-name buzz--channel-name))
           (channel buzz--channel-name)
           (buzz-buf (current-buffer))
           (participant (buzz-participant-create
                         :id agent-name
                         :display-name agent-name
                         :kind 'agent
                         :created-at (float-time)))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer shell-buf
                     :channel channel
                     :owned-p nil
                     :no-context-p nil)))
      ;; Track agent in channel
      (push session buzz--agents)
      (buzz-db-add-participant buzz--db channel participant)
      ;; Insert join event
      (let* ((event (buzz-event-create
                     :channel channel :kind 'join
                     :author agent-name :timestamp (float-time)))
             (id (buzz-db-insert-event buzz--db event)))
        (buzz--append-event (buzz-event-create
                             :id id :channel channel :kind 'join
                             :author agent-name
                             :timestamp (buzz-event-timestamp event))))
      ;; Set up ACP capture immediately — shell already initialized
      (let ((initialized (with-current-buffer shell-buf
                           (map-elt agent-shell--state :initialized))))
        (if initialized
            (progn
              (buzz--agent-setup-capture session)
              (buzz--insert-system-event agent-name "is ready"))
          ;; Rare: shell still initializing — wait for it
          (agent-shell-subscribe-to
           :shell-buffer shell-buf
           :event 'init-finished
           :on-event (lambda (_event)
                       (buzz--agent-setup-capture session)
                       (when (buffer-live-p buzz-buf)
                         (with-current-buffer buzz-buf
                           (buzz--insert-system-event agent-name "is ready")))))))
      ;; Typing indicator
      (buzz--agent-subscribe-input-submitted session shell-buf buzz-buf)
      ;; Subscribe to turn completions
      (setf (buzz-agent-session-turn-complete-token session)
            (agent-shell-subscribe-to
             :shell-buffer shell-buf
             :event 'turn-complete
             :on-event (lambda (_event)
                         (buzz--agent-on-turn-complete session buzz-buf))))
      ;; Handle shell death
      (setf (buzz-agent-session-clean-up-token session)
            (agent-shell-subscribe-to
             :shell-buffer shell-buf
             :event 'clean-up
             :on-event (lambda (_event)
                         (buzz--agent-on-shell-cleanup session buzz-buf))))
      ;; Permission requests
      (setf (buzz-agent-session-permission-request-token session)
            (agent-shell-subscribe-to
             :shell-buffer shell-buf
             :event 'permission-request
             :on-event (lambda (event)
                         (when (buffer-live-p buzz-buf)
                           (with-current-buffer buzz-buf
                             (let* ((data (alist-get :data event))
                                    (tool-call (alist-get :tool-call data))
                                    (title (map-elt tool-call :title)))
                               (buzz--insert-permission-event
                                agent-name title shell-buf)))))))
      (message "Joined %s to #%s" agent-name channel))))

(provide 'buzz)
;;; buzz.el ends here
