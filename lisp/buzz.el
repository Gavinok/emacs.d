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
         (off (or offset 0))
         (rows (sqlite-select db
                              "SELECT id, channel, kind, author, body, parent_id, timestamp, signature
FROM events WHERE channel = ? ORDER BY timestamp ASC LIMIT ? OFFSET ?"
                              (list channel lim off))))
    (cl-check-type lim integer)
    (cl-check-type off integer)
    (mapcar #'buzz--row-to-event rows)))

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

;;;; Message Rendering

(defun buzz--format-timestamp (timestamp)
  "Format TIMESTAMP (a float-time number) for display."
  (cl-check-type timestamp number)
  (propertize (format-time-string buzz-timestamp-format
                                  (seconds-to-time timestamp))
              'face 'buzz-timestamp-face))

(defun buzz--author-face (author)
  "Return appropriate face for AUTHOR string."
  (cl-check-type author string)
  (cond
   ((string= author buzz-user-name) 'buzz-self-face)
   (t 'buzz-author-face)))

(defun buzz--render-message (event)
  "Render a message EVENT into a formatted string.
Returns string with text properties applied."
  (cl-check-type event buzz-event)
  (cl-assert (eq (buzz-event-kind event) 'message) nil
             "Expected message event, got %s" (buzz-event-kind event))
  (let ((ts (buzz--format-timestamp (buzz-event-timestamp event)))
        (author (propertize (buzz-event-author event)
                            'face (buzz--author-face (buzz-event-author event))))
        (body (or (buzz-event-body event) "")))
    (format "%s <%s> %s\n" ts author body)))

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

(defun buzz--render-separator ()
  "Return separator line string."
  (propertize (concat (make-string 40 ?─) "\n")
              'face 'buzz-separator-face
              'buzz-separator t))

(provide 'buzz)
;;; buzz.el ends here
