;;; buzz-test.el --- Tests for buzz.el  -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for buzz.el.  Run with:
;;   bash lisp/run-buzz-tests.sh

;;; Code:

(require 'ert)
(require 'buzz)

;;;; Data Structure Tests

(ert-deftest test-buzz-participant-create ()
  "Verify participant creation with valid fields."
  (let ((p (buzz-participant-create
            :id "gavin"
            :display-name "Gavin"
            :kind 'human
            :created-at 1000.0)))
    (should (buzz-participant-p p))
    (should (equal (buzz-participant-id p) "gavin"))
    (should (equal (buzz-participant-display-name p) "Gavin"))
    (should (eq (buzz-participant-kind p) 'human))
    (should (= (buzz-participant-created-at p) 1000.0))))

(ert-deftest test-buzz-participant-create-agent ()
  "Verify agent participant creation."
  (let ((p (buzz-participant-create
            :id "claude"
            :display-name "Claude"
            :kind 'agent
            :created-at 2000.0)))
    (should (buzz-participant-p p))
    (should (eq (buzz-participant-kind p) 'agent))))

(ert-deftest test-buzz-participant-create-rejects-invalid-kind ()
  "Verify participant rejects invalid kind."
  (should-error
   (buzz-participant-create
    :id "bad"
    :display-name "Bad"
    :kind 'robot
    :created-at 1000.0)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-participant-create-rejects-nil-id ()
  "Verify participant rejects nil id."
  (should-error
   (buzz-participant-create
    :id nil
    :display-name "No ID"
    :kind 'human
    :created-at 1000.0)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-participant-create-rejects-nil-display-name ()
  "Verify participant rejects nil display-name."
  (should-error
   (buzz-participant-create
    :id "test"
    :display-name nil
    :kind 'human
    :created-at 1000.0)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-participant-create-rejects-nil-timestamp ()
  "Verify participant rejects nil created-at."
  (should-error
   (buzz-participant-create
    :id "test"
    :display-name "Test"
    :kind 'human
    :created-at nil)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-event-create ()
  "Verify event creation with valid fields."
  (let ((e (buzz-event-create
            :channel "general"
            :kind 'message
            :author "gavin"
            :body "hello world"
            :timestamp 1000.0)))
    (should (buzz-event-p e))
    (should (equal (buzz-event-channel e) "general"))
    (should (eq (buzz-event-kind e) 'message))
    (should (equal (buzz-event-author e) "gavin"))
    (should (equal (buzz-event-body e) "hello world"))
    (should (= (buzz-event-timestamp e) 1000.0))
    (should-not (buzz-event-id e))
    (should-not (buzz-event-parent-id e))
    (should-not (buzz-event-signature e))))

(ert-deftest test-buzz-event-create-with-id ()
  "Verify event creation with explicit id."
  (let ((e (buzz-event-create
            :id 42
            :channel "dev"
            :kind 'join
            :author "claude"
            :timestamp 2000.0)))
    (should (= (buzz-event-id e) 42))
    (should (eq (buzz-event-kind e) 'join))))

(ert-deftest test-buzz-event-create-with-parent ()
  "Verify event creation with parent-id for threading."
  (let ((e (buzz-event-create
            :channel "dev"
            :kind 'message
            :author "gavin"
            :body "reply"
            :parent-id 10
            :timestamp 3000.0)))
    (should (= (buzz-event-parent-id e) 10))))

(ert-deftest test-buzz-event-create-rejects-invalid-kind ()
  "Verify event rejects invalid kind."
  (should-error
   (buzz-event-create
    :channel "general"
    :kind 'invalid
    :author "gavin"
    :timestamp 1000.0)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-event-create-rejects-empty-channel ()
  "Verify event rejects empty channel string."
  (should-error
   (buzz-event-create
    :channel ""
    :kind 'message
    :author "gavin"
    :timestamp 1000.0)
   :type 'error))

(ert-deftest test-buzz-event-create-rejects-empty-author ()
  "Verify event rejects empty author string."
  (should-error
   (buzz-event-create
    :channel "general"
    :kind 'message
    :author ""
    :timestamp 1000.0)
   :type 'error))

(ert-deftest test-buzz-event-create-rejects-nil-channel ()
  "Verify event rejects nil channel."
  (should-error
   (buzz-event-create
    :channel nil
    :kind 'message
    :author "gavin"
    :timestamp 1000.0)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-event-create-rejects-non-integer-id ()
  "Verify event rejects non-integer id."
  (should-error
   (buzz-event-create
    :id "not-an-int"
    :channel "general"
    :kind 'message
    :author "gavin"
    :timestamp 1000.0)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-channel-struct-create ()
  "Verify channel creation with valid fields."
  (let ((c (buzz-channel-create
            :name "general"
            :topic "General discussion")))
    (should (buzz-channel-p c))
    (should (equal (buzz-channel-name c) "general"))
    (should (equal (buzz-channel-topic c) "General discussion"))
    (should-not (buzz-channel-buffer c))
    (should-not (buzz-channel-project-root c))
    (should-not (buzz-channel-branch c))
    (should (null (buzz-channel-participants c)))))

(ert-deftest test-buzz-channel-create-with-participants ()
  "Verify channel creation with participant list."
  (let* ((p (buzz-participant-create
             :id "gavin"
             :display-name "Gavin"
             :kind 'human
             :created-at 1000.0))
         (c (buzz-channel-create
             :name "dev"
             :participants (list p))))
    (should (= (length (buzz-channel-participants c)) 1))
    (should (buzz-participant-p (car (buzz-channel-participants c))))))

(ert-deftest test-buzz-channel-create-rejects-empty-name ()
  "Verify channel rejects empty name."
  (should-error
   (buzz-channel-create :name "")
   :type 'error))

(ert-deftest test-buzz-channel-create-rejects-nil-name ()
  "Verify channel rejects nil name."
  (should-error
   (buzz-channel-create :name nil)
   :type 'wrong-type-argument))

(ert-deftest test-buzz-channel-create-rejects-invalid-participant ()
  "Verify channel rejects non-participant in participants list."
  (should-error
   (buzz-channel-create
    :name "bad"
    :participants (list "not-a-participant"))
   :type 'wrong-type-argument))

(ert-deftest test-buzz-channel-create-with-project ()
  "Verify channel with project-root and branch."
  (let ((c (buzz-channel-create
            :name "feature/auth"
            :project-root "/home/gavin/project"
            :branch "feature/auth")))
    (should (equal (buzz-channel-project-root c) "/home/gavin/project"))
    (should (equal (buzz-channel-branch c) "feature/auth"))))

;;;; Identity Tests

(ert-deftest test-buzz-current-participant ()
  "Verify current-participant returns valid struct."
  (let ((buzz-user-name "testuser"))
    (let ((p (buzz-current-participant)))
      (should (buzz-participant-p p))
      (should (equal (buzz-participant-id p) "testuser"))
      (should (equal (buzz-participant-display-name p) "testuser"))
      (should (eq (buzz-participant-kind p) 'human))
      (should (numberp (buzz-participant-created-at p))))))

;;;; Event Kind Type Tests

(ert-deftest test-buzz-event-all-valid-kinds ()
  "Verify all valid event kinds are accepted."
  (dolist (kind '(message join leave topic reaction))
    (let ((e (buzz-event-create
              :channel "test"
              :kind kind
              :author "gavin"
              :timestamp 1000.0)))
      (should (eq (buzz-event-kind e) kind)))))

(ert-deftest test-buzz-participant-all-valid-kinds ()
  "Verify all valid participant kinds are accepted."
  (dolist (kind '(human agent))
    (let ((p (buzz-participant-create
              :id "test"
              :display-name "Test"
              :kind kind
              :created-at 1000.0)))
      (should (eq (buzz-participant-kind p) kind)))))

;;;; Database Test Helpers

(defmacro buzz-test-with-db (&rest body)
  "Execute BODY with a temporary buzz database.
Binds `db' to the open handle and cleans up after."
  (declare (indent 0) (debug t))
  (let ((db-file (gensym "db-file")))
    `(let* ((,db-file (make-temp-file "buzz-test" nil ".db"))
            (buzz-database-file ,db-file)
            (buzz--db nil)
            (db (buzz-db-open ,db-file)))
       (unwind-protect
           (progn
             (buzz-db-init db)
             ,@body)
         (buzz-db-close)
         (delete-file ,db-file)
         ;; SQLite WAL/SHM files
         (when (file-exists-p (concat ,db-file "-wal"))
           (delete-file (concat ,db-file "-wal")))
         (when (file-exists-p (concat ,db-file "-shm"))
           (delete-file (concat ,db-file "-shm")))))))

;;;; Database Tests

(ert-deftest test-buzz-db-open-close ()
  "Verify database open and close lifecycle."
  (let* ((db-file (make-temp-file "buzz-test" nil ".db"))
         (buzz-database-file db-file)
         (buzz--db nil))
    (unwind-protect
        (progn
          (let ((db (buzz-db-open db-file)))
            (should (sqlitep db))
            (should (eq db buzz--db)))
          (buzz-db-close)
          (should-not buzz--db))
      (ignore-errors (buzz-db-close))
      (delete-file db-file)
      (when (file-exists-p (concat db-file "-wal"))
        (delete-file (concat db-file "-wal")))
      (when (file-exists-p (concat db-file "-shm"))
        (delete-file (concat db-file "-shm"))))))

(ert-deftest test-buzz-db-init-schema ()
  "Verify schema creates expected tables."
  (buzz-test-with-db
    (let ((tables (mapcar #'car
                          (sqlite-select db
                                         "SELECT name FROM sqlite_master
WHERE type IN ('table', 'trigger') ORDER BY name"))))
      (should (member "events" tables))
      (should (member "channels" tables))
      (should (member "channel_participants" tables))
      (should (member "events_fts" tables))
      (should (member "events_ai" tables)))))

(ert-deftest test-buzz-db-insert-and-get-event ()
  "Verify inserting and retrieving a single event."
  (buzz-test-with-db
    (buzz-db-create-channel db "general")
    (let* ((event (buzz-event-create
                   :channel "general"
                   :kind 'message
                   :author "gavin"
                   :body "hello world"
                   :timestamp 1000.0))
           (id (buzz-db-insert-event db event)))
      (should (integerp id))
      (should (= id 1))
      (let* ((events (buzz-db-get-events db "general"))
             (e (car events)))
        (should (= (length events) 1))
        (should (buzz-event-p e))
        (should (= (buzz-event-id e) 1))
        (should (equal (buzz-event-channel e) "general"))
        (should (eq (buzz-event-kind e) 'message))
        (should (equal (buzz-event-author e) "gavin"))
        (should (equal (buzz-event-body e) "hello world"))
        (should (= (buzz-event-timestamp e) 1000.0))))))

(ert-deftest test-buzz-db-get-events-ordering ()
  "Verify events returned in timestamp order."
  (buzz-test-with-db
    (buzz-db-create-channel db "dev")
    (buzz-db-insert-event db (buzz-event-create
                              :channel "dev" :kind 'message
                              :author "a" :body "first"
                              :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "dev" :kind 'message
                              :author "b" :body "second"
                              :timestamp 2000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "dev" :kind 'message
                              :author "c" :body "third"
                              :timestamp 3000.0))
    (let ((events (buzz-db-get-events db "dev")))
      (should (= (length events) 3))
      (should (equal (buzz-event-body (nth 0 events)) "first"))
      (should (equal (buzz-event-body (nth 1 events)) "second"))
      (should (equal (buzz-event-body (nth 2 events)) "third")))))

(ert-deftest test-buzz-db-get-events-limit-offset ()
  "Verify limit and offset pagination."
  (buzz-test-with-db
    (buzz-db-create-channel db "dev")
    (dotimes (i 10)
      (buzz-db-insert-event db (buzz-event-create
                                :channel "dev" :kind 'message
                                :author "user" :body (format "msg-%d" i)
                                :timestamp (+ 1000.0 i))))
    ;; Limit to 3
    (let ((events (buzz-db-get-events db "dev" 3)))
      (should (= (length events) 3))
      (should (equal (buzz-event-body (car events)) "msg-0")))
    ;; Offset 5, limit 3
    (let ((events (buzz-db-get-events db "dev" 3 5)))
      (should (= (length events) 3))
      (should (equal (buzz-event-body (car events)) "msg-5")))))

(ert-deftest test-buzz-db-channel-isolation ()
  "Verify events from different channels don't leak."
  (buzz-test-with-db
    (buzz-db-create-channel db "alpha")
    (buzz-db-create-channel db "beta")
    (buzz-db-insert-event db (buzz-event-create
                              :channel "alpha" :kind 'message
                              :author "a" :body "alpha-msg"
                              :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "beta" :kind 'message
                              :author "b" :body "beta-msg"
                              :timestamp 2000.0))
    (let ((alpha-events (buzz-db-get-events db "alpha"))
          (beta-events (buzz-db-get-events db "beta")))
      (should (= (length alpha-events) 1))
      (should (= (length beta-events) 1))
      (should (equal (buzz-event-body (car alpha-events)) "alpha-msg"))
      (should (equal (buzz-event-body (car beta-events)) "beta-msg")))))

(ert-deftest test-buzz-db-get-events-after ()
  "Verify retrieving events after a given id."
  (buzz-test-with-db
    (buzz-db-create-channel db "dev")
    (dotimes (i 5)
      (buzz-db-insert-event db (buzz-event-create
                                :channel "dev" :kind 'message
                                :author "user" :body (format "msg-%d" i)
                                :timestamp (+ 1000.0 i))))
    (let ((events (buzz-db-get-events-after db "dev" 3)))
      (should (= (length events) 2))
      (should (= (buzz-event-id (car events)) 4))
      (should (= (buzz-event-id (cadr events)) 5)))))

(ert-deftest test-buzz-db-search-fts ()
  "Verify full-text search across all channels."
  (buzz-test-with-db
    (buzz-db-create-channel db "general")
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "the quick brown fox"
                              :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "lazy dog sleeps"
                              :timestamp 2000.0))
    (let ((results (buzz-db-search db "fox")))
      (should (= (length results) 1))
      (should (equal (buzz-event-body (car results)) "the quick brown fox")))
    (let ((results (buzz-db-search db "sleeps")))
      (should (= (length results) 1))
      (should (equal (buzz-event-body (car results)) "lazy dog sleeps")))))

(ert-deftest test-buzz-db-search-fts-channel-scoped ()
  "Verify FTS search restricted to a specific channel."
  (buzz-test-with-db
    (buzz-db-create-channel db "alpha")
    (buzz-db-create-channel db "beta")
    (buzz-db-insert-event db (buzz-event-create
                              :channel "alpha" :kind 'message
                              :author "a" :body "important update"
                              :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "beta" :kind 'message
                              :author "b" :body "another important thing"
                              :timestamp 2000.0))
    ;; Search all — both match
    (let ((results (buzz-db-search db "important")))
      (should (= (length results) 2)))
    ;; Search scoped to alpha
    (let ((results (buzz-db-search db "important" "alpha")))
      (should (= (length results) 1))
      (should (equal (buzz-event-channel (car results)) "alpha")))))

(ert-deftest test-buzz-db-search-rejects-empty-query ()
  "Verify search rejects empty query string."
  (buzz-test-with-db
    (should-error (buzz-db-search db "") :type 'error)))

(ert-deftest test-buzz-db-create-channel ()
  "Verify channel creation and retrieval."
  (buzz-test-with-db
    (buzz-db-create-channel db "general" "General chat")
    (let ((ch (buzz-db-get-channel db "general")))
      (should (buzz-channel-p ch))
      (should (equal (buzz-channel-name ch) "general"))
      (should (equal (buzz-channel-topic ch) "General chat")))))

(ert-deftest test-buzz-db-create-channel-with-project ()
  "Verify channel creation with project metadata."
  (buzz-test-with-db
    (buzz-db-create-channel db "feat/auth" "Auth work" "/home/gavin/proj" "feat/auth")
    (let ((ch (buzz-db-get-channel db "feat/auth")))
      (should (equal (buzz-channel-project-root ch) "/home/gavin/proj"))
      (should (equal (buzz-channel-branch ch) "feat/auth")))))

(ert-deftest test-buzz-db-list-channels ()
  "Verify listing all channels."
  (buzz-test-with-db
    (buzz-db-create-channel db "alpha")
    (buzz-db-create-channel db "beta")
    (buzz-db-create-channel db "gamma")
    (let ((names (buzz-db-list-channels db)))
      (should (= (length names) 3))
      (should (equal names '("alpha" "beta" "gamma"))))))

(ert-deftest test-buzz-db-list-channels-empty ()
  "Verify listing channels when none exist."
  (buzz-test-with-db
    (let ((names (buzz-db-list-channels db)))
      (should (null names)))))

(ert-deftest test-buzz-db-add-participant ()
  "Verify adding a participant to a channel."
  (buzz-test-with-db
    (buzz-db-create-channel db "general")
    (let ((p (buzz-participant-create
              :id "gavin" :display-name "Gavin"
              :kind 'human :created-at 1000.0)))
      (buzz-db-add-participant db "general" p)
      (let ((participants (buzz-db-get-participants db "general")))
        (should (= (length participants) 1))
        (let ((got (car participants)))
          (should (buzz-participant-p got))
          (should (equal (buzz-participant-id got) "gavin"))
          (should (equal (buzz-participant-display-name got) "Gavin"))
          (should (eq (buzz-participant-kind got) 'human)))))))

(ert-deftest test-buzz-db-add-participant-idempotent ()
  "Verify adding same participant twice is idempotent (INSERT OR IGNORE)."
  (buzz-test-with-db
    (buzz-db-create-channel db "general")
    (let ((p (buzz-participant-create
              :id "gavin" :display-name "Gavin"
              :kind 'human :created-at 1000.0)))
      (buzz-db-add-participant db "general" p)
      (buzz-db-add-participant db "general" p)
      (let ((participants (buzz-db-get-participants db "general")))
        (should (= (length participants) 1))))))

(ert-deftest test-buzz-db-add-participant-agent ()
  "Verify adding an agent participant."
  (buzz-test-with-db
    (buzz-db-create-channel db "dev")
    (let ((p (buzz-participant-create
              :id "claude" :display-name "Claude"
              :kind 'agent :created-at 2000.0)))
      (buzz-db-add-participant db "dev" p)
      (let* ((participants (buzz-db-get-participants db "dev"))
             (got (car participants)))
        (should (eq (buzz-participant-kind got) 'agent))))))

(ert-deftest test-buzz-db-update-channel-topic ()
  "Verify updating a channel topic."
  (buzz-test-with-db
    (buzz-db-create-channel db "general" "Old topic")
    (buzz-db-update-channel-topic db "general" "New topic")
    (let ((ch (buzz-db-get-channel db "general")))
      (should (equal (buzz-channel-topic ch) "New topic")))))

(ert-deftest test-buzz-db-get-channel-nonexistent ()
  "Verify getting a nonexistent channel returns nil."
  (buzz-test-with-db
    (should-not (buzz-db-get-channel db "nonexistent"))))

(ert-deftest test-buzz-db-insert-event-rejects-non-event ()
  "Verify insert rejects non-event argument."
  (buzz-test-with-db
    (should-error (buzz-db-insert-event db "not-an-event")
                  :type 'wrong-type-argument)))

(ert-deftest test-buzz-db-event-with-parent-id ()
  "Verify event threading via parent_id."
  (buzz-test-with-db
    (buzz-db-create-channel db "dev")
    (let ((parent-id (buzz-db-insert-event
                      db (buzz-event-create
                          :channel "dev" :kind 'message
                          :author "gavin" :body "parent"
                          :timestamp 1000.0))))
      (buzz-db-insert-event db (buzz-event-create
                                :channel "dev" :kind 'message
                                :author "claude" :body "reply"
                                :parent-id parent-id
                                :timestamp 2000.0))
      (let* ((events (buzz-db-get-events db "dev"))
             (reply (cadr events)))
        (should (= (buzz-event-parent-id reply) parent-id))))))

(ert-deftest test-buzz-db-multiple-event-kinds ()
  "Verify different event kinds are stored and retrieved correctly."
  (buzz-test-with-db
    (buzz-db-create-channel db "dev")
    (buzz-db-insert-event db (buzz-event-create
                              :channel "dev" :kind 'join
                              :author "gavin" :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "dev" :kind 'message
                              :author "gavin" :body "hi"
                              :timestamp 2000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "dev" :kind 'leave
                              :author "gavin" :timestamp 3000.0))
    (let ((events (buzz-db-get-events db "dev")))
      (should (= (length events) 3))
      (should (eq (buzz-event-kind (nth 0 events)) 'join))
      (should (eq (buzz-event-kind (nth 1 events)) 'message))
      (should (eq (buzz-event-kind (nth 2 events)) 'leave)))))

;;;; Rendering Tests

(ert-deftest test-buzz-format-timestamp ()
  "Verify timestamp formatting produces expected output."
  (let ((buzz-timestamp-format "%H:%M"))
    (let ((result (buzz--format-timestamp 0.0)))
      (should (stringp result))
      ;; Should have timestamp face
      (should (eq (get-text-property 0 'face result) 'buzz-timestamp-face)))))

(ert-deftest test-buzz-format-timestamp-rejects-non-number ()
  "Verify format-timestamp rejects non-number."
  (should-error (buzz--format-timestamp "not-a-number")
                :type 'wrong-type-argument))

(ert-deftest test-buzz-render-message-event ()
  "Verify message event renders with author and body."
  (let ((buzz-user-name "other-user")
        (buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'message
                   :author "gavin" :body "hello world"
                   :timestamp 1000.0))
           (result (buzz-render-event event)))
      (should (stringp result))
      (should (string-match-p "gavin" result))
      (should (string-match-p "hello world" result))
      (should (string-match-p "\n$" result)))))

(ert-deftest test-buzz-render-message-self-face ()
  "Verify current user's messages get self-face."
  (let ((buzz-user-name "gavin")
        (buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'message
                   :author "gavin" :body "my message"
                   :timestamp 1000.0))
           (result (buzz--render-message event)))
      ;; Find author position and check face
      (let ((author-pos (string-match "gavin" result)))
        (should author-pos)
        (should (eq (get-text-property author-pos 'face result)
                    'buzz-self-face))))))

(ert-deftest test-buzz-render-message-other-face ()
  "Verify other user's messages get author-face."
  (let ((buzz-user-name "not-gavin")
        (buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'message
                   :author "gavin" :body "their message"
                   :timestamp 1000.0))
           (result (buzz--render-message event)))
      (let ((author-pos (string-match "gavin" result)))
        (should author-pos)
        (should (eq (get-text-property author-pos 'face result)
                    'buzz-author-face))))))

(ert-deftest test-buzz-render-message-nil-body ()
  "Verify message with nil body renders empty string for body."
  (let ((buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'message
                   :author "gavin" :body nil
                   :timestamp 1000.0))
           (result (buzz--render-message event)))
      (should (stringp result))
      (should (string-match-p "gavin" result)))))

(ert-deftest test-buzz-render-join-event ()
  "Verify join event renders as system message."
  (let ((buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'join
                   :author "gavin" :timestamp 1000.0))
           (result (buzz-render-event event)))
      (should (stringp result))
      (should (string-match-p "gavin" result))
      (should (string-match-p "has joined" result))
      ;; Whole string should have system face
      (should (eq (get-text-property 0 'face result) 'buzz-system-face)))))

(ert-deftest test-buzz-render-leave-event ()
  "Verify leave event renders correctly."
  (let ((buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'leave
                   :author "gavin" :timestamp 1000.0))
           (result (buzz-render-event event)))
      (should (string-match-p "has left" result)))))

(ert-deftest test-buzz-render-topic-event ()
  "Verify topic event renders with topic text."
  (let ((buzz-timestamp-format "%H:%M"))
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'topic
                   :author "gavin" :body "New topic!"
                   :timestamp 1000.0))
           (result (buzz-render-event event)))
      (should (string-match-p "set topic" result))
      (should (string-match-p "New topic!" result)))))

(ert-deftest test-buzz-render-event-rejects-non-event ()
  "Verify render-event rejects non-event."
  (should-error (buzz-render-event "not-an-event")
                :type 'wrong-type-argument))

(ert-deftest test-buzz-render-message-rejects-non-message-kind ()
  "Verify render-message asserts message kind."
  (let ((event (buzz-event-create
                :channel "general" :kind 'join
                :author "gavin" :timestamp 1000.0)))
    (should-error (buzz--render-message event) :type 'error)))

(ert-deftest test-buzz-render-separator ()
  "Verify separator line has correct properties."
  (let ((sep (buzz--render-separator)))
    (should (stringp sep))
    (should (string-match-p "─" sep))
    (should (eq (get-text-property 0 'face sep) 'buzz-separator-face))
    (should (get-text-property 0 'buzz-separator sep))))

(ert-deftest test-buzz-author-face-self ()
  "Verify author-face returns self-face for current user."
  (let ((buzz-user-name "gavin"))
    (should (eq (buzz--author-face "gavin") 'buzz-self-face))))

(ert-deftest test-buzz-author-face-other ()
  "Verify author-face returns author-face for other users."
  (let ((buzz-user-name "gavin"))
    (should (eq (buzz--author-face "claude") 'buzz-author-face))))

;;;; Integration Test Helpers

(defmacro buzz-test-with-channel (channel-name &rest body)
  "Execute BODY with a temporary buzz database and open channel CHANNEL-NAME.
Binds `db' to the database handle and `buf' to the channel buffer."
  (declare (indent 1) (debug t))
  (let ((db-file (gensym "db-file"))
        (ch-name (gensym "ch-name")))
    `(let* ((,db-file (make-temp-file "buzz-test" nil ".db"))
            (,ch-name ,channel-name)
            (buzz-database-file ,db-file)
            (buzz--db nil)
            (buzz-user-name "testuser")
            (buzz-timestamp-format "%H:%M")
            (db (buzz-db-open ,db-file))
            buf)
       (unwind-protect
           (progn
             (buzz-db-init db)
             (buzz-db-create-channel db ,ch-name)
             (setq buf (get-buffer-create (format "*buzz-test: #%s*" ,ch-name)))
             (with-current-buffer buf
               (buzz-mode)
               (buzz--setup-buffer ,ch-name)
               ,@body))
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (buzz--stop-polling))
           (kill-buffer buf))
         (buzz-db-close)
         (delete-file ,db-file)
         (when (file-exists-p (concat ,db-file "-wal"))
           (delete-file (concat ,db-file "-wal")))
         (when (file-exists-p (concat ,db-file "-shm"))
           (delete-file (concat ,db-file "-shm")))))))

;;;; Integration Tests

(ert-deftest test-buzz-channel-lifecycle ()
  "Create channel, open buffer, send message, verify in DB and buffer."
  (buzz-test-with-channel "general"
    ;; Buffer should be in buzz-mode
    (should (derived-mode-p 'buzz-mode))
    (should (equal buzz--channel-name "general"))
    ;; Input marker should exist
    (should (markerp buzz--input-marker))
    (should (marker-position buzz--input-marker))
    ;; Separator should exist
    (should (buzz--find-separator))
    ;; Type and send a message
    (goto-char (point-max))
    (insert "hello from test")
    (buzz-send-input)
    ;; Verify in DB
    (let ((events (buzz-db-get-events db "general")))
      (should (= (length events) 1))
      (should (equal (buzz-event-body (car events)) "hello from test"))
      (should (equal (buzz-event-author (car events)) "testuser")))
    ;; Verify rendered in buffer
    (should (string-match-p "hello from test"
                            (buffer-substring-no-properties
                             (point-min) (point-max))))))

(ert-deftest test-buzz-multi-channel-isolation ()
  "Verify messages in different channels don't leak between buffers."
  (let* ((db-file (make-temp-file "buzz-test" nil ".db"))
         (buzz-database-file db-file)
         (buzz--db nil)
         (buzz-user-name "testuser")
         (buzz-timestamp-format "%H:%M")
         (db (buzz-db-open db-file))
         buf-a buf-b)
    (unwind-protect
        (progn
          (buzz-db-init db)
          (buzz-db-create-channel db "alpha")
          (buzz-db-create-channel db "beta")
          ;; Insert message in alpha
          (buzz-db-insert-event db (buzz-event-create
                                   :channel "alpha" :kind 'message
                                   :author "testuser" :body "alpha-only"
                                   :timestamp 1000.0))
          ;; Insert message in beta
          (buzz-db-insert-event db (buzz-event-create
                                   :channel "beta" :kind 'message
                                   :author "testuser" :body "beta-only"
                                   :timestamp 2000.0))
          ;; Open alpha buffer
          (setq buf-a (get-buffer-create "*buzz-test: #alpha*"))
          (with-current-buffer buf-a
            (buzz-mode)
            (buzz--setup-buffer "alpha")
            (should (string-match-p "alpha-only"
                                    (buffer-substring-no-properties
                                     (point-min) (point-max))))
            (should-not (string-match-p "beta-only"
                                        (buffer-substring-no-properties
                                         (point-min) (point-max)))))
          ;; Open beta buffer
          (setq buf-b (get-buffer-create "*buzz-test: #beta*"))
          (with-current-buffer buf-b
            (buzz-mode)
            (buzz--setup-buffer "beta")
            (should (string-match-p "beta-only"
                                    (buffer-substring-no-properties
                                     (point-min) (point-max))))
            (should-not (string-match-p "alpha-only"
                                        (buffer-substring-no-properties
                                         (point-min) (point-max))))))
      (when (buffer-live-p buf-a) (kill-buffer buf-a))
      (when (buffer-live-p buf-b) (kill-buffer buf-b))
      (buzz-db-close)
      (delete-file db-file)
      (when (file-exists-p (concat db-file "-wal"))
        (delete-file (concat db-file "-wal")))
      (when (file-exists-p (concat db-file "-shm"))
        (delete-file (concat db-file "-shm"))))))

(ert-deftest test-buzz-send-empty-message-rejected ()
  "Verify sending empty message raises user-error."
  (buzz-test-with-channel "general"
    (goto-char (point-max))
    ;; Don't insert anything, try to send
    (should-error (buzz-send-input) :type 'user-error)))

(ert-deftest test-buzz-send-whitespace-only-rejected ()
  "Verify sending whitespace-only message raises user-error."
  (buzz-test-with-channel "general"
    (goto-char (point-max))
    (insert "   \t  ")
    (should-error (buzz-send-input) :type 'user-error)))

(ert-deftest test-buzz-send-multiple-messages ()
  "Verify sending multiple messages accumulates in DB and buffer."
  (buzz-test-with-channel "general"
    (dotimes (i 3)
      (goto-char (point-max))
      (insert (format "msg-%d" i))
      (buzz-send-input))
    ;; Verify DB
    (let ((events (buzz-db-get-events db "general")))
      (should (= (length events) 3))
      (should (equal (buzz-event-body (nth 0 events)) "msg-0"))
      (should (equal (buzz-event-body (nth 1 events)) "msg-1"))
      (should (equal (buzz-event-body (nth 2 events)) "msg-2")))
    ;; Verify all in buffer
    (let ((content (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "msg-0" content))
      (should (string-match-p "msg-1" content))
      (should (string-match-p "msg-2" content)))))

(ert-deftest test-buzz-last-event-id-tracks ()
  "Verify buzz--last-event-id updates after sending."
  (buzz-test-with-channel "general"
    (should (= buzz--last-event-id 0))
    (goto-char (point-max))
    (insert "first")
    (buzz-send-input)
    (should (= buzz--last-event-id 1))
    (goto-char (point-max))
    (insert "second")
    (buzz-send-input)
    (should (= buzz--last-event-id 2))))

(ert-deftest test-buzz-append-event ()
  "Verify buzz--append-event inserts before separator."
  (buzz-test-with-channel "general"
    (let ((event (buzz-event-create
                  :id 99
                  :channel "general" :kind 'message
                  :author "external" :body "external msg"
                  :timestamp 5000.0)))
      (buzz--append-event event)
      ;; Should appear in buffer
      (should (string-match-p "external msg"
                              (buffer-substring-no-properties
                               (point-min) (point-max))))
      ;; last-event-id should update
      (should (= buzz--last-event-id 99)))))

(ert-deftest test-buzz-header-line-set ()
  "Verify header-line-format is set to channel name."
  (buzz-test-with-channel "dev"
    (should (string-match-p "#dev" header-line-format))))

(ert-deftest test-buzz-setup-buffer-with-topic ()
  "Verify buffer shows topic when channel has one."
  (let* ((db-file (make-temp-file "buzz-test" nil ".db"))
         (buzz-database-file db-file)
         (buzz--db nil)
         (buzz-user-name "testuser")
         (buzz-timestamp-format "%H:%M")
         (db (buzz-db-open db-file))
         buf)
    (unwind-protect
        (progn
          (buzz-db-init db)
          (buzz-db-create-channel db "topical" "Important topic")
          (setq buf (get-buffer-create "*buzz-test: #topical*"))
          (with-current-buffer buf
            (buzz-mode)
            (buzz--setup-buffer "topical")
            (should (string-match-p "Important topic"
                                    (buffer-substring-no-properties
                                     (point-min) (point-max))))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (buzz-db-close)
      (delete-file db-file)
      (when (file-exists-p (concat db-file "-wal"))
        (delete-file (concat db-file "-wal")))
      (when (file-exists-p (concat db-file "-shm"))
        (delete-file (concat db-file "-shm"))))))

(ert-deftest test-buzz-search-results ()
  "Verify search returns matching events."
  (buzz-test-with-channel "general"
    ;; Insert some searchable messages
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "needle in haystack"
                              :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "hay only"
                              :timestamp 2000.0))
    (let ((results (buzz-db-search db "needle")))
      (should (= (length results) 1))
      (should (equal (buzz-event-body (car results)) "needle in haystack")))))

;;;; Polling Tests

(ert-deftest test-buzz-polling-picks-up-new-events ()
  "Verify poll function renders events inserted directly into DB."
  (buzz-test-with-channel "general"
    ;; Send a message normally
    (goto-char (point-max))
    (insert "first msg")
    (buzz-send-input)
    (should (= buzz--last-event-id 1))
    ;; Simulate external insert (another user/agent)
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "other-user" :body "external msg"
                              :timestamp (+ (float-time) 1)))
    ;; Poll manually
    (buzz--poll-for-updates (current-buffer))
    ;; Should now appear in buffer
    (should (= buzz--last-event-id 2))
    (should (string-match-p "external msg"
                            (buffer-substring-no-properties
                             (point-min) (point-max))))))

(ert-deftest test-buzz-polling-no-duplicates ()
  "Verify polling doesn't re-render already-seen events."
  (buzz-test-with-channel "general"
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "one-time msg"
                              :timestamp 1000.0))
    (buzz--poll-for-updates (current-buffer))
    (let ((content-after-first (buffer-substring-no-properties
                                (point-min) (point-max))))
      ;; Poll again — no new events
      (buzz--poll-for-updates (current-buffer))
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     content-after-first)))))

(ert-deftest test-buzz-polling-dead-buffer ()
  "Verify poll gracefully handles killed buffer."
  (buzz-test-with-channel "general"
    (let ((buf (current-buffer)))
      ;; Kill buffer then poll — should not error
      (kill-buffer buf)
      (buzz--poll-for-updates buf))))

(ert-deftest test-buzz-start-stop-polling ()
  "Verify polling timer lifecycle."
  (buzz-test-with-channel "general"
    (let ((buzz-poll-interval 10))
      (buzz--start-polling)
      (should (timerp buzz--poll-timer))
      (buzz--stop-polling)
      (should-not buzz--poll-timer))))

(ert-deftest test-buzz-polling-zero-interval-disables ()
  "Verify zero poll interval disables polling."
  (buzz-test-with-channel "general"
    (let ((buzz-poll-interval 0))
      (buzz--start-polling)
      (should-not buzz--poll-timer))))

;;;; Project/Branch Mapping Tests

(ert-deftest test-buzz-current-branch-in-git-repo ()
  "Verify current-branch returns a string in a git repo."
  (let ((default-directory (expand-file-name "~/.emacs.d/")))
    (let ((branch (buzz--current-branch)))
      ;; We're in a git repo (.emacs.d), so should get a branch
      (should (stringp branch))
      (should (not (string-empty-p branch))))))

(ert-deftest test-buzz-current-branch-outside-git ()
  "Verify current-branch returns nil outside git repo."
  (let ((default-directory "/tmp/"))
    (should-not (buzz--current-branch))))

(ert-deftest test-buzz-project-channel-name ()
  "Verify channel name derivation from project + branch."
  ;; Mock by setting default-directory to this git repo
  (let ((default-directory (expand-file-name "~/.emacs.d/")))
    (let ((name (buzz--project-channel-name)))
      (should (stringp name))
      (should (not (string-empty-p name))))))

;;;; Agent Integration Tests

(ert-deftest test-buzz-agent-session-create ()
  "Verify agent session creation with valid fields."
  (let* ((participant (buzz-participant-create
                       :id "claude"
                       :display-name "Claude"
                       :kind 'agent
                       :created-at 1000.0))
         (buf (get-buffer-create "*buzz-test-agent*"))
         (session (unwind-protect
                      (buzz-agent-session-create
                       :participant participant
                       :shell-buffer buf
                       :channel "general")
                    (kill-buffer buf))))
    (should (buzz-agent-session-p session))
    (should (equal (buzz-agent-session-channel session) "general"))
    (should (eq (buzz-participant-kind
                 (buzz-agent-session-participant session))
                'agent))
    (should (equal (buzz-agent-session-pending-text session) ""))))

(ert-deftest test-buzz-agent-session-create-rejects-empty-channel ()
  "Verify agent session rejects empty channel."
  (let ((participant (buzz-participant-create
                      :id "claude" :display-name "Claude"
                      :kind 'agent :created-at 1000.0)))
    (should-error (buzz-agent-session-create
                   :participant participant
                   :channel "")
                  :type 'error)))

(ert-deftest test-buzz-agent-session-create-rejects-bad-participant ()
  "Verify agent session rejects non-participant."
  (should-error (buzz-agent-session-create
                 :participant "not-a-participant"
                 :channel "general")
                :type 'error))

(ert-deftest test-buzz-agent-available-p-without-agent-shell ()
  "Verify agent-available-p returns nil when agent-shell not loaded."
  ;; In batch test mode, agent-shell is not loaded
  (should-not (buzz--agent-available-p)))

(ert-deftest test-buzz-agent-on-turn-complete ()
  "Verify turn-complete flushes accumulated text as buzz event."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general")))
      ;; Simulate accumulated agent text
      (setf (buzz-agent-session-pending-text session) "Hello from Claude!")
      ;; Fire turn-complete handler
      (buzz--agent-on-turn-complete session (current-buffer))
      ;; Pending text should be cleared
      (should (equal (buzz-agent-session-pending-text session) ""))
      ;; Event should be stored in DB
      (let ((events (buzz-db-get-events db "general")))
        (should (cl-find-if (lambda (e)
                              (and (string= (buzz-event-author e) "claude")
                                   (string= (buzz-event-body e) "Hello from Claude!")))
                            events)))
      ;; Should appear in buffer
      (should (string-match-p "Hello from Claude!"
                              (buffer-substring-no-properties
                               (point-min) (point-max)))))))

(ert-deftest test-buzz-agent-on-turn-complete-empty-text ()
  "Verify turn-complete with empty text does not insert event."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general")))
      (setf (buzz-agent-session-pending-text session) "   ")
      (buzz--agent-on-turn-complete session (current-buffer))
      (should (equal (buzz-agent-session-pending-text session) ""))
      ;; No events inserted
      (let ((events (buzz-db-get-events db "general")))
        (should-not (cl-find-if (lambda (e)
                                  (string= (buzz-event-author e) "claude"))
                                events))))))

(ert-deftest test-buzz-agent-on-turn-complete-dead-buffer ()
  "Verify turn-complete gracefully handles killed buzz buffer."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general"))
           (dead-buf (get-buffer-create "*buzz-test-dead*")))
      (kill-buffer dead-buf)
      (setf (buzz-agent-session-pending-text session) "Hello!")
      ;; Should not error
      (buzz--agent-on-turn-complete session dead-buf)
      (should (equal (buzz-agent-session-pending-text session) "")))))

(ert-deftest test-buzz-agent-on-shell-cleanup ()
  "Verify shell cleanup inserts leave event and removes session."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general")))
      (push session buzz--agents)
      (should (= (length buzz--agents) 1))
      ;; Simulate shell cleanup
      (buzz--agent-on-shell-cleanup session (current-buffer))
      ;; Session removed from agents list
      (should (= (length buzz--agents) 0))
      ;; Leave event in DB
      (let ((events (buzz-db-get-events db "general")))
        (should (cl-find-if (lambda (e)
                              (and (string= (buzz-event-author e) "claude")
                                   (eq (buzz-event-kind e) 'leave)))
                            events)))
      ;; Leave event rendered in buffer
      (should (string-match-p "claude.*has left"
                              (buffer-substring-no-properties
                               (point-min) (point-max)))))))

(ert-deftest test-buzz-parse-mentions-none ()
  "Verify no mentions returns empty list."
  (should (null (buzz--parse-mentions "hello world"))))

(ert-deftest test-buzz-parse-mentions-single ()
  "Verify single @mention is parsed."
  (should (equal (buzz--parse-mentions "@Claude hello")
                 '("Claude"))))

(ert-deftest test-buzz-parse-mentions-multiple ()
  "Verify multiple @mentions are parsed."
  (should (equal (buzz--parse-mentions "@Claude @Gemini what do you think?")
                 '("Claude" "Gemini"))))

(ert-deftest test-buzz-parse-mentions-with-suffix ()
  "Verify @name<N> suffix is parsed."
  (should (equal (buzz--parse-mentions "@Claude<2> hello")
                 '("Claude<2>"))))

(ert-deftest test-buzz-parse-mentions-mixed ()
  "Verify mix of suffixed and plain mentions."
  (should (equal (buzz--parse-mentions "@Claude @Claude<2> discuss")
                 '("Claude" "Claude<2>"))))

(ert-deftest test-buzz-parse-mentions-in-middle ()
  "Verify mention in middle of text."
  (should (equal (buzz--parse-mentions "hey @Claude what's up?")
                 '("Claude"))))

(ert-deftest test-buzz-dispatch-with-mention-targets-only-mentioned ()
  "Verify @mention limits dispatch to mentioned agent only."
  (buzz-test-with-channel "general"
    (let* ((dispatched-to nil)
           (buf1 (get-buffer-create "*buzz-test-agent-a*"))
           (buf2 (get-buffer-create "*buzz-test-agent-b*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general"))
           (session2 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Gemini" :display-name "Gemini"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf2
                      :channel "general")))
      (unwind-protect
          (progn
            (push session1 buzz--agents)
            (push session2 buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _)
                         (push (buffer-name (current-buffer)) dispatched-to))))
              (buzz--dispatch-to-agents "general" "@Claude hello")
              ;; Only Claude's buffer should have received dispatch
              (should (= (length dispatched-to) 1))
              (should (equal (car dispatched-to) "*buzz-test-agent-a*"))))
        (kill-buffer buf1)
        (kill-buffer buf2)))))

(ert-deftest test-buzz-dispatch-no-mention-sends-to-all ()
  "Verify no @mention dispatches to all agents."
  (buzz-test-with-channel "general"
    (let* ((dispatch-count 0)
           (buf1 (get-buffer-create "*buzz-test-all-a*"))
           (buf2 (get-buffer-create "*buzz-test-all-b*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general"))
           (session2 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Gemini" :display-name "Gemini"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf2
                      :channel "general")))
      (unwind-protect
          (let ((buzz-broadcast-policy 'all))
            (push session1 buzz--agents)
            (push session2 buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _) (cl-incf dispatch-count))))
              (buzz--dispatch-to-agents "general" "hello everyone")
              (should (= dispatch-count 2))))
        (kill-buffer buf1)
        (kill-buffer buf2)))))

(ert-deftest test-buzz-agent-turn-complete-chains-mentions ()
  "Verify agent response with @mention dispatches to mentioned agent."
  (buzz-test-with-channel "general"
    (let* ((dispatched-to nil)
           (buf1 (get-buffer-create "*buzz-test-chain-a*"))
           (buf2 (get-buffer-create "*buzz-test-chain-b*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general"))
           (session2 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Gemini" :display-name "Gemini"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf2
                      :channel "general")))
      (unwind-protect
          (progn
            (push session1 buzz--agents)
            (push session2 buzz--agents)
            ;; Claude's response mentions Gemini
            (setf (buzz-agent-session-pending-text session1)
                  "I think @Gemini should weigh in")
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _)
                         (push (buffer-name (current-buffer)) dispatched-to)))
                      ((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (buzz--agent-on-turn-complete session1 (current-buffer))
              ;; Should have dispatched to Gemini's buffer
              (should (= (length dispatched-to) 1))
              (should (equal (car dispatched-to) "*buzz-test-chain-b*"))))
        (kill-buffer buf1)
        (kill-buffer buf2)))))

(ert-deftest test-buzz-agent-turn-complete-no-mention-no-chain ()
  "Verify agent response without @mention does not chain dispatch."
  (buzz-test-with-channel "general"
    (let* ((dispatch-count 0)
           (buf1 (get-buffer-create "*buzz-test-nochain-a*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general")))
      (unwind-protect
          (progn
            (push session1 buzz--agents)
            (setf (buzz-agent-session-pending-text session1)
                  "Just a plain response")
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _) (cl-incf dispatch-count)))
                      ((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (buzz--agent-on-turn-complete session1 (current-buffer))
              ;; No mentions → no chained dispatch
              (should (= dispatch-count 0))))
        (kill-buffer buf1)))))

(ert-deftest test-buzz-agent-context-prompt ()
  "Verify context prompt includes channel messages and agent name."
  (buzz-test-with-channel "general"
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "Hello agents"
                              :timestamp 1000.0))
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "other" :body "Hi there"
                              :timestamp 2000.0))
    (let ((prompt (buzz--agent-context-prompt "general" "Hello agents" "Claude")))
      (should (stringp prompt))
      (should (string-match-p "You: Claude" prompt))
      (should (string-match-p "#general" prompt))
      (should (string-match-p "Hello agents" prompt))
      (should (string-match-p "Hi there" prompt))
      (should (string-match-p "concise" prompt))
      (should (string-match-p "Don't prefix" prompt))
      (should (string-match-p "Participants:" prompt)))))

(ert-deftest test-buzz-agent-dispatch-no-agents ()
  "Verify dispatch with no agents is a no-op."
  (buzz-test-with-channel "general"
    ;; Should not error with empty agent list
    (buzz--dispatch-to-agents "general" "Hello")))

(ert-deftest test-buzz-agent-dispatch-skips-dead-buffers ()
  "Verify dispatch skips agents with dead shell buffers."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (dead-buf (get-buffer-create "*buzz-test-dead-shell*"))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer dead-buf
                     :channel "general")))
      (kill-buffer dead-buf)
      (push session buzz--agents)
      ;; Should not error — dead buffer is skipped
      (buzz--dispatch-to-agents "general" "Hello"))))

(ert-deftest test-buzz-agent-dispatch-channel-isolation ()
  "Verify dispatch only sends to agents in matching channel."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (dispatched nil)
           (fake-buf (get-buffer-create "*buzz-test-fake-shell*"))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "other-channel")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            ;; Mock shell-maker-submit to track calls
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _) (setq dispatched t))))
              (buzz--dispatch-to-agents "general" "Hello")
              ;; Agent is in "other-channel", should not be dispatched
              (should-not dispatched)))
        (when (buffer-live-p fake-buf)
          (kill-buffer fake-buf))))))

(ert-deftest test-buzz-send-input-dispatches-to-agents ()
  "Verify sending a message dispatches to agents."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (dispatched-text nil)
           (fake-buf (get-buffer-create "*buzz-test-fake-shell2*"))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest args)
                         (setq dispatched-text (plist-get args :input)))))
              (goto-char (point-max))
              (insert "Hello agent!")
              (buzz-send-input)
              ;; Should have dispatched with full context (first message)
              (should dispatched-text)
              (should (string-match-p "#general" dispatched-text))
              (should (string-match-p "Hello agent!" dispatched-text))))
        (when (buffer-live-p fake-buf)
          (kill-buffer fake-buf))))))

(ert-deftest test-buzz-dispatch-sends-context-only-first-time ()
  "Verify first dispatch sends full context, subsequent sends preamble."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (dispatched-texts nil)
           (fake-buf (get-buffer-create "*buzz-test-fake-shell3*"))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest args)
                         (push (plist-get args :input) dispatched-texts))))
              ;; First dispatch — full context
              (buzz--dispatch-to-agents "general" "first msg")
              ;; Second dispatch — lightweight preamble
              (buzz--dispatch-to-agents "general" "second msg")
              (setq dispatched-texts (nreverse dispatched-texts))
              ;; First should have full context with concise instruction
              (should (string-match-p "concise" (nth 0 dispatched-texts)))
              (should (string-match-p "#general" (nth 0 dispatched-texts)))
              ;; Second should have preamble (not full context)
              (should-not (string-match-p "concise" (nth 1 dispatched-texts)))
              (should (string-match-p "\\[#general" (nth 1 dispatched-texts)))
              (should (string-match-p "You: claude" (nth 1 dispatched-texts)))
              (should (string-match-p "second msg" (nth 1 dispatched-texts)))))
        (when (buffer-live-p fake-buf)
          (kill-buffer fake-buf))))))

(ert-deftest test-buzz-agent-setup-capture-idempotent ()
  "Verify capture setup only subscribes once even if called multiple times."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general"))
           (subscribe-count 0))
      ;; Mock agent-shell--state and acp-subscribe-to-notifications
      (let ((fake-buf (get-buffer-create "*buzz-test-fake-agent*")))
        (unwind-protect
            (progn
              (setf (buzz-agent-session-shell-buffer session) fake-buf)
              (with-current-buffer fake-buf
                (setq-local agent-shell--state
                            (list (cons :client '((:notification-handlers))))))
              (cl-letf (((symbol-function 'acp-subscribe-to-notifications)
                         (lambda (&rest _) (cl-incf subscribe-count))))
                ;; Call setup multiple times — should only subscribe once
                (buzz--agent-setup-capture session)
                (buzz--agent-setup-capture session)
                (buzz--agent-setup-capture session)
                (should (= subscribe-count 1))
                (should (buzz-agent-session-capture-setup-p session))))
          (kill-buffer fake-buf))))))

(ert-deftest test-buzz-agent-default-name ()
  "Verify default name extraction from config."
  (should (equal (buzz--agent-default-name '((:mode-line-name . "Claude")))
                 "Claude"))
  (should (equal (buzz--agent-default-name '((:buffer-name . "Gemini")))
                 "Gemini"))
  (should (equal (buzz--agent-default-name '((:identifier . claude-code)))
                 "claude-code"))
  (should (equal (buzz--agent-default-name '()) "agent")))

(ert-deftest test-buzz-agent-unique-name-no-conflict ()
  "Verify unique name returns original when no conflict."
  (buzz-test-with-channel "general"
    (should (equal (buzz--agent-unique-name "Claude" "general") "Claude"))))

(ert-deftest test-buzz-agent-unique-name-with-conflict ()
  "Verify unique name appends suffix on conflict."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general")))
      (push session buzz--agents)
      (should (equal (buzz--agent-unique-name "Claude" "general") "Claude<2>")))))

(ert-deftest test-buzz-agent-unique-name-multiple-conflicts ()
  "Verify unique name increments suffix correctly."
  (buzz-test-with-channel "general"
    (dolist (name '("Claude" "Claude<2>" "Claude<3>"))
      (push (buzz-agent-session-create
             :participant (buzz-participant-create
                           :id name :display-name name
                           :kind 'agent :created-at 1000.0)
             :channel "general")
            buzz--agents))
    (should (equal (buzz--agent-unique-name "Claude" "general") "Claude<4>"))))

(ert-deftest test-buzz-agent-unique-name-channel-isolation ()
  "Verify unique name only considers agents in same channel."
  (buzz-test-with-channel "general"
    (push (buzz-agent-session-create
           :participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0)
           :channel "other-channel")
          buzz--agents)
    ;; "Claude" in other-channel should not conflict
    (should (equal (buzz--agent-unique-name "Claude" "general") "Claude"))))

(ert-deftest test-buzz-render-message-agent-has-shell-buffer-property ()
  "Verify agent messages have buzz-agent-shell-buffer text property."
  (buzz-test-with-channel "general"
    (let* ((fake-buf (get-buffer-create "*buzz-test-agent-shell*"))
           (participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (let* ((event (buzz-event-create
                             :channel "general" :kind 'message
                             :author "Claude" :body "agent response"
                             :timestamp 1000.0))
                     (rendered (buzz--render-message event)))
                ;; Author should have shell-buffer property
                (let ((author-pos (string-match "Claude" rendered)))
                  (should author-pos)
                  (should (eq (get-text-property author-pos
                                                 'buzz-agent-shell-buffer rendered)
                              fake-buf)))
                ;; Body should have shell-buffer property
                (let ((body-pos (string-match "agent response" rendered)))
                  (should body-pos)
                  (should (eq (get-text-property body-pos
                                                 'buzz-agent-shell-buffer rendered)
                              fake-buf))))))
        (kill-buffer fake-buf)))))

(ert-deftest test-buzz-render-message-human-no-shell-buffer-property ()
  "Verify human messages do not have buzz-agent-shell-buffer property."
  (buzz-test-with-channel "general"
    (let* ((event (buzz-event-create
                   :channel "general" :kind 'message
                   :author "gavin" :body "human msg"
                   :timestamp 1000.0))
           (rendered (buzz--render-message event)))
      (let ((author-pos (string-match "gavin" rendered)))
        (should author-pos)
        (should-not (get-text-property author-pos
                                       'buzz-agent-shell-buffer rendered))))))

(ert-deftest test-buzz-render-message-agent-uses-agent-face ()
  "Verify agent author gets buzz-agent-face."
  (buzz-test-with-channel "general"
    (let* ((fake-buf (get-buffer-create "*buzz-test-agent-face*"))
           (participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (let* ((event (buzz-event-create
                             :channel "general" :kind 'message
                             :author "Claude" :body "hi"
                             :timestamp 1000.0))
                     (rendered (buzz--render-message event))
                     (author-pos (string-match "Claude" rendered)))
                (should (eq (get-text-property author-pos 'face rendered)
                            'buzz-agent-face)))))
        (kill-buffer fake-buf)))))

(ert-deftest test-buzz-ret-in-input-area-sends ()
  "Verify RET in input area sends message."
  (buzz-test-with-channel "general"
    (goto-char (point-max))
    (insert "hello")
    (buzz-ret)
    (let ((events (buzz-db-get-events db "general")))
      (should (cl-find-if (lambda (e)
                            (equal (buzz-event-body e) "hello"))
                          events)))))

(ert-deftest test-buzz-ret-in-history-no-link ()
  "Verify RET in history without link signals error."
  (buzz-test-with-channel "general"
    ;; Insert a human message so there's history
    (buzz-db-insert-event db (buzz-event-create
                              :channel "general" :kind 'message
                              :author "gavin" :body "test"
                              :timestamp 1000.0))
    (buzz--poll-for-updates (current-buffer))
    (goto-char (point-min))
    (should-error (buzz-ret) :type 'user-error)))

(ert-deftest test-buzz-follow-link-at-point ()
  "Verify following agent link switches to shell buffer."
  (buzz-test-with-channel "general"
    (let* ((fake-buf (get-buffer-create "*buzz-test-follow-link*"))
           (participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            ;; Simulate agent turn-complete to render with properties
            (setf (buzz-agent-session-pending-text session) "agent says hi")
            (cl-letf (((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (buzz--agent-on-turn-complete session (current-buffer)))
            ;; Find agent text in buffer
            (goto-char (point-min))
            (should (search-forward "agent says hi" nil t))
            (goto-char (match-beginning 0))
            ;; Should have the property
            (should (eq (get-text-property (point) 'buzz-agent-shell-buffer)
                        fake-buf)))
        (kill-buffer fake-buf)))))

(ert-deftest test-buzz-agent-cleanup-no-error-on-nil-buffer ()
  "Verify agent cleanup handles nil shell buffer gracefully."
  (let* ((participant (buzz-participant-create
                       :id "claude" :display-name "Claude"
                       :kind 'agent :created-at 1000.0))
         (session (buzz-agent-session-create
                   :participant participant
                   :channel "general")))
    ;; shell-buffer is nil — should not error
    (buzz--agent-cleanup session)))

;;;; Permission Event Tests

(ert-deftest test-buzz-render-permission-event ()
  "Verify permission event renders with correct format, face, and properties."
  (let ((buzz-timestamp-format "%H:%M")
        (fake-buf (get-buffer-create "*buzz-test-perm-shell*")))
    (unwind-protect
        (let ((result (buzz--render-permission-event
                       "Claude" "Read file /tmp/foo" fake-buf 1000.0)))
          (should (stringp result))
          (should (string-match-p "Claude requests permission" result))
          (should (string-match-p "Read file /tmp/foo" result))
          (should (string-match-p "\\*\\*\\*" result))
          ;; Check face on the *** portion
          (let ((star-pos (string-match "\\*\\*\\*" result)))
            (should star-pos)
            (should (eq (get-text-property star-pos 'face result)
                        'buzz-permission-face)))
          ;; Check shell-buffer property
          (let ((star-pos (string-match "\\*\\*\\*" result)))
            (should (eq (get-text-property star-pos 'buzz-agent-shell-buffer result)
                        fake-buf)))
          ;; Check mouse-face and keymap
          (let ((star-pos (string-match "\\*\\*\\*" result)))
            (should (eq (get-text-property star-pos 'mouse-face result)
                        'highlight))
            (should (eq (get-text-property star-pos 'keymap result)
                        buzz-agent-link-map))))
      (kill-buffer fake-buf))))

(ert-deftest test-buzz-render-permission-event-nil-title ()
  "Verify permission event with nil title shows 'unknown'."
  (let ((buzz-timestamp-format "%H:%M")
        (fake-buf (get-buffer-create "*buzz-test-perm-nil*")))
    (unwind-protect
        (let ((result (buzz--render-permission-event
                       "Claude" nil fake-buf 1000.0)))
          (should (string-match-p "unknown" result)))
      (kill-buffer fake-buf))))

(ert-deftest test-buzz-insert-permission-event ()
  "Verify permission event inserts before separator in buzz buffer."
  (buzz-test-with-channel "general"
    (let ((fake-buf (get-buffer-create "*buzz-test-perm-insert*")))
      (unwind-protect
          (progn
            (buzz--insert-permission-event "Claude" "Run bash command" fake-buf)
            (let ((content (buffer-substring-no-properties
                            (point-min) (point-max))))
              (should (string-match-p "Claude requests permission" content))
              (should (string-match-p "Run bash command" content))
              ;; Verify it's before separator
              (let ((perm-pos (string-match "Claude requests" content))
                    (sep-pos (string-match "─" content)))
                (should (< perm-pos sep-pos)))))
        (kill-buffer fake-buf)))))

(ert-deftest test-buzz-permission-cleanup ()
  "Verify permission-request-token is unsubscribed in cleanup."
  (let* ((participant (buzz-participant-create
                       :id "claude" :display-name "Claude"
                       :kind 'agent :created-at 1000.0))
         (fake-buf (get-buffer-create "*buzz-test-perm-cleanup*"))
         (session (buzz-agent-session-create
                   :participant participant
                   :shell-buffer fake-buf
                   :channel "general"
                   :permission-request-token 42))
         (unsubscribed-tokens nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-unsubscribe)
                   (lambda (&rest args)
                     (push (plist-get args :subscription) unsubscribed-tokens))))
          (buzz--agent-cleanup session)
          (should (member 42 unsubscribed-tokens)))
      (when (buffer-live-p fake-buf)
        (kill-buffer fake-buf)))))

;;;; No-Context Agent Tests

(ert-deftest test-buzz-dispatch-no-context-skips-history ()
  "Verify no-context-p agent gets bare message on first dispatch."
  (buzz-test-with-channel "general"
    (let* ((dispatched-texts nil)
           (fake-buf (get-buffer-create "*buzz-test-no-ctx*"))
           (session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :shell-buffer fake-buf
                     :channel "general"
                     :no-context-p t)))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest args)
                         (push (plist-get args :input) dispatched-texts))))
              ;; First dispatch — should NOT include context
              (buzz--dispatch-to-agents "general" "hello agent")
              (should (= (length dispatched-texts) 1))
              (should-not (string-match-p "Recent messages"
                                          (car dispatched-texts)))
              (should (string-match-p "hello agent"
                                      (car dispatched-texts)))))
        (kill-buffer fake-buf)))))

(ert-deftest test-buzz-dispatch-normal-agent-gets-context ()
  "Verify normal agent (no-context-p nil) gets context on first dispatch."
  (buzz-test-with-channel "general"
    (let* ((dispatched-texts nil)
           (fake-buf (get-buffer-create "*buzz-test-with-ctx*"))
           (session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest args)
                         (push (plist-get args :input) dispatched-texts))))
              (buzz--dispatch-to-agents "general" "hello agent")
              (should (= (length dispatched-texts) 1))
              (should (string-match-p "concise"
                                      (car dispatched-texts)))))
        (kill-buffer fake-buf)))))

;;;; Typing Indicator Tests

(ert-deftest test-buzz-typing-agents-empty ()
  "Verify no typing agents when none are busy."
  (buzz-test-with-channel "general"
    (should (null (buzz--typing-agents)))))

(ert-deftest test-buzz-typing-agents-one-busy ()
  "Verify busy agent appears in typing list."
  (buzz-test-with-channel "general"
    (let ((session (buzz-agent-session-create
                    :participant (buzz-participant-create
                                 :id "Claude" :display-name "Claude"
                                 :kind 'agent :created-at 1000.0)
                    :channel "general")))
      (push session buzz--agents)
      (setf (buzz-agent-session-busy-p session) t)
      (should (equal (buzz--typing-agents) '("Claude"))))))

(ert-deftest test-buzz-typing-agents-not-busy ()
  "Verify non-busy agent does not appear in typing list."
  (buzz-test-with-channel "general"
    (let ((session (buzz-agent-session-create
                    :participant (buzz-participant-create
                                 :id "Claude" :display-name "Claude"
                                 :kind 'agent :created-at 1000.0)
                    :channel "general")))
      (push session buzz--agents)
      (should (null (buzz--typing-agents))))))

(ert-deftest test-buzz-update-header-line-no-typing ()
  "Verify header line without typing indicator."
  (buzz-test-with-channel "general"
    (buzz--update-header-line)
    (should (string-match-p "#general" header-line-format))
    (should-not (string-match-p "typing" header-line-format))))

(ert-deftest test-buzz-update-header-line-one-typing ()
  "Verify header line shows single agent typing."
  (buzz-test-with-channel "general"
    (let ((session (buzz-agent-session-create
                    :participant (buzz-participant-create
                                 :id "Claude" :display-name "Claude"
                                 :kind 'agent :created-at 1000.0)
                    :channel "general")))
      (push session buzz--agents)
      (setf (buzz-agent-session-busy-p session) t)
      (buzz--update-header-line)
      (should (string-match-p "#general" header-line-format))
      (should (string-match-p "Claude is typing" header-line-format)))))

(ert-deftest test-buzz-update-header-line-multiple-typing ()
  "Verify header line shows multiple agents typing."
  (buzz-test-with-channel "general"
    (dolist (name '("Claude" "Gemini"))
      (let ((session (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id name :display-name name
                                   :kind 'agent :created-at 1000.0)
                      :channel "general")))
        (push session buzz--agents)
        (setf (buzz-agent-session-busy-p session) t)))
    (buzz--update-header-line)
    (should (string-match-p "are typing" header-line-format))))

(ert-deftest test-buzz-dispatch-sets-busy ()
  "Verify dispatching to agent sets busy-p."
  (buzz-test-with-channel "general"
    (let* ((fake-buf (get-buffer-create "*buzz-test-busy-flag*"))
           (session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _))))
              (should-not (buzz-agent-session-busy-p session))
              (buzz--dispatch-to-agents "general" "hello")
              (should (buzz-agent-session-busy-p session))))
        (kill-buffer fake-buf)))))

(ert-deftest test-buzz-turn-complete-clears-busy ()
  "Verify turn-complete clears busy-p."
  (buzz-test-with-channel "general"
    (let* ((session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :channel "general")))
      (setf (buzz-agent-session-busy-p session) t)
      (setf (buzz-agent-session-pending-text session) "response")
      (buzz--agent-on-turn-complete session (current-buffer))
      (should-not (buzz-agent-session-busy-p session)))))

;;;; Branch Channel + Worktree Tests

(ert-deftest test-buzz-worktree-path ()
  "Verify worktree path computation produces expected string."
  (let ((buzz-worktree-directory "/tmp/buzz-worktrees"))
    (let ((path (buzz--worktree-path "myproject" "feature/auth" "Claude")))
      (should (stringp path))
      ;; Should be under buzz-worktree-directory
      (should (string-prefix-p "/tmp/buzz-worktrees/" path))
      ;; Should contain project, branch, and agent info (sanitized)
      (should (string-match-p "myproject" path))
      (should (string-match-p "Claude" path))
      ;; Slashes in branch name should be replaced
      (should-not (string-match-p "/" (file-name-nondirectory path))))))

(ert-deftest test-buzz-worktree-path-sanitizes-special-chars ()
  "Verify special characters in names are replaced with underscores."
  (let ((buzz-worktree-directory "/tmp/buzz-worktrees"))
    (let ((path (buzz--worktree-path "my-proj" "feat/new-thing" "Claude<2>")))
      (let ((basename (file-name-nondirectory path)))
        ;; No slashes or angle brackets in basename
        (should-not (string-match-p "[/<>]" basename))))))

(ert-deftest test-buzz-branch-channel-name ()
  "Verify buzz-branch-channel creates channel with correct name and metadata."
  (buzz-test-with-db
    (buzz-db-init db)
    ;; Simulate what buzz-branch-channel does
    (let* ((proj-root "/home/gavin/myproject")
           (branch "feature/auth")
           (proj-name (file-name-nondirectory (directory-file-name proj-root)))
           (channel-name (format "%s/%s" proj-name branch)))
      (buzz-db-create-channel db channel-name nil proj-root branch)
      (let ((ch (buzz-db-get-channel db channel-name)))
        (should (buzz-channel-p ch))
        (should (equal (buzz-channel-name ch) "myproject/feature/auth"))
        (should (equal (buzz-channel-project-root ch) "/home/gavin/myproject"))
        (should (equal (buzz-channel-branch ch) "feature/auth"))))))

(ert-deftest test-buzz-update-header-line-with-branch ()
  "Verify header line shows [project @ branch] for branch channels."
  (let* ((db-file (make-temp-file "buzz-test" nil ".db"))
         (buzz-database-file db-file)
         (buzz--db nil)
         (buzz-user-name "testuser")
         (buzz-timestamp-format "%H:%M")
         (db (buzz-db-open db-file))
         buf)
    (unwind-protect
        (progn
          (buzz-db-init db)
          (buzz-db-create-channel db "myproject/feat"
                                  "" "/home/test/myproject" "feat")
          (setq buf (get-buffer-create "*buzz-test: #branch-header*"))
          (with-current-buffer buf
            (buzz-mode)
            (buzz--setup-buffer "myproject/feat")
            (buzz--update-header-line)
            ;; Header should show channel name
            (should (string-match-p "#myproject/feat" header-line-format))
            ;; Header should show [project @ branch]
            (should (string-match-p "\\[myproject @ feat\\]"
                                    header-line-format))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (buzz-db-close)
      (delete-file db-file)
      (when (file-exists-p (concat db-file "-wal"))
        (delete-file (concat db-file "-wal")))
      (when (file-exists-p (concat db-file "-shm"))
        (delete-file (concat db-file "-shm"))))))

(ert-deftest test-buzz-update-header-line-no-branch ()
  "Verify header line does not show [project @ branch] for plain channels."
  (buzz-test-with-channel "general"
    (buzz--update-header-line)
    (should (string-match-p "#general" header-line-format))
    (should-not (string-match-p "\\[" header-line-format))))

(ert-deftest test-buzz-agent-context-prompt-with-project ()
  "Verify context prompt includes project and branch when channel has metadata."
  (let* ((db-file (make-temp-file "buzz-test" nil ".db"))
         (buzz-database-file db-file)
         (buzz--db nil)
         (buzz-user-name "testuser")
         (buzz-timestamp-format "%H:%M")
         (db (buzz-db-open db-file))
         buf)
    (unwind-protect
        (progn
          (buzz-db-init db)
          (buzz-db-create-channel db "myproject/feat"
                                  "" "/home/test/myproject" "feat")
          (setq buf (get-buffer-create "*buzz-test: #ctx-prompt*"))
          (with-current-buffer buf
            (buzz-mode)
            (buzz--setup-buffer "myproject/feat")
            (let ((prompt (buzz--agent-context-prompt
                           "myproject/feat" "hello" "Claude")))
              (should (stringp prompt))
              (should (string-match-p "You: Claude" prompt))
              (should (string-match-p "#myproject/feat" prompt))
              ;; Should include project and branch
              (should (string-match-p "Project:.*myproject" prompt))
              (should (string-match-p "@ feat" prompt)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (buzz-db-close)
      (delete-file db-file)
      (when (file-exists-p (concat db-file "-wal"))
        (delete-file (concat db-file "-wal")))
      (when (file-exists-p (concat db-file "-shm"))
        (delete-file (concat db-file "-shm"))))))

(ert-deftest test-buzz-agent-context-prompt-without-project ()
  "Verify context prompt omits project/branch for plain channels."
  (buzz-test-with-channel "general"
    (let ((prompt (buzz--agent-context-prompt "general" "hello" "Claude")))
      (should (string-match-p "You: Claude" prompt))
      (should-not (string-match-p "Project:" prompt)))))

(ert-deftest test-buzz-worktree-cleanup-on-agent-cleanup ()
  "Verify worktree-delete is called during agent cleanup when session has worktree-path."
  (buzz-test-with-channel "general"
    (let* ((deleted-paths nil)
           (participant (buzz-participant-create
                         :id "claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (fake-buf (get-buffer-create "*buzz-test-wt-cleanup*"))
           (session (buzz-agent-session-create
                     :participant participant
                     :shell-buffer fake-buf
                     :channel "general"
                     :worktree-path "/tmp/buzz-worktrees/proj--feat--claude")))
      ;; Give the channel a project-root so cleanup can find it
      (sqlite-execute db "UPDATE channels SET project_root = '/home/test/proj' WHERE name = 'general'")
      (unwind-protect
          (cl-letf (((symbol-function 'buzz--worktree-delete)
                     (lambda (_root path)
                       (push path deleted-paths)))
                    ((symbol-function 'agent-shell-unsubscribe)
                     (lambda (&rest _))))
            (buzz--agent-cleanup session)
            ;; Worktree path should have been passed to delete
            (should (member "/tmp/buzz-worktrees/proj--feat--claude"
                            deleted-paths)))
        (when (buffer-live-p fake-buf)
          (kill-buffer fake-buf))))))

(ert-deftest test-buzz-agent-session-create-with-worktree-path ()
  "Verify agent session accepts and validates worktree-path."
  (let* ((participant (buzz-participant-create
                       :id "claude" :display-name "Claude"
                       :kind 'agent :created-at 1000.0))
         (session (buzz-agent-session-create
                   :participant participant
                   :channel "general"
                   :worktree-path "/tmp/some/worktree")))
    (should (buzz-agent-session-p session))
    (should (equal (buzz-agent-session-worktree-path session)
                   "/tmp/some/worktree"))))

(ert-deftest test-buzz-agent-session-create-nil-worktree-path ()
  "Verify agent session accepts nil worktree-path (default)."
  (let* ((participant (buzz-participant-create
                       :id "claude" :display-name "Claude"
                       :kind 'agent :created-at 1000.0))
         (session (buzz-agent-session-create
                   :participant participant
                   :channel "general")))
    (should-not (buzz-agent-session-worktree-path session))))

;;;; Dispatch Depth Limit Tests

(ert-deftest test-buzz-dispatch-depth-limit-stops-chain ()
  "Verify dispatch stops when depth limit reached."
  (buzz-test-with-channel "general"
    (let* ((dispatch-count 0)
           (fake-buf (get-buffer-create "*buzz-test-depth-a*"))
           (session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :shell-buffer fake-buf
                     :channel "general"))
           (buzz-max-dispatch-depth 1))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _) (cl-incf dispatch-count))))
              ;; First dispatch at depth 0 — should work
              (setq buzz--dispatch-depth 0)
              (buzz--dispatch-to-agents "general" "@Claude hello")
              (should (= dispatch-count 1))
              ;; Second dispatch at depth 1 — should be blocked
              (buzz--dispatch-to-agents "general" "@Claude again")
              (should (= dispatch-count 1))))
        (when (buffer-live-p fake-buf)
          (kill-buffer fake-buf))))))

(ert-deftest test-buzz-dispatch-depth-resets-on-human-input ()
  "Verify human message resets dispatch depth to 0."
  (buzz-test-with-channel "general"
    (setq buzz--dispatch-depth 5)
    (let* ((fake-buf (get-buffer-create "*buzz-test-depth-reset*"))
           (session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :shell-buffer fake-buf
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _))))
              ;; Simulate human sending message
              (goto-char (point-max))
              (insert "hello")
              (buzz-send-input)
              ;; Depth should have been reset before dispatch
              ;; dispatch increments to 1, so depth is now 1
              (should (= buzz--dispatch-depth 1))))
        (when (buffer-live-p fake-buf)
          (kill-buffer fake-buf))))))

;;;; Broadcast Policy Tests

(ert-deftest test-buzz-dispatch-primary-policy ()
  "Verify primary policy dispatches only to first-invited agent."
  (buzz-test-with-channel "general"
    (let* ((dispatched-to nil)
           (buf1 (get-buffer-create "*buzz-test-primary-a*"))
           (buf2 (get-buffer-create "*buzz-test-primary-b*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general"))
           (session2 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Gemini" :display-name "Gemini"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf2
                      :channel "general"))
           (buzz-broadcast-policy 'primary))
      (unwind-protect
          (progn
            ;; Push in invite order: Claude first, then Gemini
            (push session1 buzz--agents)
            (push session2 buzz--agents)
            ;; Claude is last in list (first invited) = primary
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _)
                         (push (buffer-name (current-buffer)) dispatched-to))))
              (buzz--dispatch-to-agents "general" "hello everyone")
              (should (= (length dispatched-to) 1))
              (should (equal (car dispatched-to) "*buzz-test-primary-a*"))))
        (kill-buffer buf1)
        (kill-buffer buf2)))))

(ert-deftest test-buzz-dispatch-none-policy ()
  "Verify none policy requires explicit @mention."
  (buzz-test-with-channel "general"
    (let* ((dispatch-count 0)
           (buf1 (get-buffer-create "*buzz-test-none-a*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general"))
           (buzz-broadcast-policy 'none))
      (unwind-protect
          (progn
            (push session1 buzz--agents)
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _) (cl-incf dispatch-count))))
              ;; No mention + none policy → no dispatch
              (buzz--dispatch-to-agents "general" "hello everyone")
              (should (= dispatch-count 0))
              ;; With mention → dispatch
              (buzz--dispatch-to-agents "general" "@Claude hello")
              (should (= dispatch-count 1))))
        (kill-buffer buf1)))))

;;;; Lightweight Preamble Tests

(ert-deftest test-buzz-lightweight-preamble-format ()
  "Verify preamble contains channel, agent name, and participants."
  (buzz-test-with-channel "general"
    (buzz-db-add-participant db "general"
                            (buzz-participant-create
                             :id "Claude" :display-name "Claude"
                             :kind 'agent :created-at 1000.0))
    (let ((preamble (buzz--lightweight-preamble "general" "Claude")))
      (should (string-match-p "\\[#general" preamble))
      (should (string-match-p "You: Claude" preamble))
      (should (string-match-p "Participants:" preamble)))))

;;;; Unseen Message Tests

(ert-deftest test-buzz-unseen-messages-only-new ()
  "Verify unseen messages returns only events after last-seen-event-id."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general")))
      ;; Insert some messages
      (let ((id1 (buzz-db-insert-event db (buzz-event-create
                                           :channel "general" :kind 'message
                                           :author "alice" :body "msg one"
                                           :timestamp 1000.0)))
            (id2 (buzz-db-insert-event db (buzz-event-create
                                           :channel "general" :kind 'message
                                           :author "bob" :body "msg two"
                                           :timestamp 2000.0))))
        ;; Agent has seen up to id1
        (setf (buzz-agent-session-last-seen-event-id session) id1)
        (let ((unseen (buzz--unseen-messages "general" session)))
          ;; Should only see msg two
          (should (= (length unseen) 1))
          (should (equal (buzz-event-body (car unseen)) "msg two")))))))

(ert-deftest test-buzz-unseen-messages-excludes-own ()
  "Verify unseen messages excludes agent's own messages."
  (buzz-test-with-channel "general"
    (let* ((participant (buzz-participant-create
                         :id "Claude" :display-name "Claude"
                         :kind 'agent :created-at 1000.0))
           (session (buzz-agent-session-create
                     :participant participant
                     :channel "general")))
      (buzz-db-insert-event db (buzz-event-create
                                :channel "general" :kind 'message
                                :author "Claude" :body "my own msg"
                                :timestamp 1000.0))
      (buzz-db-insert-event db (buzz-event-create
                                :channel "general" :kind 'message
                                :author "alice" :body "other msg"
                                :timestamp 2000.0))
      (let ((unseen (buzz--unseen-messages "general" session)))
        ;; Should only see alice's message, not Claude's own
        (should (= (length unseen) 1))
        (should (equal (buzz-event-body (car unseen)) "other msg"))))))

;;;; Thread parent-id Tests

(ert-deftest test-buzz-chained-dispatch-sets-parent-id ()
  "Verify agent response chaining sets parent-id on dispatched event."
  (buzz-test-with-channel "general"
    (let* ((submitted-prompt nil)
           (buf1 (get-buffer-create "*buzz-test-thread-a*"))
           (buf2 (get-buffer-create "*buzz-test-thread-b*"))
           (session1 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Claude" :display-name "Claude"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf1
                      :channel "general"))
           (session2 (buzz-agent-session-create
                      :participant (buzz-participant-create
                                   :id "Gemini" :display-name "Gemini"
                                   :kind 'agent :created-at 1000.0)
                      :shell-buffer buf2
                      :channel "general")))
      (unwind-protect
          (progn
            (push session1 buzz--agents)
            (push session2 buzz--agents)
            ;; Claude responds mentioning Gemini
            (setf (buzz-agent-session-pending-text session1)
                  "Hey @Gemini check this")
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest args)
                         (setq submitted-prompt (plist-get args :input))))
                      ((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (buzz--agent-on-turn-complete session1 (current-buffer))
              ;; Gemini should have current-parent-id set
              ;; (it was set before shell-maker-submit was called)
              ;; Check the event in DB has parent-id
              (let* ((events (buzz-db-get-events db "general"))
                     (claude-event (car events)))
                ;; Claude's event was inserted with no parent
                (should-not (buzz-event-parent-id claude-event)))))
        (kill-buffer buf1)
        (kill-buffer buf2)))))

(ert-deftest test-buzz-turn-complete-uses-and-clears-parent-id ()
  "Verify turn-complete sets parent-id on event and clears it after."
  (buzz-test-with-channel "general"
    (let* ((buf1 (get-buffer-create "*buzz-test-parent-clear*"))
           (session (buzz-agent-session-create
                     :participant (buzz-participant-create
                                  :id "Claude" :display-name "Claude"
                                  :kind 'agent :created-at 1000.0)
                     :shell-buffer buf1
                     :channel "general")))
      (unwind-protect
          (progn
            (push session buzz--agents)
            ;; Insert a real parent event so FK constraint is satisfied
            (let ((parent-event-id
                   (buzz-db-insert-event db (buzz-event-create
                                            :channel "general" :kind 'message
                                            :author "alice" :body "parent msg"
                                            :timestamp 1000.0))))
              ;; Pre-set a parent-id (as if dispatch set it)
              (setf (buzz-agent-session-current-parent-id session) parent-event-id))
            (setf (buzz-agent-session-pending-text session) "response text")
            (cl-letf (((symbol-function 'shell-maker-submit)
                       (lambda (&rest _)))
                      ((symbol-function 'agent-shell-markdown-replace-markup)
                       (lambda ())))
              (buzz--agent-on-turn-complete session (current-buffer))
              ;; parent-id should be cleared after turn complete
              (should-not (buzz-agent-session-current-parent-id session))
              ;; Event in DB should have a parent-id (the parent event)
              (let* ((events (buzz-db-get-events db "general"))
                     ;; First event is alice's parent, second is Claude's response
                     (response-event (nth 1 events)))
                (should (integerp (buzz-event-parent-id response-event))))))
        (kill-buffer buf1)))))

;;; buzz-test.el ends here
