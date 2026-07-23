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

;;; buzz-test.el ends here
