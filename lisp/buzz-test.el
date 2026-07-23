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

;;; buzz-test.el ends here
