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

;;;; Identity

(defun buzz-current-participant ()
  "Return a `buzz-participant' for the current user."
  (buzz-participant-create
   :id buzz-user-name
   :display-name buzz-user-name
   :kind 'human
   :created-at (float-time)))

(provide 'buzz)
;;; buzz.el ends here
