;;; t3-agent-thread.el --- T3 Code thread buffer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/t3-agent.el

;; This program is free software: you can redistribute it and/or modify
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

;; The buffer of one thread: it follows the thread with `t3wire thread
;; follow-events', shows its timeline, and answers requests, stops runs
;; and opens the files, diffs and subagent threads in it.

;;; Code:

(require 'bookmark)
(require 'button)
(require 'cl-lib)
(require 'crm)
(require 'seq)
(require 'subr-x)
(require 't3-agent-core)
(require 't3-agent-timeline)
(require 'url-util)

(declare-function t3-agent-compose-open "t3-agent-compose")
(declare-function t3-agent-compose-deliver "t3-agent-compose")
(declare-function t3-agent-compose-add-context "t3-agent-compose")
(declare-function t3-agent-compose-insert-context "t3-agent-compose")
(declare-function t3-agent-list-neighbor "t3-agent-list")

(defvar crm-separator)

(defvar-local t3-agent-thread--server nil
  "Name of the server of the thread.")

(defvar-local t3-agent-thread--id nil
  "Id of the thread.")

(defvar-local t3-agent-thread--title nil
  "Title of the thread.")

(defvar-local t3-agent-thread--timeline nil
  "Timeline that the buffer shows.")

(defvar-local t3-agent-thread--staging nil
  "Timeline of a snapshot that is still arriving, or nil.")

(defvar-local t3-agent-thread--stream nil
  "Subscription to the thread.")

(defvar-local t3-agent-thread--sequence nil
  "Sequence of the last change that was applied, or nil.")

(defvar-local t3-agent-thread--state 'connecting
  "State of the subscription: `connecting', `live', `retrying' or `failed'.")

(defvar-local t3-agent-thread--error nil
  "Reason why the subscription stopped, or nil.")

(defvar-local t3-agent-thread--draw-timer nil
  "Timer of the next redraw, or nil.")

(defvar-local t3-agent-thread--clock nil
  "Timer that updates the running time every second, or nil.")

(defun t3-agent-thread-buffer (name thread-id)
  "Return the buffer of THREAD-ID on the server NAME, or nil."
  (seq-find (lambda (buffer)
              (and (equal (buffer-local-value 't3-agent-thread--id buffer) thread-id)
                   (equal (buffer-local-value 't3-agent-thread--server buffer) name)))
            (buffer-list)))

(defun t3-agent-thread--row ()
  "Return the row of the thread in the thread lists, or nil."
  (t3-agent--shell-thread t3-agent-thread--server t3-agent-thread--id))

(defun t3-agent-thread--server ()
  "Return the configured server of the thread."
  (t3-agent--server t3-agent-thread--server))

(defun t3-agent-thread-active-run-id (name thread-id)
  "Return the id of the active run of THREAD-ID on the server NAME, or nil."
  (let* ((buffer (t3-agent-thread-buffer name thread-id))
         (timeline (and buffer (eq (buffer-local-value 't3-agent-thread--state buffer) 'live)
                        (buffer-local-value 't3-agent-thread--timeline buffer))))
    (if timeline
        (alist-get 'id (t3-agent-timeline-active-run timeline))
      (alist-get 'activeRunId (t3-agent--shell-thread name thread-id)))))

(defun t3-agent-thread-selection (name thread-id)
  "Return the model selection of THREAD-ID on the server NAME, or nil."
  (let ((buffer (t3-agent-thread-buffer name thread-id)))
    (alist-get 'modelSelection
               (or (and buffer (t3-agent-timeline-thread
                                (buffer-local-value 't3-agent-thread--timeline buffer)))
                   (t3-agent--shell-thread name thread-id)))))

(defun t3-agent-thread--directory ()
  "Return the directory on the server in which the thread works, or nil."
  (let ((thread (or (t3-agent-timeline-thread t3-agent-thread--timeline)
                    (t3-agent-thread--row))))
    (or (alist-get 'worktreePath thread)
        (t3-agent--project-directory
         (t3-agent--shell-project t3-agent-thread--server (alist-get 'projectId thread))))))


;;; Following the thread

(defun t3-agent-thread--connect ()
  "Follow the thread, after the last change that was applied if any."
  (t3-agent--stream-stop t3-agent-thread--stream)
  (when t3-agent-thread--staging
    ;; Changes after an unfinished snapshot make no sense without it.
    (setq t3-agent-thread--sequence nil
          t3-agent-thread--staging nil))
  (setq t3-agent-thread--state 'connecting
        t3-agent-thread--error nil)
  (let* ((buffer (current-buffer))
         (in-buffer (lambda (function)
                      (lambda (argument)
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer (funcall function argument)))))))
    (setq t3-agent-thread--stream
          (t3-agent--follow
           (t3-agent-thread--server)
           (append (list "thread" "follow-events" "--thread-id" t3-agent-thread--id
                         "--omit-collections" "turnItems" "nodes")
                   (when t3-agent-thread--sequence
                     (list "--after-sequence" (number-to-string t3-agent-thread--sequence))))
           (funcall in-buffer #'t3-agent-thread--record)
           (funcall in-buffer #'t3-agent-thread--stopped))))
  (t3-agent-thread--update-header))

(defun t3-agent-thread--stopped (message)
  "Show that the subscription ended because of MESSAGE."
  (setq t3-agent-thread--state 'failed
        t3-agent-thread--error message)
  (t3-agent-thread--update-header))

(defun t3-agent-thread--record (record)
  "Apply the stream RECORD to the thread."
  (let ((sequence (alist-get 'Sequence record)))
    (pcase (alist-get 'Type record)
      ("connected"
       (t3-agent--check-server-version (t3-agent-thread--server) record))
      ("retrying"
       (setq t3-agent-thread--state 'retrying
             t3-agent-thread--error (alist-get 'Message record))
       (t3-agent-thread--update-header))
      ("reset"
       (setq t3-agent-thread--staging
             (t3-agent-timeline-create nil t3-agent-thread--timeline)))
      ("entity"
       (when t3-agent-thread--staging
         (t3-agent-timeline-apply-entity t3-agent-thread--staging
                                         (alist-get 'Collection record)
                                         (alist-get 'Value record))))
      ("synchronized"
       (when sequence (setq t3-agent-thread--sequence sequence))
       (when t3-agent-thread--staging
         (setq t3-agent-thread--timeline t3-agent-thread--staging
               t3-agent-thread--staging nil))
       (setq t3-agent-thread--state 'live
             t3-agent-thread--error nil)
       (t3-agent-thread--draw))
      ("event"
       (when sequence (setq t3-agent-thread--sequence sequence))
       (t3-agent-thread--event (alist-get 'Event record))))))

(defun t3-agent-thread--event (event)
  "Apply the domain EVENT to the thread."
  (let ((timeline (or t3-agent-thread--staging t3-agent-thread--timeline))
        (owner (alist-get 'threadId event)))
    (when (or (null owner) (equal owner t3-agent-thread--id))
      (let* ((run (and (equal (alist-get 'type event) "run.updated")
                       (t3-agent-timeline--unwrap (or (alist-get 'payload event) event) 'run)))
             (known (and run (gethash (alist-get 'id run) (t3-agent-timeline-runs timeline)))))
        (when (t3-agent-timeline-apply-event timeline event)
          (t3-agent-thread--schedule))
        (when (and known
                   (equal (alist-get 'status run) "completed")
                   (not (equal (alist-get 'status known) "completed"))
                   (eq (window-buffer (selected-window)) (current-buffer)))
          (t3-agent-thread--visit run))))))

(defun t3-agent-thread--visit (run &optional opened)
  "Mark the thread as read when `t3-agent-auto-visit' is non-nil.
RUN is the run that you have seen finish, or nil.  OPENED means that you
opened the thread."
  (when t3-agent-auto-visit
    (vow-catch
     (t3-agent--visit
      (t3-agent-thread--server) t3-agent-thread--id
      (append (list (alist-get 'completedAt run)
                    (alist-get 'completedAt
                               (t3-agent-timeline-latest-run t3-agent-thread--timeline))
                    (alist-get 'updatedAt (t3-agent-timeline-thread t3-agent-thread--timeline)))
              (t3-agent--thread-times (t3-agent-thread--row)))
      opened t)
     #'t3-agent--report)))


;;; Drawing

(defun t3-agent-thread--schedule ()
  "Draw the thread soon, once for all changes until then."
  (unless t3-agent-thread--draw-timer
    (setq t3-agent-thread--draw-timer
          (run-with-timer 0.05 nil
                          (lambda (buffer)
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (setq t3-agent-thread--draw-timer nil)
                                (t3-agent-thread--draw))))
                          (current-buffer)))))

(defun t3-agent-thread--draw ()
  "Draw the changes of the thread."
  (when t3-agent-thread--draw-timer
    (cancel-timer t3-agent-thread--draw-timer)
    (setq t3-agent-thread--draw-timer nil))
  (let ((title (alist-get 'title (t3-agent-timeline-thread t3-agent-thread--timeline)))
        (directory (t3-agent-thread--directory)))
    (unless (equal directory (t3-agent-timeline-directory t3-agent-thread--timeline))
      (setf (t3-agent-timeline-directory t3-agent-thread--timeline) directory))
    (when (and title (not (equal title t3-agent-thread--title)))
      (setq t3-agent-thread--title title)
      (rename-buffer (t3-agent-thread--buffer-name title) t)))
  (t3-agent-timeline-draw t3-agent-thread--timeline)
  (t3-agent-thread--update-header))

(defun t3-agent-thread--buffer-name (title)
  "Return the name of the buffer of a thread called TITLE."
  (format "*t3: %s*" (t3-agent--buffer-title title)))

(defun t3-agent-thread--shell-changed ()
  "Show what a change of the thread lists means for this thread."
  (if (equal (t3-agent-thread--directory)
             (t3-agent-timeline-directory t3-agent-thread--timeline))
      (t3-agent-thread--update-header)
    (t3-agent-thread--schedule)))

(defun t3-agent-thread--status ()
  "Return the status of the thread as (TEXT . FACE)."
  (let* ((timeline t3-agent-thread--timeline)
         (requests (t3-agent-timeline-pending-requests timeline))
         (run (t3-agent-timeline-active-run timeline))
         (latest (t3-agent-timeline-latest-run timeline))
         (row (t3-agent-thread--row)))
    (cond ((seq-some (lambda (request) (not (t3-agent-timeline-user-input-p request))) requests)
           '("Approval" . t3-agent-attention))
          (requests '("Input" . t3-agent-attention))
          ((and run (or (equal (alist-get 'status run) "waiting")
                        (alist-get 'blockedOnThreadWait row)))
           '("Waiting" . t3-agent-dim))
          (run (cons (concat "Running "
                             (t3-agent--elapsed (or (alist-get 'workStartedAt run)
                                                    (alist-get 'startedAt run)
                                                    (alist-get 'requestedAt run))))
                     't3-agent-running))
          ((equal (alist-get 'status latest) "queued") '("Queued" . t3-agent-dim))
          ((equal (alist-get 'status latest) "failed") '("Failed" . t3-agent-failed))
          ((and row (eq (t3-agent--thread-status row) 'waiting)) '("Waiting" . t3-agent-dim))
          (t '("Idle" . t3-agent-dim)))))

(defun t3-agent-thread--hints ()
  "Return the key hints that make sense now, the most useful one first."
  (let ((timeline t3-agent-thread--timeline))
    (delq nil
          (list (t3-agent--key-hint "c" "compose")
                (when (t3-agent-timeline-pending-requests timeline)
                  (t3-agent--key-hint "a" "answer"))
                (when (t3-agent-timeline-active-run timeline)
                  (t3-agent--key-hint "s" "stop"))
                (t3-agent--key-hint "TAB" "fold")
                (t3-agent--key-hint "?" "help")))))

(defun t3-agent-thread--header ()
  "Return the header line of the thread, which fits into its window."
  (let* ((width (t3-agent--window-width))
         (status (t3-agent-thread--status))
         (thread (or (t3-agent-timeline-thread t3-agent-thread--timeline) (t3-agent-thread--row)))
         (selection (alist-get 'modelSelection thread))
         (server (and (cdr (t3-agent--servers))
                      (propertize (format "[%s]" t3-agent-thread--server) 'face 't3-agent-server)))
         (title (t3-agent--one-line t3-agent-thread--title width))
         (hints (t3-agent-thread--hints))
         (prefix (if server (concat server " ") ""))
         (prefix-width (string-width prefix)))
    (t3-agent--fit-header
     width
     ;; The title gives way first, so the faces of the server and the title stay apart.
     (list (cons (concat prefix (propertize title 'face 't3-agent-strong)) (+ prefix-width 20))
           (pcase t3-agent-thread--state
             ('connecting (list (propertize "Connecting..." 'face 't3-agent-dim)))
             ((or 'failed 'retrying)
              (cons (propertize (t3-agent--one-line (or t3-agent-thread--error "Not connected"))
                                'face 't3-agent-failed)
                    16))
             (_ (list (propertize (car status) 'face (cdr status)))))
           (cons (if selection (t3-agent--selection-label selection) "") 14))
     (cl-loop for count from (length hints) downto 1
              collect (string-join (seq-take hints count) " ")))))

(defun t3-agent-thread--update-header ()
  "Draw the header line again, and run the clock while a run is active."
  (setq mode-line-process (unless (eq t3-agent-thread--state 'live)
                            (format ":%s" t3-agent-thread--state)))
  (let ((running (and t3-agent-thread--timeline
                      (t3-agent-timeline-active-run t3-agent-thread--timeline))))
    (cond ((and running (not t3-agent-thread--clock))
           (setq t3-agent-thread--clock
                 (run-with-timer 1 1 (lambda (buffer)
                                       (when (get-buffer-window buffer t)
                                         (with-current-buffer buffer
                                           (force-mode-line-update))))
                                 (current-buffer))))
          ((and (not running) t3-agent-thread--clock)
           (cancel-timer t3-agent-thread--clock)
           (setq t3-agent-thread--clock nil))))
  (force-mode-line-update))

(defun t3-agent-thread--close ()
  "Stop the subscription and the timers of the current buffer."
  (t3-agent--stream-stop t3-agent-thread--stream)
  (dolist (timer (list t3-agent-thread--draw-timer t3-agent-thread--clock))
    (when timer (cancel-timer timer)))
  (setq t3-agent-thread--stream nil
        t3-agent-thread--draw-timer nil
        t3-agent-thread--clock nil))


;;; Actions of the timeline

(defun t3-agent-thread--action (action &rest arguments)
  "Carry out ACTION with ARGUMENTS for a button of the timeline."
  (pcase (cons action arguments)
    ('(show-older) (t3-agent-timeline-show-older t3-agent-thread--timeline current-prefix-arg))
    (`(load-item ,id) (t3-agent-thread--load-item id))
    (`(diff ,id) (t3-agent-thread--show-diff id))
    (`(visit ,path ,line) (t3-agent-thread--visit-file path line))
    (`(open-thread ,id) (t3-agent-thread-open t3-agent-thread--server id))
    (`(open-thread-link ,link) (t3-agent-thread--open-link link))
    (`(respond ,id) (t3-agent-thread--respond (t3-agent-thread--request id)))
    (`(decide ,id ,decision) (t3-agent-thread--decide (t3-agent-thread--request id) decision))
    (`(dismiss ,id) (t3-agent-thread--dismiss (t3-agent-thread--request id)))))

(defun t3-agent-thread--linked-id (link)
  "Return the id of the thread that LINK names on this server, or nil.
LINK is a t3-thread URL, which ends with the id of the thread."
  (when (string-match "\\`t3-thread://v[0-9]+/[^/]+/\\([^?#]+\\)" link)
    (let ((id (match-string 1 link)))
      (seq-find (lambda (id) (t3-agent--shell-thread t3-agent-thread--server id))
                (list id (decode-coding-string (url-unhex-string id) 'utf-8))))))

(defun t3-agent-thread--open-link (link)
  "Open the thread that the t3-thread URL LINK names."
  (t3-agent-thread-open t3-agent-thread--server
                        (or (t3-agent-thread--linked-id link)
                            (user-error "The thread list of %s does not have this thread"
                                        t3-agent-thread--server))))

(defun t3-agent-thread--load-item (id &optional done)
  "Read the full item ID from the server and show it.
Call DONE with the item afterwards when it is non-nil."
  (let ((buffer (current-buffer))
        (loading (t3-agent-timeline-loading t3-agent-thread--timeline)))
    (unless (gethash id loading)
      (puthash id t loading)
      (t3-agent-thread--draw)
      (vow-catch
       (vow-then
        (t3-agent--turn-item (t3-agent-thread--server) t3-agent-thread--id id)
        (lambda (item)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (remhash id loading)
              (when-let* ((known (t3-agent-timeline-item t3-agent-thread--timeline id)))
                (puthash id (t3-agent-thread--full-item known item)
                         (t3-agent-timeline-items-by-id t3-agent-thread--timeline)))
              (t3-agent-thread--draw)
              (when done
                (funcall done item))))))
       (lambda (reason)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (remhash id loading)
             (t3-agent-thread--draw)))
         (t3-agent--report reason))))))

(defun t3-agent-thread--full-item (known item)
  "Return the item KNOWN with the fields of the full ITEM.
Nothing is marked as left out any more, so that it is not read again."
  (let ((result (seq-remove (lambda (field)
                              (memq (car field) '(outputOmitted textOmitted promptOmitted
                                                                resultOmitted)))
                            (copy-alist known))))
    (pcase-dolist (`(,key . ,value) item)
      (unless (memq key '(outputOmitted textOmitted promptOmitted resultOmitted))
        (setf (alist-get key result) value)))
    result))

(defun t3-agent-thread--show-diff (id)
  "Show the diff of the file change ID, reading it from the server if needed."
  (let* ((item (t3-agent-timeline-item t3-agent-thread--timeline id))
         (root (t3-agent-thread--directory))
         (path (t3-agent-timeline--relative-path (t3-agent-timeline--change-path item) root))
         (directory (when-let* ((directory root))
                      (t3-agent--resolve-path (t3-agent-thread--server) directory)))
         (show (lambda (item)
                 (if-let* ((text (t3-agent-timeline--diff-text item root)))
                     (t3-agent-timeline-show-diff
                      path text directory
                      (member (alist-get 'status item) '("failed" "error"))
                      (t3-agent-timeline--diff-error-p item))
                   (message "The server has no diff of %s" path)))))
    (if (t3-agent-timeline--diff-text item)
        (funcall show item)
      (t3-agent-thread--load-item id show))))

(defun t3-agent-thread--visit-file (path &optional line)
  "Visit PATH of the server in another window, at LINE if it is non-nil."
  (let ((file (t3-agent--resolve-path (t3-agent-thread--server) path
                                      (t3-agent-thread--directory))))
    (unless (or (file-remote-p file) (file-exists-p file))
      (user-error "No such file: %s" file))
    (find-file-other-window file)
    (when line
      (goto-char (point-min))
      (forward-line (1- line)))))


;;; Requests

(defun t3-agent-thread--request (id)
  "Return the pending request ID, or signal an error."
  (or (seq-find (lambda (request) (equal (alist-get 'id request) id))
                (t3-agent-timeline-pending-requests t3-agent-thread--timeline))
      (user-error "This request is no longer pending")))

(defun t3-agent-thread--request-at-point ()
  "Return the pending request at point, or the oldest one."
  (let ((requests (t3-agent-timeline-pending-requests t3-agent-thread--timeline))
        (id (get-text-property (point) 't3-agent-request)))
    (or (seq-find (lambda (request) (equal (alist-get 'id request) id)) requests)
        (car requests)
        (user-error "Nothing waits for an answer"))))

(defun t3-agent-thread--send-response (request words &optional input)
  "Answer REQUEST with the t3wire WORDS and INPUT and return a vow."
  (vow-catch
   (vow-then (t3-agent--call (t3-agent-thread--server) 'operate
                             (append (list "request" "respond-request"
                                           "--thread-id" t3-agent-thread--id
                                           "--request-id" (alist-get 'id request))
                                     words)
                             input)
             (lambda (_) (message "Answer sent")))
   #'t3-agent--report))

(defun t3-agent-thread--decide (request decision)
  "Answer the approval REQUEST with DECISION.
Ask for a reason when declining and the agent can read one."
  (let ((feedback (when (and (equal decision "decline")
                             (t3-agent--get request 'responseCapability 'supportsFeedback))
                    (string-trim (read-string "Reason (optional): ")))))
    (if (or (null feedback) (string-empty-p feedback))
        (t3-agent-thread--send-response request (list "--decision" decision))
      (t3-agent-thread--send-response
       request (list "--decision" decision "--feedback" "file:///dev/stdin") feedback))))

(defun t3-agent-thread--choice-table (labels notes)
  "Return a completion table of LABELS in this order with their NOTES."
  (let ((metadata `(metadata
                    (display-sort-function . identity)
                    (cycle-sort-function . identity)
                    (annotation-function
                     . ,(lambda (label)
                          (when-let* ((note (cdr (assoc label notes))))
                            (concat "  " (propertize note 'face 'completions-annotations))))))))
    (lambda (string predicate action)
      (if (eq action 'metadata) metadata
        (complete-with-action action labels string predicate)))))

(defun t3-agent-thread--read-answer (question)
  "Read the answer to QUESTION and return it as (ANSWER), or nil to skip it.
ANSWER is a string, or a vector of strings when several choices count."
  (let* ((options (alist-get 'options question))
         (labels (mapcar (lambda (option) (alist-get 'label option)) options))
         (notes (mapcar (lambda (option)
                          (cons (alist-get 'label option) (alist-get 'description option)))
                        options))
         (value (lambda (label)
                  (let ((option (seq-find (lambda (option) (equal (alist-get 'label option) label))
                                          options)))
                    (or (alist-get 'value option) label))))
         (custom (or (not (t3-agent--has-key-p 'allowCustomAnswer question))
                     (alist-get 'allowCustomAnswer question)))
         (optional (and (t3-agent--has-key-p 'required question)
                        (not (alist-get 'required question))))
         (multiple (alist-get 'multiSelect question))
         (prompt (format "%s: %s%s " (or (alist-get 'header question) "Question")
                         (or (alist-get 'question question) "")
                         (if multiple " (several)" "")))
         (table (t3-agent-thread--choice-table labels notes)))
    (cond ((null options)
           (t3-agent-thread--read-until
            (lambda () (read-string prompt (alist-get 'initialAnswer question)))
            (lambda (answer) (unless (string-blank-p answer) (list answer)))
            optional))
          (multiple
           (t3-agent-thread--read-until
            (lambda () (t3-agent-thread--read-several prompt table labels custom))
            (lambda (answers)
              (let ((least (or (alist-get 'minSelections question) 1))
                    (unknown (seq-remove (lambda (answer) (member answer labels)) answers)))
                (cond (unknown (list (string-join answers ", ")))
                      ((and (null answers) (not (alist-get 'required question))) (list []))
                      ((< (length answers) least)
                       (message "Choose at least %d" least)
                       (sit-for 1)
                       nil)
                      (t (list (vconcat (mapcar value answers)))))))
            optional))
          (t
           (t3-agent-thread--read-until
            (lambda () (completing-read prompt table nil (not custom)))
            (lambda (answer)
              (unless (string-blank-p answer) (list (funcall value answer))))
            optional)))))

(defun t3-agent-thread--read-several (prompt table labels custom)
  "Read several of LABELS with PROMPT from the completion TABLE.
Other answers are possible when CUSTOM is non-nil."
  (let ((crm-separator (if (seq-some (lambda (label) (string-search "," label)) labels)
                           (propertize "[ \t]*;[ \t]*" 'separator ";"
                                       'description "semicolon-separated list")
                         crm-separator)))
    (seq-remove #'string-blank-p (completing-read-multiple prompt table nil (not custom)))))

(defun t3-agent-thread--read-until (read accept optional)
  "Call READ until ACCEPT returns non-nil for its value, and return that.
When OPTIONAL is non-nil, return nil at once if ACCEPT does."
  (let (result)
    (while (not (or (setq result (funcall accept (funcall read))) optional)))
    result))

(defun t3-agent-thread--respond (request)
  "Ask for the answer to REQUEST and send it."
  (let* ((item (t3-agent-timeline-request-item t3-agent-thread--timeline request))
         (type (t3-agent-timeline-request-type t3-agent-thread--timeline request)))
    (cond
     ((equal type "message")
      (let ((text (string-trim (read-string "Reply: "))))
        (when (string-empty-p text)
          (user-error "The reply is empty"))
        (vow-catch (vow-then (t3-agent-compose-deliver t3-agent-thread--server t3-agent-thread--id
                                                       text)
                             (lambda (_) (message "Reply sent")))
                   #'t3-agent--report)))
     ((t3-agent-timeline-user-input-p request)
      (let ((answers (seq-keep (lambda (question)
                                 (when-let* ((answer (t3-agent-thread--read-answer question)))
                                   (cons (intern (alist-get 'id question)) (car answer))))
                               (or (alist-get 'questions item)
                                   (user-error "This request has no questions to answer")))))
        (t3-agent-thread--send-response request (list "--answers" "file:///dev/stdin")
                                        (t3-agent--encode-json answers))))
     (t
      (let* ((offered (alist-get 'options item))
             (options (t3-agent-timeline-approval-options t3-agent-thread--timeline request))
             (choices (if offered (mapcar #'cdr options)
                        '("accept" "accept-for-session" "accept-always" "decline" "cancel")))
             (notes (mapcar (lambda (option) (cons (cdr option) (car option))) options)))
        (t3-agent-thread--decide
         request (completing-read "Decision: " (t3-agent-thread--choice-table choices notes)
                                  nil t nil nil (car choices))))))))

(defun t3-agent-thread--dismiss (request)
  "Dismiss the questions of REQUEST."
  (unless (t3-agent-timeline-user-input-p request)
    (user-error "Only questions can be dismissed; decline the approval instead"))
  (vow-catch
   (vow-then (t3-agent--call (t3-agent-thread--server) 'operate
                             (list "request" "dismiss-request" "--thread-id" t3-agent-thread--id
                                   "--request-id" (alist-get 'id request)))
             (lambda (_) (message "Question dismissed")))
   #'t3-agent--report))


;;; Commands

(defun t3-agent-thread-toggle-section ()
  "Fold or open the section at point.
Opening an item whose output was left out reads it from the server."
  (interactive)
  (pcase-let ((`(,key ,header ,folded) (or (t3-agent-timeline-section-at-point)
                                           (user-error "Nothing folds here"))))
    (let ((id (get-text-property header 't3-agent-item)))
      (goto-char header)
      (t3-agent-timeline-set-folded t3-agent-thread--timeline key (not folded))
      (t3-agent-timeline-draw t3-agent-thread--timeline)
      (when (and folded (string-prefix-p "item:" key)
                 (t3-agent-timeline--omitted-p
                  t3-agent-thread--timeline
                  (t3-agent-timeline-item t3-agent-thread--timeline id)))
        (t3-agent-thread--load-item id)))))

(defun t3-agent-thread-toggle-all-sections ()
  "Open every folded section, or fold them all when none is folded."
  (interactive)
  (let* ((keys (seq-filter (lambda (key)
                             (member key (mapcar #'t3-agent-timeline--block-key
                                                 t3-agent-timeline--drawn)))
                           (t3-agent-timeline-fold-keys)))
         (open (seq-some (lambda (key)
                           (memq (t3-agent-timeline--fold-symbol t3-agent-thread--timeline key)
                                 buffer-invisibility-spec))
                         keys)))
    (dolist (key keys)
      (t3-agent-timeline-set-folded t3-agent-thread--timeline key (not open)))
    (t3-agent-timeline-draw t3-agent-thread--timeline)))

(defun t3-agent-thread-activate-at-point ()
  "Follow what is at point: a button, a request, a subagent, a diff or a file."
  (interactive)
  (let* ((item (t3-agent-timeline-item t3-agent-thread--timeline
                                       (get-text-property (point) 't3-agent-item)))
         (child (and item (t3-agent-timeline-child-thread t3-agent-thread--timeline item)))
         (request (get-text-property (point) 't3-agent-request))
         (path (when-let* ((token (thing-at-point 'filename t)))
                 (t3-agent-timeline--parse-path (string-trim-right token "[.,:]+")))))
    (cond ((button-at (point)) (push-button))
          (request (t3-agent-thread--respond (t3-agent-thread--request request)))
          (child (t3-agent-thread-open t3-agent-thread--server child))
          (path (t3-agent-thread--visit-file (car path) (cdr path)))
          ((member (alist-get 'type item) '("file_change" "patch"))
           (t3-agent-thread--show-diff (alist-get 'id item)))
          (t (t3-agent-thread-toggle-section)))))

(defun t3-agent-thread-compose ()
  "Write a message to this thread."
  (interactive)
  (t3-agent-compose-open t3-agent-thread--server t3-agent-thread--id t3-agent-thread--title))

(defun t3-agent-thread-respond ()
  "Answer the request at point, or else the oldest pending one."
  (interactive)
  (t3-agent-thread--respond (t3-agent-thread--request-at-point)))

(defun t3-agent-thread-dismiss-request ()
  "Dismiss the questions at point, or else the oldest pending ones."
  (interactive)
  (t3-agent-thread--dismiss (t3-agent-thread--request-at-point)))

(defun t3-agent-thread-stop ()
  "Stop the active run of this thread."
  (interactive)
  (when (equal (car (t3-agent-thread--status)) "Idle")
    (user-error "This thread is not running"))
  (vow-catch
   (vow-then (t3-agent--dispatch (t3-agent-thread--server) "thread.stop"
                                 `((threadId . ,t3-agent-thread--id)))
             (lambda (_) (message "Stop requested")))
   #'t3-agent--report))

(defun t3-agent-thread--move-section (step)
  "Move to the start of the next section, or the previous when STEP is -1."
  (let* ((here (pos-bol))
         (starts (mapcar (lambda (block)
                           (marker-position (t3-agent-timeline--block-beg block)))
                         t3-agent-timeline--drawn))
         (target (if (> step 0)
                     (seq-find (lambda (start) (> start here)) starts)
                   (seq-find (lambda (start) (< start here)) (reverse starts)))))
    (if target (goto-char target)
      (message (if (> step 0) "No next section" "No previous section")))))

(defun t3-agent-thread-next-section ()
  "Move to the next message or section."
  (interactive)
  (t3-agent-thread--move-section 1))

(defun t3-agent-thread-previous-section ()
  "Move to the previous message or section."
  (interactive)
  (t3-agent-thread--move-section -1))

(defun t3-agent-thread--open-neighbor (step)
  "Open the thread STEP rows away in the thread list, in this window."
  (let ((row (or (t3-agent-list-neighbor t3-agent-thread--server t3-agent-thread--id step)
                 (user-error "No other thread in the thread list"))))
    (t3-agent-thread-open (car row) (cdr row) nil '(display-buffer-same-window))))

(defun t3-agent-thread-next-thread ()
  "Open the next thread of the thread list."
  (interactive)
  (t3-agent-thread--open-neighbor 1))

(defun t3-agent-thread-previous-thread ()
  "Open the previous thread of the thread list."
  (interactive)
  (t3-agent-thread--open-neighbor -1))

(defun t3-agent-thread-reload ()
  "Read the whole thread from the server again."
  (interactive)
  (setq t3-agent-thread--sequence nil)
  (t3-agent-thread--connect))

(defun t3-agent-thread--revert (&rest _)
  "Connect again and catch up with the thread."
  (t3-agent-thread--connect))

(defun t3-agent-thread-insert-context ()
  "Put something from here into the composer of this thread.
That is the region as a quotation, the file name at point, or a
reference to the file of another buffer."
  (interactive)
  (let* ((quotation (when (use-region-p)
                      (replace-regexp-in-string
                       "^" "> " (string-trim (buffer-substring-no-properties
                                              (region-beginning) (region-end))))))
         (action (when-let* ((button (button-at (point))))
                   (button-get button 't3-agent-action)))
         (buffer (t3-agent-compose-open t3-agent-thread--server t3-agent-thread--id
                                        t3-agent-thread--title)))
    (with-current-buffer buffer
      (pcase action
        ((guard quotation)
         (unless (bolp) (insert "\n"))
         (insert quotation "\n\n"))
        (`(visit ,path ,line) (insert path (if line (format ":%d" line) "") " "))
        (_ (call-interactively #'t3-agent-compose-insert-context))))))

(defun t3-agent-thread--imenu-text (position)
  "Return the first line of text in the message whose band is at POSITION."
  (let* ((blocks (seq-drop-while (lambda (block) (<= (t3-agent-timeline--block-end block) position))
                                 t3-agent-timeline--drawn))
         (end (if blocks (t3-agent-timeline--block-end (car blocks)) (point-max)))
         (text (save-excursion
                 (goto-char position)
                 (forward-line 1)
                 (t3-agent--one-line
                  (buffer-substring-no-properties (min (point) end) end) 60)))
         (next (and (cadr blocks) (marker-position (t3-agent-timeline--block-beg (cadr blocks))))))
    (cond ((not (string-empty-p text)) text)
          ;; Work, unlike a message, follows without a band of its own.
          ((and next (not (get-text-property next 't3-agent-turn))) "(work)")
          (t "(empty)"))))

(defun t3-agent-thread--imenu ()
  "Return an imenu index of the messages in the thread."
  (let ((position (point-min)) (entries nil))
    (while position
      (when-let* ((role (get-text-property position 't3-agent-turn)))
        (push (cons (format "%s: %s" role (t3-agent-thread--imenu-text position)) position)
              entries))
      (setq position (next-single-property-change position 't3-agent-turn)))
    (nreverse entries)))


;;; Mode

(defvar-keymap t3-agent-thread-mode-map
  :doc "Keymap of a thread."
  :parent special-mode-map
  "TAB" #'t3-agent-thread-toggle-section
  "S-TAB" #'t3-agent-thread-toggle-all-sections
  "<backtab>" #'t3-agent-thread-toggle-all-sections
  "RET" #'t3-agent-thread-activate-at-point
  "c" #'t3-agent-thread-compose
  "a" #'t3-agent-thread-respond
  "d" #'t3-agent-thread-dismiss-request
  "s" #'t3-agent-thread-stop
  "n" #'t3-agent-thread-next-section
  "p" #'t3-agent-thread-previous-section
  "M-n" #'t3-agent-thread-next-thread
  "M-p" #'t3-agent-thread-previous-thread
  "G" #'t3-agent-thread-reload
  "x" #'t3-agent-thread-insert-context)

(define-derived-mode t3-agent-thread-mode special-mode "T3-Thread"
  "Major mode for a T3 Code thread.

\\{t3-agent-thread-mode-map}"
  :interactive nil
  (setq header-line-format '(:eval (t3-agent-thread--header))
        buffer-invisibility-spec nil
        t3-agent-thread--timeline (t3-agent-timeline-create))
  (setq-local revert-buffer-function #'t3-agent-thread--revert
              bookmark-make-record-function #'t3-agent-thread--bookmark
              imenu-create-index-function #'t3-agent-thread--imenu
              t3-agent-timeline-action-function #'t3-agent-thread--action
              t3-agent--shell-function #'t3-agent-thread--shell-changed)
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'t3-agent-thread--close nil t)
  (add-hook 'change-major-mode-hook #'t3-agent-thread--close nil t))

(defun t3-agent-thread--make-buffer (name thread-id &optional title)
  "Return a new buffer that follows THREAD-ID, called TITLE, on the server NAME."
  (let ((title (or title (alist-get 'title (t3-agent--shell-thread name thread-id)) thread-id)))
    (with-current-buffer (generate-new-buffer (t3-agent-thread--buffer-name title))
      (t3-agent-thread-mode)
      (setq t3-agent-thread--server name
            t3-agent-thread--id thread-id
            t3-agent-thread--title title)
      (t3-agent--shell-follow name)
      (t3-agent-thread--connect)
      (current-buffer))))

(defun t3-agent-thread-open (name thread-id &optional title action)
  "Open THREAD-ID, called TITLE, on the server NAME and return its buffer.
ACTION is the display action for `pop-to-buffer'."
  (let* ((known (t3-agent-thread-buffer name thread-id))
         (buffer (or known (t3-agent-thread--make-buffer name thread-id title))))
    (pop-to-buffer buffer action)
    (when (and known (eq t3-agent-thread--state 'failed))
      (t3-agent-thread--connect))
    (t3-agent-thread--visit nil t)
    buffer))

(defun t3-agent-thread--bookmark ()
  "Return a bookmark record of the thread."
  `(,(format "T3 Code: %s" t3-agent-thread--title)
    (server . ,t3-agent-thread--server)
    (thread-id . ,t3-agent-thread--id)
    (title . ,t3-agent-thread--title)
    (handler . t3-agent-thread-bookmark-jump)))

;;;###autoload
(defun t3-agent-thread-bookmark-jump (bookmark)
  "Open the thread that BOOKMARK describes."
  (let ((name (bookmark-prop-get bookmark 'server))
        (thread-id (bookmark-prop-get bookmark 'thread-id)))
    (set-buffer (or (t3-agent-thread-buffer name thread-id)
                    (t3-agent-thread--make-buffer name thread-id
                                                  (bookmark-prop-get bookmark 'title))))))

(provide 't3-agent-thread)

;;; t3-agent-thread.el ends here
