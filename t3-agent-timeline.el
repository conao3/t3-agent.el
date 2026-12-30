;;; t3-agent-timeline.el --- Timeline of a T3 Code thread  -*- lexical-binding: t; -*-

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

;; The timeline of a thread: `t3-agent-timeline-apply-entity' and
;; `t3-agent-timeline-apply-event' fold the lines of `t3wire thread
;; follow-events' into a timeline, and `t3-agent-timeline-draw' shows it
;; in the current buffer.  Messages stay open and the work between them
;; folds into one summary line.  Drawing replaces only the text that
;; changed, so point and the scroll position survive live updates.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'diff-mode)
(require 'seq)
(require 'subr-x)
(require 'treesit)
(require 'url-util)
(require 't3-agent-core)

(cl-defstruct (t3-agent-timeline (:constructor t3-agent-timeline--make) (:copier nil))
  "The projection of one thread and how it is shown.
ORDER holds the item ids, latest first.  ORIGINS tells whether an item
is \"local\" to the thread, \"inherited\" from a fork or \"synthetic\"."
  directory thread
  (runs (make-hash-table :test #'equal))
  (attempts (make-hash-table :test #'equal))
  (items-by-id (make-hash-table :test #'equal))
  (order nil)
  (origins (make-hash-table :test #'equal))
  (message-items (make-hash-table :test #'equal))
  (request-items (make-hash-table :test #'equal))
  (messages (make-hash-table :test #'equal))
  (requests (make-hash-table :test #'equal))
  (plans (make-hash-table :test #'equal))
  (subagents (make-hash-table :test #'equal))
  (loading (make-hash-table :test #'equal))
  (folded-groups (make-hash-table :test #'equal))
  (fold-symbols (make-hash-table :test #'equal))
  (window-size t3-agent-timeline-initial-limit)
  (drawn-count nil))

(defun t3-agent-timeline-create (&optional directory previous)
  "Return an empty timeline of a thread that works in DIRECTORY.
Keep what is folded and how much is shown from the timeline PREVIOUS."
  (let ((timeline (t3-agent-timeline--make :directory directory)))
    (when previous
      (setf (t3-agent-timeline-directory timeline)
            (or directory (t3-agent-timeline-directory previous))
            (t3-agent-timeline-folded-groups timeline)
            (t3-agent-timeline-folded-groups previous)
            (t3-agent-timeline-fold-symbols timeline)
            (t3-agent-timeline-fold-symbols previous)
            (t3-agent-timeline-window-size timeline)
            (t3-agent-timeline-window-size previous)))
    timeline))


;;; Applying stream lines

(defun t3-agent-timeline--unwrap (value key)
  "Return the entity in VALUE, which may hold it under KEY."
  (let ((inner (and (consp value) (alist-get key value))))
    (if (consp inner) inner value)))

(defun t3-agent-timeline--put (table entity)
  "Store ENTITY in TABLE by its id."
  (when-let* ((id (alist-get 'id entity)))
    (puthash id entity table)))

(defun t3-agent-timeline-apply-entity (timeline collection value)
  "Add the snapshot VALUE of COLLECTION to TIMELINE."
  (pcase collection
    ("thread" (setf (t3-agent-timeline-thread timeline) value))
    ("runs" (t3-agent-timeline--put (t3-agent-timeline-runs timeline) value))
    ("attempts" (t3-agent-timeline--put (t3-agent-timeline-attempts timeline) value))
    ("visibleTurnItems"
     (t3-agent-timeline--put-item timeline (t3-agent-timeline--unwrap value 'item)
                                  (and (alist-get 'item value) (alist-get 'visibility value))))
    ("turnItems"
     (let ((item (t3-agent-timeline--unwrap value 'item)))
       (unless (gethash (alist-get 'id item) (t3-agent-timeline-items-by-id timeline))
         (t3-agent-timeline--put-item timeline item))))
    ("runtimeRequests" (t3-agent-timeline--put (t3-agent-timeline-requests timeline) value))
    ("messages" (t3-agent-timeline--put (t3-agent-timeline-messages timeline) value))
    ("plans" (t3-agent-timeline--put (t3-agent-timeline-plans timeline) value))
    ("subagents" (t3-agent-timeline--put (t3-agent-timeline-subagents timeline) value))))

(defun t3-agent-timeline-apply-event (timeline event)
  "Apply the domain EVENT to TIMELINE.
Return non-nil when the event can change what is shown."
  (let* ((type (or (alist-get 'type event) ""))
         (payload (or (alist-get 'payload event) event)))
    (pcase type
      ("thread.visit-recorded"
       (let ((thread (copy-alist (t3-agent-timeline-thread timeline))))
         (dolist (field payload)
           (setf (alist-get (car field) thread) (cdr field)))
         (setf (t3-agent-timeline-thread timeline) thread)
         t))
      ;; Its payload is a link instead of the thread.
      ("thread.pull-request-link-updated" nil)
      ((pred (string-prefix-p "thread."))
       (let ((thread (t3-agent-timeline--unwrap payload 'thread)))
         (when (and (alist-get 'id thread) (alist-get 'title thread))
           (setf (t3-agent-timeline-thread timeline) thread)
           t)))
      ((or "run.updated" "run.created")
       (t3-agent-timeline--put-run timeline (t3-agent-timeline--unwrap payload 'run))
       t)
      ((or "attempt.updated" "run-attempt.updated" "run-attempt.created")
       (t3-agent-timeline--put (t3-agent-timeline-attempts timeline)
                               (t3-agent-timeline--unwrap payload 'attempt))
       t)
      ("turn-item.updated"
       (t3-agent-timeline--put-item timeline (t3-agent-timeline--unwrap payload 'item))
       t)
      ("turn-item.removed"
       (t3-agent-timeline--remove-item timeline
                                       (or (alist-get 'itemId payload) (alist-get 'id payload)))
       t)
      ("runtime-request.updated"
       (t3-agent-timeline--put (t3-agent-timeline-requests timeline)
                               (t3-agent-timeline--unwrap payload 'request))
       t)
      ("message.updated"
       (t3-agent-timeline--put (t3-agent-timeline-messages timeline)
                               (t3-agent-timeline--unwrap payload 'message))
       t)
      ("plan.updated"
       (t3-agent-timeline--put (t3-agent-timeline-plans timeline)
                               (t3-agent-timeline--unwrap payload 'plan))
       t)
      ("subagent.updated"
       (t3-agent-timeline--put (t3-agent-timeline-subagents timeline)
                               (t3-agent-timeline--unwrap payload 'subagent))
       t))))

(defun t3-agent-timeline--held-run-p (run)
  "Return non-nil when the input of RUN was never delivered."
  (or (equal (alist-get 'status run) "queued")
      (and (equal (alist-get 'status run) "cancelled") (null (alist-get 'startedAt run)))))

(defun t3-agent-timeline--put-run (timeline run)
  "Store RUN in TIMELINE.
The snapshot leaves out the message of a queued run, so add it from the
message list when the run leaves the queue."
  (let* ((runs (t3-agent-timeline-runs timeline))
         (known (gethash (alist-get 'id run) runs))
         (message-id (alist-get 'userMessageId run)))
    (t3-agent-timeline--put runs run)
    (when-let* ((_ (and known message-id
                        (t3-agent-timeline--held-run-p known)
                        (not (t3-agent-timeline--held-run-p run))
                        (not (gethash message-id (t3-agent-timeline-message-items timeline)))))
                (message (gethash message-id (t3-agent-timeline-messages timeline))))
      (t3-agent-timeline--put-item
       timeline
       `((id . ,(concat "message:" message-id)) (type . "user_message") (status . "completed")
         (messageId . ,message-id) (runId . ,(alist-get 'id run))
         (createdBy . ,(alist-get 'createdBy message))
         (creationSource . ,(alist-get 'creationSource message))
         (text . ,(alist-get 'text message)) (startedAt . ,(alist-get 'createdAt message)))))))

(defun t3-agent-timeline--later-item-p (item other)
  "Return non-nil when ITEM comes after OTHER by ordinal and id."
  (let ((ordinal (alist-get 'ordinal item))
        (other-ordinal (alist-get 'ordinal other)))
    (or (> ordinal other-ordinal)
        (and (= ordinal other-ordinal)
             (string< (alist-get 'id other) (alist-get 'id item))))))

(defun t3-agent-timeline--insert-id (timeline item)
  "Insert the id of the local ITEM into the order of TIMELINE.
It goes before the first local item that comes after it.  An item
without an ordinal goes to the end."
  (let* ((items (t3-agent-timeline-items-by-id timeline))
         (origins (t3-agent-timeline-origins timeline))
         (cell (and (numberp (alist-get 'ordinal item)) (t3-agent-timeline-order timeline)))
         (previous nil))
    (while cell
      (let ((other (gethash (car cell) items)))
        (cond ((or (not (equal (gethash (car cell) origins) "local"))
                   (not (numberp (alist-get 'ordinal other))))
               (setq cell (cdr cell)))
              ((t3-agent-timeline--later-item-p other item)
               (setq previous cell
                     cell (cdr cell)))
              (t (setq cell nil)))))
    (if previous
        (setcdr previous (cons (alist-get 'id item) (cdr previous)))
      (push (alist-get 'id item) (t3-agent-timeline-order timeline)))))

(defun t3-agent-timeline--keep-body (item known)
  "Return ITEM with the full text that KNOWN has and ITEM leaves out.
The server sends finished items without their long texts."
  (if (not (and known (equal (alist-get 'status item) (alist-get 'status known))))
      item
    (let ((result item))
      (pcase-dolist (`(,mark . ,field) '((outputOmitted . output) (textOmitted . text)
                                         (promptOmitted . prompt) (resultOmitted . result)))
        (when (and (alist-get mark item) (not (alist-get mark known)) (alist-get field known))
          (setq result (copy-alist result))
          (setf (alist-get field result) (alist-get field known)
                (alist-get mark result) nil)))
      result)))

(defun t3-agent-timeline--put-item (timeline item &optional origin)
  "Store the turn ITEM of ORIGIN in TIMELINE."
  (when-let* ((id (alist-get 'id item)))
    (let* ((items (t3-agent-timeline-items-by-id timeline))
           (known (gethash id items))
           (origin (or origin "local"))
           (item (t3-agent-timeline--keep-body item known)))
      (when-let* ((message-id (alist-get 'messageId item)))
        (let ((other (gethash message-id (t3-agent-timeline-message-items timeline))))
          (when (and other (not (equal other id)) (string-prefix-p "message:" other))
            (t3-agent-timeline--remove-item timeline other)))
        (puthash message-id id (t3-agent-timeline-message-items timeline)))
      (when-let* ((request-id (alist-get 'requestId item)))
        (puthash request-id id (t3-agent-timeline-request-items timeline)))
      (when (and known
                 (not (and (equal (alist-get 'ordinal known) (alist-get 'ordinal item))
                           (equal (gethash id (t3-agent-timeline-origins timeline)) origin))))
        (setf (t3-agent-timeline-order timeline)
              (delete id (t3-agent-timeline-order timeline)))
        (setq known nil))
      (puthash id item items)
      (puthash id origin (t3-agent-timeline-origins timeline))
      (unless known
        (if (equal origin "local")
            (t3-agent-timeline--insert-id timeline item)
          (push id (t3-agent-timeline-order timeline)))))))

(defun t3-agent-timeline--remove-item (timeline id)
  "Remove the item ID from TIMELINE."
  (remhash id (t3-agent-timeline-items-by-id timeline))
  (remhash id (t3-agent-timeline-origins timeline))
  (setf (t3-agent-timeline-order timeline) (delete id (t3-agent-timeline-order timeline))))


;;; Reading the projection

(defun t3-agent-timeline-item (timeline id)
  "Return the item ID of TIMELINE, or nil."
  (gethash id (t3-agent-timeline-items-by-id timeline)))

(defun t3-agent-timeline-ordered-ids (timeline)
  "Return the item ids of TIMELINE, oldest first."
  (reverse (t3-agent-timeline-order timeline)))

(defun t3-agent-timeline-run-list (timeline)
  "Return the runs of TIMELINE by ordinal."
  (sort (hash-table-values (t3-agent-timeline-runs timeline))
        :key (lambda (run) (or (alist-get 'ordinal run) 0))))

(defun t3-agent-timeline-latest-run (timeline)
  "Return the latest run of TIMELINE that was not rolled back, or nil."
  (car (last (seq-remove (lambda (run) (equal (alist-get 'status run) "rolled_back"))
                         (t3-agent-timeline-run-list timeline)))))

(defun t3-agent-timeline-active-run (timeline)
  "Return the run of TIMELINE that is in progress, or nil."
  (let ((active (alist-get 'activeRunId (t3-agent-timeline-thread timeline)))
        (runs (seq-filter (lambda (run)
                            (member (alist-get 'status run) t3-agent--active-run-statuses))
                          (t3-agent-timeline-run-list timeline))))
    (or (seq-find (lambda (run) (equal (alist-get 'id run) active)) runs)
        (car (last runs)))))

(defun t3-agent-timeline--superseded-p (timeline item)
  "Return non-nil when ITEM ends an attempt of TIMELINE that was replaced.
A stop that the user asked for stays."
  (let ((run (alist-get 'runId item))
        (node (alist-get 'nodeId item)))
    (and run node
         (seq-some (lambda (attempt)
                     (and (equal (alist-get 'runId attempt) run)
                          (equal (alist-get 'rootNodeId attempt) node)
                          (equal (alist-get 'status attempt) "superseded")))
                   (hash-table-values (t3-agent-timeline-attempts timeline)))
         (not (seq-some (lambda (other)
                          (and (equal (alist-get 'type other) "run_interrupt_request")
                               (equal (alist-get 'runId other) run)
                               (not (equal (alist-get 'status other) "cancelled"))))
                        (hash-table-values (t3-agent-timeline-items-by-id timeline)))))))

(defun t3-agent-timeline--item-visible-p (timeline item)
  "Return non-nil when T3 Code shows the local ITEM of TIMELINE."
  (let ((run (and (alist-get 'runId item)
                  (gethash (alist-get 'runId item) (t3-agent-timeline-runs timeline))))
        (type (alist-get 'type item)))
    (not (or (equal (alist-get 'status run) "rolled_back")
             (and run
                  (equal type "user_message")
                  (equal (alist-get 'inputIntent item) "queued_turn")
                  (t3-agent-timeline--held-run-p run))
             (and (equal type "run_interrupt_result")
                  (t3-agent-timeline--superseded-p timeline item))))))

(defun t3-agent-timeline--item-text (timeline item)
  "Return the text of ITEM, from the message list of TIMELINE if left out."
  (or (and (alist-get 'textOmitted item)
           (alist-get 'text (gethash (alist-get 'messageId item)
                                     (t3-agent-timeline-messages timeline))))
      (alist-get 'text item)
      ""))

(defun t3-agent-timeline--item-request (timeline item)
  "Return the runtime request of TIMELINE that ITEM shows, or nil."
  (gethash (alist-get 'requestId item) (t3-agent-timeline-requests timeline)))

(defun t3-agent-timeline-request-item (timeline request)
  "Return the item of TIMELINE that describes REQUEST, or REQUEST itself."
  (or (t3-agent-timeline-item
       timeline (gethash (alist-get 'id request) (t3-agent-timeline-request-items timeline)))
      request))

(defun t3-agent-timeline-user-input-p (request)
  "Return non-nil when REQUEST asks questions rather than for an approval."
  (equal (alist-get 'kind request) "user_input"))

(defun t3-agent-timeline-request-type (timeline request)
  "Return how REQUEST of TIMELINE is answered: \"live\", \"message\" or nil."
  (let ((type (t3-agent--get request 'responseCapability 'type)))
    (cond ((and (equal type "live")
                (equal (alist-get 'responseMode (t3-agent-timeline-request-item timeline request))
                       "message"))
           "message")
          ((member type '("live" "message")) type))))

(defun t3-agent-timeline-pending-requests (timeline)
  "Return the requests of TIMELINE that you can answer, oldest first."
  (sort (seq-filter (lambda (request)
                      (and (equal (alist-get 'status request) "pending")
                           (not (member (alist-get 'kind request)
                                        '("auth_refresh" "dynamic_tool_call")))
                           (t3-agent-timeline-request-type timeline request)))
                    (hash-table-values (t3-agent-timeline-requests timeline)))
        :key (lambda (request) (or (t3-agent--time (alist-get 'createdAt request)) 0))))

(defun t3-agent-timeline-child-thread (timeline item)
  "Return the id of the thread that ITEM of TIMELINE started, or nil."
  (or (alist-get 'childThreadId item)
      (alist-get 'childThreadId (gethash (alist-get 'subagentId item)
                                         (t3-agent-timeline-subagents timeline)))
      (t3-agent--get item 'source 'childThreadId)
      (alist-get 'targetThreadId item)))

(defun t3-agent-timeline--shown-p (timeline item)
  "Return non-nil when ITEM of TIMELINE has something to show."
  (pcase (alist-get 'type item)
    ("assistant_message"
     (or (t3-agent-timeline--running-p item)
         (alist-get 'textOmitted item)
         (alist-get 'attachments item)
         (not (string-blank-p (t3-agent-timeline--item-text timeline item)))))
    ("reasoning"
     (or (alist-get 'textOmitted item) (t3-agent-timeline--running-p item)
         (not (string-blank-p (or (alist-get 'text item) "")))))
    ("approval_request" nil)
    ("user_input_request"
     (not (equal (alist-get 'status (t3-agent-timeline--item-request timeline item)) "pending")))
    ("checkpoint" (alist-get 'files item))
    ('nil nil)
    (_ t)))

(defun t3-agent-timeline-visible-items (timeline)
  "Return the items of TIMELINE that are shown, oldest first."
  (let ((items (t3-agent-timeline-items-by-id timeline))
        (origins (t3-agent-timeline-origins timeline))
        (result nil))
    (dolist (id (t3-agent-timeline-order timeline) result)
      (let ((item (gethash id items)))
        (when (and (or (not (equal (gethash id origins) "local"))
                       (t3-agent-timeline--item-visible-p timeline item))
                   (t3-agent-timeline--shown-p timeline item))
          (push item result))))))

(defun t3-agent-timeline--running-p (item)
  "Return non-nil when ITEM is in progress."
  (or (eq (alist-get 'streaming item) t)
      (member (alist-get 'status item) '("pending" "running" "waiting" "in_progress"))))

(defun t3-agent-timeline--failed-p (item)
  "Return non-nil when ITEM failed."
  (or (equal (alist-get 'status item) "failed")
      (alist-get 'outputIndicatesFailure item)
      (let ((code (alist-get 'exitCode item)))
        (and (numberp code) (/= code 0)))))


;;; Folding

(defun t3-agent-timeline--folded-p (timeline key &optional open)
  "Return non-nil when the section KEY of TIMELINE is folded.
Sections start folded unless OPEN is non-nil."
  (gethash key (t3-agent-timeline-folded-groups timeline) (not open)))

(defun t3-agent-timeline--fold-symbol (timeline key)
  "Return the symbol that hides the section KEY of TIMELINE."
  (let ((symbols (t3-agent-timeline-fold-symbols timeline)))
    (or (gethash key symbols)
        (puthash key (make-symbol (concat "t3-agent-fold-" key)) symbols))))

(defun t3-agent-timeline--hide (timeline key text)
  "Return TEXT as the body of the section KEY of TIMELINE.
The `invisible' property is a list, so that sections can nest."
  (let ((symbol (t3-agent-timeline--fold-symbol timeline key))
        (position 0)
        (text (copy-sequence text)))
    (while (< position (length text))
      (let ((next (next-single-property-change position 'invisible text (length text))))
        (put-text-property position next 'invisible
                           (cons symbol (get-text-property position 'invisible text)) text)
        (setq position next)))
    (t3-agent-timeline--mark-default text 't3-agent-fold key)))

(defun t3-agent-timeline--mark-default (text property value)
  "Set PROPERTY to VALUE in the parts of TEXT that do not have it."
  (let ((position 0))
    (while (< position (length text))
      (let ((next (next-single-property-change position property text (length text))))
        (unless (get-text-property position property text)
          (put-text-property position next property value text))
        (setq position next)))
    text))

(defun t3-agent-timeline--section (timeline key id header body &optional open)
  "Return a foldable section KEY of TIMELINE for the item ID.
HEADER is its one-line text and BODY what folds away.  It starts folded
unless OPEN is non-nil."
  (if (or (null body) (string-empty-p body))
      (propertize (concat "- " header "\n") 't3-agent-item id)
    (concat (propertize (concat (if (t3-agent-timeline--folded-p timeline key open) "> " "v ")
                                header "\n")
                        't3-agent-fold key 't3-agent-fold-header t 't3-agent-item id)
            (t3-agent-timeline--hide timeline key
                                     (t3-agent-timeline--mark-default body 't3-agent-item id)))))

(defun t3-agent-timeline--indent (text &optional width)
  "Return TEXT with each line indented by WIDTH columns, 2 by default."
  (let ((prefix (make-string (or width 2) ?\s)))
    (if (string-empty-p text) text
      (concat (mapconcat (lambda (line) (concat prefix line))
                         (split-string (string-trim-right text "\n+") "\n") "\n")
              "\n"))))


;;; Buttons and message text

(defvar-local t3-agent-timeline-action-function #'ignore
  "Function that carries out the buttons of the timeline.
It receives a symbol that names the action, then its arguments.")

(defun t3-agent-timeline--act (button)
  "Carry out the action of BUTTON."
  (apply t3-agent-timeline-action-function (button-get button 't3-agent-action)))

(defun t3-agent-timeline--button (label help &rest action)
  "Return a button LABEL that carries out ACTION, with the tooltip HELP."
  (make-text-button (copy-sequence label) nil
                    'face 't3-agent-button 'follow-link t 'help-echo help
                    'action #'t3-agent-timeline--act 't3-agent-action action))

(defun t3-agent-timeline--parse-path (token)
  "Return (PATH . LINE) when TOKEN names a file, or nil.
A file name needs an extension, and a directory or a line number."
  (when (and (< (length token) 300)
             (string-match "\\`\\(.+?\\)\\(?::\\([0-9]+\\)\\(?:[-:][0-9]+\\)?\\)?\\'" token))
    (let ((path (match-string 1 token))
          (line (match-string 2 token)))
      (when (and (string-match-p "[^/.]\\.[A-Za-z][A-Za-z0-9]*\\'" path)
                 (not (string-match-p ":\\|\\`//" path))
                 (or line (string-search "/" path)))
        (cons path (and line (string-to-number line)))))))

(defun t3-agent-timeline--button-region (start end &rest properties)
  "Make the text from START to END a button with PROPERTIES."
  (apply #'make-text-button start end 'face 't3-agent-button 'follow-link t properties))

(defun t3-agent-timeline--linkify (text)
  "Return TEXT with buttons for the URLs and file names in it.
Text that is a button or a code block already stays as it is, and a name
ends where the face changes."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward "\\(https?://[^][ \t\n<>\"'`)]+\\)\\|[A-Za-z0-9_@+./~:-]+" nil t)
      (let* ((start (match-beginning 0))
             (end (min (match-end 0)
                       (next-single-property-change start 'face nil (point-max))
                       (next-single-property-change start 'button nil (point-max))))
             (url (match-beginning 1)))
        (goto-char end)
        (unless (or (get-text-property start 'button)
                    (get-text-property start 't3-agent-code-block))
          (while (and (> end start) (memq (char-before end) '(?. ?, ?:)))
            (cl-decf end))
          (let ((token (buffer-substring-no-properties start end)))
            (if url
                (t3-agent-timeline--button-region
                 start end 'help-echo "Open this link"
                 'action (lambda (_) (browse-url token)))
              (when-let* ((path (t3-agent-timeline--parse-path token)))
                (t3-agent-timeline--button-region
                 start end 'help-echo "Visit this file" 'action #'t3-agent-timeline--act
                 't3-agent-action (list 'visit (car path) (cdr path)))))))))
    (buffer-string)))


;;; Markdown

(defconst t3-agent-timeline--code-modes
  '((("bash" "sh" "shell" "zsh") sh-mode)
    (("c" "h") c-mode)
    (("clojure" "clj" "cljs" "edn") clojure-mode)
    (("cpp" "c++" "cc" "hpp") c++-mode)
    (("css") css-mode)
    (("diff" "patch") diff-mode)
    (("elisp" "emacs-lisp" "el") emacs-lisp-mode)
    (("go" "golang") (go-ts-mode go) go-mode)
    (("html" "svg" "xml") html-mode)
    (("ini" "conf") conf-mode)
    (("java") java-mode)
    (("javascript" "js" "jsx" "mjs") (js-ts-mode javascript jsdoc) js-mode)
    (("json" "jsonc" "ndjson") (json-ts-mode json) js-json-mode js-mode)
    (("lisp" "common-lisp") lisp-mode)
    (("lua") (lua-ts-mode lua) lua-mode)
    (("make" "makefile") makefile-gmake-mode)
    (("nix") nix-mode)
    (("python" "py") (python-ts-mode python) python-mode)
    (("ruby" "rb") ruby-mode)
    (("rust" "rs") (rust-ts-mode rust) rust-mode)
    (("scheme") scheme-mode)
    (("sql") sql-mode)
    (("toml") (toml-ts-mode toml) conf-toml-mode)
    (("tsx") (tsx-ts-mode tsx) js-mode)
    (("typescript" "ts") (typescript-ts-mode typescript) js-mode)
    (("yaml" "yml") (yaml-ts-mode yaml) yaml-mode conf-colon-mode))
  "Major modes for the languages of code blocks, as (LANGUAGES MODE...).
The first MODE that exists is used.  A mode for tree-sitter is a list of
the mode and the grammars that it needs.  Only these modes ever run, no
matter what a message names.")

(defvar t3-agent-timeline--code-cache (make-hash-table :test #'equal)
  "Code blocks with their faces, by (MODE . CODE).")

(defun t3-agent-timeline--code-mode (language)
  "Return the major mode for code in LANGUAGE, or nil."
  (let ((name (downcase language)))
    (seq-some (lambda (candidate)
                (pcase candidate
                  (`(,mode . ,grammars) (and (fboundp mode) (treesit-ready-p grammars t) mode))
                  (mode (and (fboundp mode) mode))))
              (cdr (seq-find (lambda (entry) (member name (car entry)))
                             t3-agent-timeline--code-modes)))))

(defun t3-agent-timeline--mode-faces (code mode)
  "Return CODE with the faces of the major MODE, or nil if that fails.
The code comes from a server, so nothing that it names is read or run."
  (condition-case nil
      (let ((diff-font-lock-syntax nil)
            (treesit-auto-install-grammar 'never)
            (enable-local-variables nil)
            (inhibit-message t)
            (message-log-max nil))
        (with-temp-buffer
          (setq-local untrusted-content t)
          (insert code)
          (delay-mode-hooks (funcall mode))
          (font-lock-ensure)
          (let ((text (buffer-substring-no-properties (point-min) (point-max)))
                (position (point-min)))
            (while (< position (point-max))
              (let ((next (next-single-property-change position 'face nil (point-max))))
                (when-let* ((face (get-text-property position 'face)))
                  (put-text-property (1- position) (1- next) 'face face text))
                (setq position next)))
            text)))
    (error nil)))

(defun t3-agent-timeline--fontify-code (code language)
  "Return CODE with the faces of LANGUAGE, or with one face for all code."
  (let* ((mode (and (< (length code) 50000) (t3-agent-timeline--code-mode language)))
         (key (cons mode code)))
    (or (and mode
             (or (gethash key t3-agent-timeline--code-cache)
                 (when-let* ((text (t3-agent-timeline--mode-faces code mode)))
                   (when (> (hash-table-count t3-agent-timeline--code-cache) 200)
                     (clrhash t3-agent-timeline--code-cache))
                   (puthash key text t3-agent-timeline--code-cache))))
        (propertize code 'face 't3-agent-code))))

(defun t3-agent-timeline--code-block (lines info closed)
  "Return the code LINES of a fenced block whose fence names INFO.
A block that is not CLOSED is still being written, so it waits for the
faces of its language."
  (let ((language (if (string-match "\\`[ \t{.]*\\([^] \t,{}]+\\)" info) (match-string 1 info) ""))
        (code (string-join lines "\n")))
    (concat (propertize (if (string-empty-p language) "----"
                          (truncate-string-to-width language 40 nil nil "..."))
                        'face 't3-agent-dim 't3-agent-code-block t)
            (unless (string-empty-p code)
              (concat "\n"
                      (propertize (t3-agent-timeline--fontify-code code (if closed language ""))
                                  'line-prefix "  " 'wrap-prefix "  "
                                  't3-agent-code-block t))))))

(defun t3-agent-timeline--blank-char-p (char)
  "Return non-nil when CHAR is nil or white space."
  (memq char '(nil ?\s ?\t ?\n ?\u3000)))

(defun t3-agent-timeline--word-char-p (char)
  "Return non-nil when a single asterisk next to CHAR is part of a name.
Japanese and Chinese have no spaces between words, so only ASCII counts."
  (and char (or (<= ?a char ?z) (<= ?A char ?Z) (<= ?0 char ?9) (memq char '(?_ ?/)))))

(defun t3-agent-timeline--code-span-end (ticks)
  "Return the start of the next run of exactly TICKS backticks, or nil."
  (save-excursion
    (let ((found nil))
      (while (and (not found) (re-search-forward "`+" nil t))
        (when (= ticks (- (match-end 0) (match-beginning 0)))
          (setq found (match-beginning 0))))
      found)))

(defun t3-agent-timeline--inline-code (start end)
  "Return (TEXT . END) for the code span that the backticks from START to END open."
  (when-let* ((close (t3-agent-timeline--code-span-end (- end start))))
    (let ((code (buffer-substring end close)))
      (when (string-match "\\` \\(.*[^ ].*\\) \\'" code)
        (setq code (match-string 1 code)))
      (cons (propertize code 'face 't3-agent-code) (+ close (- end start))))))

(defun t3-agent-timeline--emphasis-end (width)
  "Return the end of the text that a run of WIDTH asterisks before point opens.
Skip code spans and the emphasis inside the text."
  (save-excursion
    (let ((found nil) (inner nil))
      (while (and (not found) (re-search-forward "\\\\[*`]\\|`+\\|\\*+" nil t))
        (let* ((start (match-beginning 0))
               (end (match-end 0))
               (run (- end start)))
          (pcase (char-after start)
            (?` (when-let* ((close (t3-agent-timeline--code-span-end run)))
                  (goto-char (+ close run))))
            (?* (let ((closes (not (or (t3-agent-timeline--blank-char-p (char-before start))
                                       (if (= width 1)
                                           (t3-agent-timeline--word-char-p (char-after end))
                                         (eq (char-after end) ?/))))))
                  (cond ((and closes (or (= run width) (and inner (= run 3))))
                         (setq found (- end width)))
                        ((= run (- 3 width)) (setq inner (not inner)))))))))
      found)))

(defun t3-agent-timeline--inline-emphasis (start end)
  "Return (TEXT . END) for the emphasis that the asterisks from START to END open."
  (let ((width (- end start))
        (before (char-before start)))
    (when-let* ((_ (and (<= width 3)
                        (not (t3-agent-timeline--blank-char-p (char-after end)))
                        (not (if (= width 1) (t3-agent-timeline--word-char-p before)
                               (eq before ?/)))))
                (close (t3-agent-timeline--emphasis-end width))
                (text (t3-agent-timeline--inline (buffer-substring end close))))
      (when (/= width 2) (setq text (t3-agent-timeline--add-face text 't3-agent-emphasis)))
      (when (/= width 1) (setq text (t3-agent-timeline--add-face text 't3-agent-strong)))
      (cons text (+ close width)))))

(defun t3-agent-timeline--file-target (target)
  "Return the (PATH . LINE) that the link TARGET names, or nil.
TARGET is a file URL without a host, or a file name.  A line follows as
#L10, #L10-L20 or :10."
  (let ((line nil) (name target))
    (when (string-match "#L\\([0-9]+\\)\\(?:C[0-9]+\\)?\\(?:-L?[0-9]+\\(?:C[0-9]+\\)?\\)?\\'" name)
      (setq line (string-to-number (match-string 1 name))
            name (substring name 0 (match-beginning 0))))
    (cond ((string-prefix-p "file:///" name)
           (cons (decode-coding-string (url-unhex-string (substring name 7)) 'utf-8) line))
          ((string-search ":" (replace-regexp-in-string ":[0-9]+\\(?:[-:][0-9]+\\)?\\'" "" name)) nil)
          ((t3-agent-timeline--parse-path (if line (format "%s:%d" name line) name))))))

(defun t3-agent-timeline--link-button (label target)
  "Return a button LABEL that opens the link TARGET, or nil for other targets."
  (let ((case-fold-search t))
    (cond ((string-match-p "\\`https?://." target)
           (make-text-button (copy-sequence label) nil
                             'face 't3-agent-button 'follow-link t 'help-echo target
                             'action (lambda (_) (browse-url target))))
          ((string-match-p "\\`t3-thread://." target)
           (t3-agent-timeline--button label target 'open-thread-link target))
          (t (pcase (t3-agent-timeline--file-target target)
               (`(,path . ,line)
                (t3-agent-timeline--button label (if line (format "%s:%d" path line) path)
                                           'visit path line)))))))

(defun t3-agent-timeline--inline-link (start)
  "Return (TEXT . END) for the Markdown link or image at START, or nil."
  (save-excursion
    (goto-char start)
    (when (looking-at (concat "!?\\[\\([^][\n]*\\(?:\\[[^][\n]*\\][^][\n]*\\)*\\)\\]"
                              "(\\(?:<\\([^>\n]+\\)>\\|\\([^ \t\n()<>]*"
                              "\\(?:([^ \t\n()]*)[^ \t\n()<>]*\\)*\\)\\)"
                              "\\(?:[ \t]+\"[^\"\n]*\"\\)?)"))
      (let* ((end (match-end 0))
             (label (match-string 1))
             (target (or (match-string 2) (match-string 3)))
             (text (substring-no-properties (t3-agent-timeline--inline label)))
             (button (t3-agent-timeline--link-button (if (string-blank-p text) target text) target)))
        (when button (cons button end))))))

(defun t3-agent-timeline--inline (text)
  "Return the line TEXT with its inline Markdown shown as faces and buttons."
  (if (not (string-match-p "[][`*\\]" text)) text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let ((parts nil) (rest (point-min)) (unclosed nil))
        (while (re-search-forward "\\\\[][*`_|#]\\|`+\\|\\*+\\|!?\\[" nil t)
          (let* ((start (match-beginning 0))
                 (end (match-end 0))
                 (mark (match-string 0))
                 (found (unless (member mark unclosed)
                          (pcase (aref mark 0)
                            (?\\ (cons (substring mark 1) end))
                            (?` (t3-agent-timeline--inline-code start end))
                            (?* (t3-agent-timeline--inline-emphasis start end))
                            (_ (t3-agent-timeline--inline-link start))))))
            (cond (found
                   (push (buffer-substring rest start) parts)
                   (push (car found) parts)
                   (goto-char (setq rest (cdr found))))
                  ;; What does not close here does not close further on.
                  ((and (memq (aref mark 0) '(?` ?*))
                        (not (member mark unclosed))
                        (not (t3-agent-timeline--blank-char-p (char-after end)))
                        (null (if (eq (aref mark 0) ?`)
                                  (t3-agent-timeline--code-span-end (length mark))
                                (t3-agent-timeline--emphasis-end (length mark)))))
                   (push mark unclosed)))))
        (push (buffer-substring rest (point-max)) parts)
        (apply #'concat (nreverse parts))))))

(defun t3-agent-timeline--table-cells (line)
  "Return the texts of the cells in the table row LINE."
  (let ((position 0) (start 0) (cells nil)
        (line (string-trim line)))
    (when (string-prefix-p "|" line) (setq line (substring line 1)))
    (while (string-match "\\\\.\\||" line position)
      (setq position (match-end 0))
      (when (eq (aref line (match-beginning 0)) ?|)
        (push (substring line start (match-beginning 0)) cells)
        (setq start position)))
    (unless (string-blank-p (substring line start))
      (push (substring line start) cells))
    (mapcar #'string-trim (nreverse cells))))

(defun t3-agent-timeline--table-p (lines)
  "Return non-nil when LINES start with the header and the rule of a table."
  (let ((rule (cadr lines)))
    (and rule
         (string-search "|" (car lines))
         (string-search "|" rule)
         (string-match-p "\\`[-:| \t]+\\'" rule)
         (let ((cells (t3-agent-timeline--table-cells rule)))
           (and cells
                (seq-every-p (lambda (cell) (string-match-p "\\`:?-+:?\\'" cell)) cells)
                (= (length cells) (length (t3-agent-timeline--table-cells (car lines)))))))))

(defun t3-agent-timeline--pad-cell (text width align)
  "Return TEXT filled with spaces to WIDTH columns.
ALIGN is `left', `right' or `center'."
  (let* ((space (max 0 (- width (string-width text))))
         (left (pcase align ('right space) ('center (/ space 2)) (_ 0))))
    (concat (make-string left ?\s) text (make-string (- space left) ?\s))))

(defun t3-agent-timeline--table (lines)
  "Return the table LINES with columns that line up."
  (let* ((rows (mapcar (lambda (line)
                         (mapcar #'t3-agent-timeline--inline (t3-agent-timeline--table-cells line)))
                       (cons (car lines) (cddr lines))))
         (count (apply #'max (mapcar #'length rows)))
         (aligns (mapcar (lambda (cell)
                           (pcase (cons (string-prefix-p ":" cell) (string-suffix-p ":" cell))
                             ('(t . t) 'center) ('(nil . t) 'right) (_ 'left)))
                         (t3-agent-timeline--table-cells (cadr lines))))
         (columns (number-sequence 0 (1- count)))
         (widths (mapcar (lambda (n)
                           (apply #'max 3 (mapcar (lambda (row) (string-width (or (nth n row) "")))
                                                  rows)))
                         columns))
         (bar (propertize "|" 'face 't3-agent-dim))
         (draw (lambda (row)
                 (concat bar
                         (mapconcat (lambda (n)
                                      (concat " " (t3-agent-timeline--pad-cell
                                                   (or (nth n row) "") (nth n widths)
                                                   (nth n aligns))
                                              " " bar))
                                    columns "")))))
    (string-join
     (append (list (funcall draw (mapcar (lambda (cell)
                                           (t3-agent-timeline--add-face cell 't3-agent-strong))
                                         (car rows)))
                   (propertize (concat "|" (mapconcat (lambda (width) (make-string (+ width 2) ?-))
                                                      widths "+")
                                       "|")
                               'face 't3-agent-dim))
             (mapcar draw (cdr rows)))
     "\n")))

(defun t3-agent-timeline--quote (lines depth)
  "Return the quoted LINES, whose marks are gone, as a quotation at DEPTH."
  (let ((bar (propertize "| " 'face 't3-agent-dim))
        (face (if (= depth 1) 't3-agent-quote-1 't3-agent-quote-2)))
    (mapconcat (lambda (line)
                 (propertize (concat bar (t3-agent-timeline--add-face line face))
                             'wrap-prefix bar))
               (split-string (t3-agent-timeline--blocks lines depth) "\n")
               "\n")))

(defun t3-agent-timeline--take-fence (lines)
  "Return (TEXT . REST) when LINES start with a fenced code block, or nil.
Without a closing fence, the block goes on to the end."
  (when (string-match "\\`\\([ \t]*\\)\\(```+\\|~~~+\\)\\([^`]*\\)\\'" (car lines))
    (let* ((indent (length (match-string 1 (car lines))))
           (fence (match-string 2 (car lines)))
           (info (match-string 3 (car lines)))
           (closing (format "\\`[ \t]*%s%c*[ \t]*\\'" (regexp-quote fence) (aref fence 0)))
           (margin (format "\\`[ \t]\\{0,%d\\}" indent))
           (rest (cdr lines))
           (code nil))
      (while (and rest (not (string-match-p closing (car rest))))
        (push (replace-regexp-in-string margin "" (pop rest)) code))
      (cons (t3-agent-timeline--code-block (nreverse code) info rest) (cdr rest)))))

(defun t3-agent-timeline--blocks (lines &optional depth)
  "Return the Markdown LINES as text with faces, buttons and code blocks.
DEPTH is the number of quotations around them."
  (let ((parts nil) (depth (or depth 0)))
    (while lines
      (let ((line (car lines)) (fence nil))
        (cond
         ((setq fence (t3-agent-timeline--take-fence lines))
          (push (car fence) parts)
          (setq lines (cdr fence)))
         ((t3-agent-timeline--table-p lines)
          (let ((table (cons line (seq-take-while (lambda (row) (string-search "|" row))
                                                  (cdr lines)))))
            (push (t3-agent-timeline--table table) parts)
            (setq lines (nthcdr (length table) lines))))
         ;; Marks beyond the fourth stay, so that no text nests without end.
         ((and (< depth 4) (string-match-p "\\`[ \t]*>" line))
          (let ((quoted (seq-take-while (lambda (row) (string-match-p "\\`[ \t]*>" row)) lines)))
            (push (t3-agent-timeline--quote
                   (mapcar (lambda (row) (replace-regexp-in-string "\\`[ \t]*> ?" "" row)) quoted)
                   (1+ depth))
                  parts)
            (setq lines (nthcdr (length quoted) lines))))
         ((string-match "\\`[ ]\\{0,3\\}\\(#+\\)[ \t]+\\([^ \t].*\\)\\'" line)
          (let ((level (length (match-string 1 line)))
                (title (replace-regexp-in-string "[ \t]+#+[ \t]*\\'" "" (match-string 2 line))))
            (push (t3-agent-timeline--add-face
                   (t3-agent-timeline--inline title)
                   (pcase level (1 't3-agent-h1) (2 't3-agent-h2) (_ 't3-agent-h3)))
                  parts)
            (setq lines (cdr lines))))
         (t (push (t3-agent-timeline--inline line) parts)
            (setq lines (cdr lines))))))
    (string-join (nreverse parts) "\n")))

(defun t3-agent-timeline--format-text (text)
  "Return the message TEXT with its Markdown shown and buttons for files."
  (t3-agent-timeline--linkify (t3-agent-timeline--blocks (split-string text "\n"))))

(defun t3-agent-timeline--relative-path (path directory)
  "Return PATH relative to DIRECTORY when it is inside, or PATH itself."
  (if (and directory (string-prefix-p (file-name-as-directory directory) path))
      (substring path (length (file-name-as-directory directory)))
    path))

(defun t3-agent-timeline--short-path (timeline path)
  "Return PATH relative to the directory of TIMELINE when it is inside."
  (t3-agent-timeline--relative-path path (t3-agent-timeline-directory timeline)))

(defun t3-agent-timeline--path-button (timeline path &optional line)
  "Return a button that visits PATH at LINE, shown as TIMELINE shows files."
  (t3-agent-timeline--button (t3-agent-timeline--short-path timeline path)
                             "Visit this file" 'visit path line))

(defun t3-agent-timeline--counts (additions deletions)
  "Return the line counts ADDITIONS and DELETIONS as text."
  (concat (when (and additions (> additions 0))
            (concat " " (propertize (format "+%d" additions) 'face 't3-agent-added)))
          (when (and deletions (> deletions 0))
            (concat " " (propertize (format "-%d" deletions) 'face 't3-agent-removed)))))


;;; Work items

(defconst t3-agent-timeline--work-types
  '("reasoning" "thinking" "command_execution" "shell_command" "file_read" "file_search" "search"
    "exploration" "file_change" "patch" "mcp_tool_call" "tool_call" "dynamic_tool" "web_search"
    "todo_list" "plan" "compaction")
  "Types of the items that fold together between messages.")

(defun t3-agent-timeline--work-p (item)
  "Return non-nil when ITEM is work between messages."
  (member (alist-get 'type item) t3-agent-timeline--work-types))

(defun t3-agent-timeline--category (item)
  "Return the symbol under which a summary counts the work ITEM."
  (pcase (alist-get 'type item)
    ((or "reasoning" "thinking") 'thought)
    ((or "command_execution" "shell_command") 'command)
    ((or "file_read" "file_search" "search" "exploration") 'explore)
    ((or "file_change" "patch") 'edit)
    ("web_search" 'web)
    ((or "todo_list" "plan") 'plan)
    ("compaction" 'compact)
    (_ (let ((case-fold-search t)
             (name (or (alist-get 'toolName item) "")))
         (cond ((string-match-p "\\`\\(?:notebook_?\\)?read\\|\\`\\(?:glob\\|grep\\|ls\\|view\\)\\'"
                                name)
                'explore)
               ((string-match-p "\\`web_?\\(?:search\\|fetch\\)" name) 'web)
               (t 'tool))))))

(defun t3-agent-timeline--summary (items)
  "Return a sentence that sums up the work ITEMS."
  (let ((counts nil))
    (dolist (item items)
      (cl-incf (alist-get (t3-agent-timeline--category item) counts 0)))
    (let ((text (string-join
                 (delq nil
                       (mapcar
                        (pcase-lambda (`(,category ,verb ,noun ,plural))
                          (when-let* ((count (alist-get category counts)))
                            (format "%s %d %s" verb count (if (= count 1) noun plural))))
                        '((explore "explored" "file" "files")
                          (edit "edited" "file" "files")
                          (command "ran" "command" "commands")
                          (web "searched the web" "time" "times")
                          (tool "used" "tool" "tools")
                          (plan "updated the plan" "time" "times")
                          (compact "compacted the context" "time" "times")
                          (thought "thought" "time" "times"))))
                 ", ")))
      (concat (upcase (substring text 0 1)) (substring text 1)))))

(defun t3-agent-timeline--json-text (value)
  "Return the tool input or output VALUE as text."
  (cond ((null value) "")
        ((stringp value) value)
        (t (condition-case nil
               (with-temp-buffer
                 (insert (json-encode value))
                 (json-pretty-print-buffer)
                 (buffer-string))
             (error (format "%S" value))))))

(defun t3-agent-timeline--omitted-p (timeline item)
  "Return non-nil when TIMELINE lacks a long text that ITEM leaves out.
The message and subagent lists hold some of these texts."
  (let ((message (gethash (alist-get 'messageId item) (t3-agent-timeline-messages timeline)))
        (subagent (gethash (alist-get 'subagentId item) (t3-agent-timeline-subagents timeline))))
    (or (alist-get 'outputOmitted item)
        (and (alist-get 'textOmitted item) (null message))
        (and (alist-get 'promptOmitted item)
             (or (null subagent) (alist-get 'promptOmitted subagent)))
        (and (alist-get 'resultOmitted item)
             (or (null subagent) (alist-get 'resultOmitted subagent))))))

(defun t3-agent-timeline--load-button (timeline item)
  "Return the line that loads what ITEM of TIMELINE leaves out, or nil."
  (when (t3-agent-timeline--omitted-p timeline item)
    (concat (if (gethash (alist-get 'id item) (t3-agent-timeline-loading timeline))
                (propertize "[Loading...]" 'face 't3-agent-dim)
              (t3-agent-timeline--button "[Load full output]" "Read the whole text from the server"
                                         'load-item (alist-get 'id item)))
            "\n")))

(defun t3-agent-timeline--diff-string (item)
  "Return what the server sent as the diff of the file change ITEM, or nil."
  (let ((diff (or (alist-get 'diffStr item) (alist-get 'patch item))))
    (and (stringp diff) (not (string-blank-p diff)) diff)))

(defun t3-agent-timeline--diff-error-p (item)
  "Return non-nil when the diff of ITEM is a message instead.
The agent sends the reason there when a change could not be made."
  (when-let* ((diff (t3-agent-timeline--diff-string item)))
    (not (or (string-match-p "^\\(?:@@\\|--- \\|\\+\\+\\+ \\|diff --git \\)" diff)
             ;; Lines that are all added, removed or context need only a header.
             (seq-every-p (lambda (line) (string-match-p "\\`[-+ ]" line))
                          (split-string diff "\n" t))))))

(defun t3-agent-timeline--diff-name (name directory)
  "Return the file NAME of a diff header without a slash at its start.
A NAME in DIRECTORY becomes relative to it."
  (pcase-let ((`(,mark . ,path) (if (string-match "\\`[ab]/" name)
                                    (cons (match-string 0 name) (substring name 2))
                                  (cons "" name))))
    (if (or (equal name "/dev/null") (not (string-prefix-p "/" path))) name
      (concat mark (string-trim-left
                    (t3-agent-timeline--relative-path
                     (replace-regexp-in-string "\\`/+" "/" path) directory)
                    "/+")))))

(defun t3-agent-timeline--diff-text (item &optional directory)
  "Return the diff of the file change ITEM, or nil.
File names in DIRECTORY become relative to it.  The value is a message
when `t3-agent-timeline--diff-error-p' says so."
  (let* ((diff (t3-agent-timeline--diff-string item))
         (path (t3-agent-timeline--diff-name (t3-agent-timeline--change-path item) directory))
         (names (format "--- a/%s\n+++ b/%s\n" path path)))
    (cond ((and diff (t3-agent-timeline--diff-error-p item)) diff)
          ((and diff (string-match-p "^\\(?:--- \\|diff --git \\)" diff))
           (replace-regexp-in-string
            "^--- \\([^\t\n]+\\)\\(.*\\)\n\\+\\+\\+ \\([^\t\n]+\\)"
            (lambda (match)
              (let ((old (match-string 1 match))
                    (stamp (match-string 2 match))
                    (new (match-string 3 match)))
                (save-match-data
                  (concat "--- " (t3-agent-timeline--diff-name old directory) stamp
                          "\n+++ " (t3-agent-timeline--diff-name new directory)))))
            diff t t))
          (diff (concat names diff))
          ((or (alist-get 'oldStr item) (alist-get 'newStr item))
           (let ((old (split-string (or (alist-get 'oldStr item) "") "\n"))
                 (new (split-string (or (alist-get 'newStr item) "") "\n")))
             (concat names
                     (format "@@ -1,%d +1,%d @@\n" (length old) (length new))
                     (mapconcat (lambda (line) (concat "-" line "\n")) old "")
                     (mapconcat (lambda (line) (concat "+" line "\n")) new "")))))))

(defun t3-agent-timeline--change-path (item)
  "Return the path of the file change ITEM."
  (or (alist-get 'fileName item) (alist-get 'path item)
      (alist-get 'path (car (alist-get 'changes item))) "file"))

(defun t3-agent-timeline--change-line (item)
  "Return the first changed line of the file change ITEM, or nil."
  (let ((diff (alist-get 'diffStr item)))
    (when (and diff (string-match "^@@ -[0-9,]+ \\+\\([0-9]+\\)" diff))
      (string-to-number (match-string 1 diff)))))

(defun t3-agent-timeline--change-label (timeline item)
  "Return the header text of the file change ITEM of TIMELINE."
  (concat (pcase (or (alist-get 'operation item)
                     (let ((changes (alist-get 'changes item)))
                       (and (null (cdr changes)) (alist-get 'operation (car changes)))))
            ((or "create" "add") "Created ") ("delete" "Deleted ")
            ((or "move" "rename") "Moved ") (_ "Edited "))
          (t3-agent-timeline--path-button timeline (t3-agent-timeline--change-path item)
                                          (t3-agent-timeline--change-line item))
          (t3-agent-timeline--counts (alist-get 'additions item) (alist-get 'deletions item))
          " "
          (t3-agent-timeline--button "[View diff]" "Show this change" 'diff (alist-get 'id item))))

(defun t3-agent-timeline--work-label (timeline item)
  "Return the one-line header text of the work ITEM of TIMELINE."
  (let ((title (alist-get 'title item)))
    (pcase (alist-get 'type item)
      ((or "reasoning" "thinking")
       (concat "Thought: " (t3-agent--one-line (alist-get 'text item) 90)))
      ((or "command_execution" "shell_command")
       (concat "$ " (t3-agent--one-line (or (alist-get 'input item) (alist-get 'command item)) 100)
               (when-let* ((code (alist-get 'exitCode item)))
                 (unless (eql code 0)
                   (concat " " (propertize (format "(exit %s)" code) 'face 't3-agent-failed))))))
      ((or "file_change" "patch") (t3-agent-timeline--change-label timeline item))
      ((or "file_read" "file_search" "search" "exploration")
       (if-let* ((path (or (alist-get 'path item) (alist-get 'fileName item))))
           (concat "Read " (t3-agent-timeline--path-button timeline path))
         (concat "Searched " (t3-agent--one-line (or (alist-get 'pattern item) title "files") 90))))
      ("web_search"
       (concat "Searched the web: "
               (t3-agent--one-line (or (string-join (alist-get 'patterns item) ", ") title) 90)))
      ((or "todo_list" "plan")
       (let ((steps (alist-get 'steps item)))
         (format "Updated the plan (%d of %d done)"
                 (seq-count (lambda (step) (equal (alist-get 'status step) "completed")) steps)
                 (length steps))))
      ("compaction"
       (if (alist-get 'afterTokenCount item)
           (format "Compacted the context to %s tokens" (alist-get 'afterTokenCount item))
         "Compacted the context"))
      (_ (let ((name (or (alist-get 'toolName item) "tool")))
           (if (and title (not (equal title name)))
               (format "%s: %s" name (t3-agent--one-line title 90))
             name))))))

(defun t3-agent-timeline--steps-text (steps)
  "Return the plan STEPS as text."
  (mapconcat (lambda (step)
               (format "%s %s\n"
                       (pcase (alist-get 'status step)
                         ("completed" "[x]") ("running" "[>]") (_ "[ ]"))
                       (alist-get 'text step)))
             steps ""))

(defun t3-agent-timeline--work-body (timeline item)
  "Return the text that the work ITEM of TIMELINE folds away."
  (pcase (alist-get 'type item)
    ((or "reasoning" "thinking")
     (concat (alist-get 'text item) "\n" (t3-agent-timeline--load-button timeline item)))
    ((or "file_change" "patch")
     (let ((changes (alist-get 'changes item)))
       (when (cdr changes)
         (mapconcat (lambda (change)
                      (format "%s %s\n" (alist-get 'operation change)
                              (t3-agent-timeline--path-button timeline (alist-get 'path change))))
                    changes ""))))
    ((or "file_search" "search" "exploration")
     (mapconcat (lambda (result)
                  (let ((line (alist-get 'line result)))
                    (concat (t3-agent-timeline--path-button timeline (alist-get 'fileName result) line)
                            (when line (format ":%s" line))
                            (when-let* ((preview (alist-get 'preview result)))
                              (concat "  " (t3-agent--one-line preview)))
                            "\n")))
                (alist-get 'results item) ""))
    ("web_search"
     (t3-agent-timeline--linkify
      (mapconcat (lambda (result)
                   (format "%s %s\n" (or (alist-get 'title result) "") (or (alist-get 'url result) "")))
                 (alist-get 'results item) "")))
    ((or "todo_list" "plan") (t3-agent-timeline--steps-text (alist-get 'steps item)))
    ("compaction" (alist-get 'summary item))
    (type
     (let* ((command (member type '("command_execution" "shell_command")))
            (input (t3-agent-timeline--json-text (alist-get 'input item)))
            (output (t3-agent-timeline--json-text (alist-get 'output item))))
       (concat (unless (or (string-empty-p input) (and command (not (string-search "\n" input))))
                 (concat (propertize (string-trim-right input) 'face 't3-agent-code) "\n"))
               (unless (string-empty-p output) (concat (string-trim-right output) "\n"))
               (t3-agent-timeline--load-button timeline item))))))

(defun t3-agent-timeline--state-mark (item)
  "Return a mark for the state of ITEM."
  (cond ((t3-agent-timeline--running-p item) (propertize "* " 'face 't3-agent-running))
        ((t3-agent-timeline--failed-p item) (propertize "x " 'face 't3-agent-failed))
        (t "")))

(defun t3-agent-timeline--draw-work-item (timeline item)
  "Return the text of the work ITEM of TIMELINE."
  (let ((id (alist-get 'id item)))
    (t3-agent-timeline--section
     timeline (concat "item:" id) id
     (concat (t3-agent-timeline--state-mark item)
             (t3-agent-timeline--add-face (t3-agent-timeline--work-label timeline item)
                                          't3-agent-section))
     (t3-agent-timeline--indent (or (t3-agent-timeline--work-body timeline item) "") 4))))

(defun t3-agent-timeline--add-face (text face)
  "Return TEXT with FACE below the faces that it already has."
  (let ((text (copy-sequence text)))
    (add-face-text-property 0 (length text) face t text)
    text))

(defun t3-agent-timeline--draw-group (timeline key items)
  "Return the text of the group KEY of the work ITEMS of TIMELINE."
  (let ((running (seq-find #'t3-agent-timeline--running-p (reverse items)))
        (failed (seq-count #'t3-agent-timeline--failed-p items)))
    (t3-agent-timeline--section
     timeline key (alist-get 'id (car items))
     (concat (t3-agent-timeline--add-face (t3-agent-timeline--summary items) 't3-agent-section)
             (when (> failed 0)
               (concat " " (propertize (format "(%d failed)" failed) 'face 't3-agent-failed)))
             (when running
               (concat " " (propertize
                            (concat "* " (substring-no-properties
                                          (t3-agent-timeline--work-label timeline running)))
                            'face 't3-agent-running))))
     (mapconcat (lambda (item)
                  (t3-agent-timeline--indent-section
                   (t3-agent-timeline--draw-work-item timeline item)))
                items "")
     (t3-agent-timeline--group-open-p timeline items))))

(defun t3-agent-timeline--indent-section (text)
  "Return the section TEXT indented by 2 columns, keeping its properties.
The indentation of a line has the properties of the line."
  (let ((position 0) (parts nil))
    (while (< position (length text))
      (let ((next (1+ (or (string-search "\n" text position) (1- (length text))))))
        (push (apply #'propertize "  "
                     (seq-mapcat (lambda (property)
                                   (when-let* ((value (get-text-property position property text)))
                                     (list property value)))
                                 '(invisible t3-agent-fold t3-agent-fold-header t3-agent-item)))
              parts)
        (push (substring text position next) parts)
        (setq position next)))
    (apply #'concat (nreverse parts))))

(defun t3-agent-timeline--group-open-p (timeline items)
  "Return non-nil when a group of ITEMS of TIMELINE starts open.
That is so after you opened its first item before the group formed."
  (not (t3-agent-timeline--folded-p timeline (concat "item:" (alist-get 'id (car items))))))


;;; Messages and other single items

(defun t3-agent-timeline--band (role note &optional time face)
  "Return the header band of a message by ROLE with NOTE after it.
TIME goes to the right edge.  FACE is the face of ROLE."
  (t3-agent-timeline--add-face
   (concat (propertize role 'face (or face 't3-agent-role) 't3-agent-turn role)
           (unless (string-empty-p note) (concat "  " (propertize note 'face 't3-agent-dim)))
           (unless (string-empty-p (or time ""))
             ;; The first space keeps them apart when the window is narrow.
             (concat " "
                     (propertize " " 'display
                                 `(space :align-to (- right ,(1+ (string-width time)))))
                     (propertize time 'face 't3-agent-dim)))
           "\n")
   't3-agent-heading))

(defun t3-agent-timeline--join (&rest parts)
  "Return the PARTS that are not empty, joined by two spaces."
  (string-join (seq-remove (lambda (part) (or (null part) (string-empty-p part))) parts) "  "))

(defun t3-agent-timeline--attachments (item)
  "Return a line for each attachment of ITEM."
  (mapconcat (lambda (attachment)
               (format "[%s: %s]\n" (or (alist-get 'type attachment) "file")
                       (or (alist-get 'name attachment) (alist-get 'id attachment) "")))
             (alist-get 'attachments item) ""))

(defun t3-agent-timeline--message-body (timeline item)
  "Return the text of the message ITEM of TIMELINE, ending in a newline."
  (let ((text (string-trim-right (t3-agent-timeline--item-text timeline item))))
    (concat (unless (string-empty-p text)
              (concat (t3-agent-timeline--format-text text) "\n"))
            (t3-agent-timeline--attachments item)
            (t3-agent-timeline--load-button timeline item))))

(defun t3-agent-timeline--draw-user (timeline item)
  "Return the text of the user message ITEM of TIMELINE."
  (concat (t3-agent-timeline--band
           (pcase (alist-get 'createdBy item)
             ("agent" (if (equal (alist-get 'creationSource item) "mcp") "Agent (MCP)" "Agent"))
             ("system" "System")
             (_ "User"))
           (pcase (alist-get 'inputIntent item)
             ((or "steer" "promoted_queued_to_steer") "steer")
             (_ ""))
           (t3-agent--clock (or (alist-get 'startedAt item) (alist-get 'updatedAt item))))
          (t3-agent-timeline--message-body timeline item)))

(defun t3-agent-timeline--draw-assistant (timeline item)
  "Return the text of the assistant message ITEM of TIMELINE."
  (let ((run (gethash (alist-get 'runId item) (t3-agent-timeline-runs timeline))))
    (concat (t3-agent-timeline--band
             "Assistant"
             (t3-agent-timeline--join
              (t3-agent--get run 'modelSelection 'model)
              (when (t3-agent-timeline--running-p item) "writing..."))
             (t3-agent--clock (or (alist-get 'startedAt item) (alist-get 'updatedAt item))))
            (t3-agent-timeline--message-body timeline item))))

(defun t3-agent-timeline--draw-subagent (timeline item)
  "Return the text of the delegated task ITEM of TIMELINE."
  (let* ((subagent (gethash (alist-get 'subagentId item) (t3-agent-timeline-subagents timeline)))
         (field (lambda (name)
                  (or (and (not (alist-get (intern (format "%sOmitted" name)) item))
                           (alist-get name item))
                      (alist-get name subagent) (alist-get name item))))
         (id (alist-get 'id item))
         (child (t3-agent-timeline-child-thread timeline item)))
    (t3-agent-timeline--section
     timeline (concat "item:" id) id
     (concat (t3-agent-timeline--state-mark item)
             "Subagent: "
             (t3-agent--one-line (or (alist-get 'title item) (alist-get 'title subagent)
                                     (funcall field 'prompt) "")
                                 80)
             " " (propertize (format "(%s)" (or (alist-get 'status item) "unknown"))
                             'face 't3-agent-dim)
             (when child
               (concat " " (t3-agent-timeline--button "[Open subagent thread]"
                                                      "Open the thread of this subagent"
                                                      'open-thread child))))
     (t3-agent-timeline--indent
      (concat (when-let* ((prompt (funcall field 'prompt)))
                (concat (propertize "Prompt" 'face 't3-agent-strong) "\n" prompt "\n"))
              (when-let* ((result (funcall field 'result)))
                (concat (propertize "Result" 'face 't3-agent-strong) "\n"
                        (t3-agent-timeline--format-text result) "\n"))
              (t3-agent-timeline--load-button timeline item))))))

(defun t3-agent-timeline--answers-text (request)
  "Return the answers of the resolved REQUEST as one line."
  (let ((answers (alist-get 'answers request)))
    (if (consp answers)
        (t3-agent--one-line
         (mapconcat (lambda (answer)
                      (let ((value (cdr answer)))
                        (if (listp value) (mapconcat (lambda (part) (format "%s" part)) value ", ")
                          (format "%s" value))))
                    answers "; ")
         120)
      "")))

(defun t3-agent-timeline--draw-question (timeline item)
  "Return the one-line text of the answered question ITEM of TIMELINE."
  (let* ((request (t3-agent-timeline--item-request timeline item))
         (answers (t3-agent-timeline--answers-text request)))
    (concat "- "
            (if (member (alist-get 'status request) '("cancelled" "expired"))
                (format "Not answered: %s"
                        (t3-agent--one-line (alist-get 'question (car (alist-get 'questions item)))))
              (concat "Answered: "
                      (if (string-empty-p answers)
                          (t3-agent--one-line (alist-get 'question (car (alist-get 'questions item))))
                        answers)))
            "\n")))

(defun t3-agent-timeline--draw-checkpoint (timeline item)
  "Return the text of the checkpoint ITEM of TIMELINE."
  (let* ((files (alist-get 'files item))
         (total (alist-get 'filesTotal item))
         (sum (lambda (field)
                (or (alist-get field total)
                    (apply #'+ (mapcar (lambda (file) (or (alist-get field file) 0)) files)))))
         (count (or (alist-get 'count total) (length files)))
         (id (alist-get 'id item)))
    (t3-agent-timeline--section
     timeline (concat "item:" id) id
     (concat (t3-agent-timeline--add-face
              (format "Changed %d %s" count (if (= count 1) "file" "files")) 't3-agent-section)
             (t3-agent-timeline--counts (funcall sum 'additions) (funcall sum 'deletions)))
     (mapconcat (lambda (file)
                  (concat "  " (t3-agent-timeline--path-button timeline (alist-get 'path file))
                          (t3-agent-timeline--counts (alist-get 'additions file)
                                                     (alist-get 'deletions file))
                          "\n"))
                files ""))))

(defun t3-agent-timeline--draw-notice (timeline item)
  "Return the one-line text of ITEM of TIMELINE, for the remaining types."
  (let ((type (or (alist-get 'type item) "item"))
        (child (t3-agent-timeline-child-thread timeline item)))
    (concat
     (pcase type
       ("error" (propertize (concat "x " (t3-agent--one-line
                                          (or (t3-agent--get item 'failure 'message)
                                              (alist-get 'message item) "Error")
                                          300))
                            'face 't3-agent-failed))
       ("system_notice"
        (propertize (concat "! " (t3-agent--one-line (alist-get 'message item) 300))
                    'face (pcase (alist-get 'level item)
                            ("info" 't3-agent-dim) ("error" 't3-agent-failed)
                            (_ 't3-agent-attention))))
       (_ (propertize
           (concat "- " (t3-agent--one-line
                         (or (alist-get 'summary item) (alist-get 'message item)
                             (alist-get 'title item)
                             (capitalize (replace-regexp-in-string "[_-]+" " " type)))
                         200))
           'face 't3-agent-dim)))
     (when child
       (concat " " (t3-agent-timeline--button "[Open thread]" "Open this thread"
                                              'open-thread child)))
     "\n")))

(defun t3-agent-timeline--draw-item (timeline item)
  "Return the text of the single ITEM of TIMELINE."
  (pcase (alist-get 'type item)
    ("user_message" (t3-agent-timeline--draw-user timeline item))
    ("assistant_message" (t3-agent-timeline--draw-assistant timeline item))
    ("proposed_plan"
     (concat (t3-agent-timeline--band "Plan" "" (t3-agent--clock (alist-get 'startedAt item)))
             (t3-agent-timeline--format-text (or (alist-get 'markdown item) "")) "\n"))
    ((or "subagent" "delegated_task") (t3-agent-timeline--draw-subagent timeline item))
    ("user_input_request" (t3-agent-timeline--draw-question timeline item))
    ("checkpoint" (t3-agent-timeline--draw-checkpoint timeline item))
    ((pred (lambda (_) (t3-agent-timeline--work-p item)))
     (t3-agent-timeline--draw-work-item timeline item))
    (_ (t3-agent-timeline--draw-notice timeline item))))


;;; Request cards

(defun t3-agent-timeline-approval-options (timeline request)
  "Return the (LABEL . DECISION) choices for the approval REQUEST of TIMELINE."
  (or (mapcar (lambda (option)
                (cons (alist-get 'label option)
                      (pcase (alist-get 'decision option)
                        ("acceptForSession" "accept-for-session")
                        ("acceptAlways" "accept-always")
                        (decision decision))))
              (alist-get 'options (t3-agent-timeline-request-item timeline request)))
      '(("Accept" . "accept") ("Accept for session" . "accept-for-session")
        ("Decline" . "decline"))))

(defun t3-agent-timeline--question-text (question number)
  "Return the text of QUESTION, the NUMBER of a card."
  (concat
   (format "%d. %s: %s" number (propertize (or (alist-get 'header question) "Question")
                                           'face 't3-agent-strong)
           (or (alist-get 'question question) ""))
   (when (alist-get 'multiSelect question)
     (format " (choose %s or more)" (or (alist-get 'minSelections question) "none")))
   "\n"
   (mapconcat (lambda (option)
                (format "   - %s%s\n" (alist-get 'label option)
                        (if-let* ((text (alist-get 'description option)))
                            (propertize (concat "  " text) 'face 't3-agent-dim)
                          "")))
              (alist-get 'options question) "")))

(defun t3-agent-timeline--draw-request (timeline request)
  "Return the card of the pending REQUEST of TIMELINE."
  (let* ((item (t3-agent-timeline-request-item timeline request))
         (id (alist-get 'id request))
         (message (equal (t3-agent-timeline-request-type timeline request) "message"))
         (number 0))
    (if (t3-agent-timeline-user-input-p request)
        (concat (t3-agent-timeline--band "Input needed" "" nil 't3-agent-attention)
                (mapconcat (lambda (question)
                             (t3-agent-timeline--question-text question (cl-incf number)))
                           (alist-get 'questions item) "")
                (t3-agent-timeline--button "[a] Respond" "Answer these questions" 'respond id)
                (when message
                  (concat "  " (t3-agent-timeline--button "[d] Dismiss" "Dismiss these questions"
                                                          'dismiss id)))
                "\n")
      (concat (t3-agent-timeline--band "Approval needed" (or (alist-get 'kind request) "")
                                       nil 't3-agent-attention)
              (when-let* ((prompt (alist-get 'prompt item))) (concat (string-trim-right prompt) "\n"))
              (when-let* ((reason (alist-get 'reason item))) (concat "Reason: " reason "\n"))
              (if message
                  (t3-agent-timeline--button "[a] Respond" "Answer with a message" 'respond id)
                (mapconcat (lambda (option)
                             (t3-agent-timeline--button (format "[%s]" (car option))
                                                        "Answer this request"
                                                        'decide id (cdr option)))
                           (t3-agent-timeline-approval-options timeline request) " "))
              (propertize "  a: respond" 'face 't3-agent-dim)
              "\n"))))


;;; Drawing

(cl-defstruct (t3-agent-timeline--block (:constructor t3-agent-timeline--block-create)
                                        (:copier nil))
  "A part of the drawn timeline.
INPUTS are the objects that the text TEXT was made from."
  key inputs draw text beg end)

(defvar-local t3-agent-timeline--drawn nil
  "Blocks that the current buffer shows, in order.")

(defun t3-agent-timeline--item-inputs (timeline item)
  "Return the objects of TIMELINE that the text of ITEM depends on."
  (let ((id (alist-get 'id item)))
    (list item
          (t3-agent-timeline-directory timeline)
          (gethash (alist-get 'runId item) (t3-agent-timeline-runs timeline))
          (and (alist-get 'textOmitted item)
               (gethash (alist-get 'messageId item) (t3-agent-timeline-messages timeline)))
          (and (alist-get 'subagentId item)
               (gethash (alist-get 'subagentId item) (t3-agent-timeline-subagents timeline)))
          (and (alist-get 'requestId item) (t3-agent-timeline--item-request timeline item))
          (gethash id (t3-agent-timeline-loading timeline))
          (t3-agent-timeline--folded-p timeline (concat "item:" id)))))

(defun t3-agent-timeline--item-block (timeline items)
  "Return a block for ITEMS of TIMELINE, a group of work or a single item."
  (let ((id (alist-get 'id (car items))))
    (if (cdr items)
        (let ((key (concat "group:" id)))
          (t3-agent-timeline--block-create
           :key key
           :inputs (cons (t3-agent-timeline--folded-p
                          timeline key (t3-agent-timeline--group-open-p timeline items))
                         (seq-mapcat (lambda (item) (t3-agent-timeline--item-inputs timeline item))
                                     items))
           :draw (lambda () (t3-agent-timeline--draw-group timeline key items))))
      (t3-agent-timeline--block-create
       :key (concat "item:" id)
       :inputs (t3-agent-timeline--item-inputs timeline (car items))
       :draw (lambda ()
               (t3-agent-timeline--mark-default
                (t3-agent-timeline--draw-item timeline (car items)) 't3-agent-item id))))))

(defun t3-agent-timeline--group-items (items)
  "Split ITEMS into lists: runs of work items, and the others alone."
  (let ((groups nil) (work nil))
    (dolist (item items)
      (if (t3-agent-timeline--work-p item)
          (push item work)
        (when work (push (nreverse work) groups))
        (setq work nil)
        (push (list item) groups)))
    (when work (push (nreverse work) groups))
    (nreverse groups)))

(defun t3-agent-timeline--queued-blocks (timeline)
  "Return blocks for the messages of TIMELINE that wait in the queue."
  (seq-keep
   (lambda (run)
     (when-let* ((_ (equal (alist-get 'status run) "queued"))
                 (message (gethash (alist-get 'userMessageId run)
                                   (t3-agent-timeline-messages timeline))))
       (t3-agent-timeline--block-create
        :key (concat "queued:" (alist-get 'id run))
        :inputs (list message)
        :draw (lambda ()
                (propertize (concat "Queued: " (t3-agent--one-line (alist-get 'text message) 160)
                                    "\n")
                            'face 't3-agent-dim)))))
   (t3-agent-timeline-run-list timeline)))

(defun t3-agent-timeline--make-blocks (timeline)
  "Return the blocks that show TIMELINE.
Items that arrive while the timeline is shown widen it, so that the
oldest one does not scroll away."
  (let* ((items (t3-agent-timeline-visible-items timeline))
         (total (length items))
         (known (t3-agent-timeline-drawn-count timeline)))
    (when (and known (> total known))
      (cl-incf (t3-agent-timeline-window-size timeline) (- total known)))
    (setf (t3-agent-timeline-drawn-count timeline) total)
    (let ((hidden (max 0 (- total (t3-agent-timeline-window-size timeline)))))
      (append
       (when (> hidden 0)
         (list (t3-agent-timeline--block-create
                :key "older" :inputs (list hidden)
                :draw (lambda ()
                        (concat (t3-agent-timeline--button
                                 (format "[Show older items (%d hidden)]" hidden)
                                 "Show 100 more items, or all with a prefix argument"
                                 'show-older)
                                "\n")))))
       (mapcar (lambda (group) (t3-agent-timeline--item-block timeline group))
               (t3-agent-timeline--group-items (nthcdr hidden items)))
       (t3-agent-timeline--queued-blocks timeline)
       (mapcar (lambda (request)
                 (let ((item (t3-agent-timeline-request-item timeline request)))
                   (t3-agent-timeline--block-create
                    :key (concat "request:" (alist-get 'id request))
                    :inputs (list request item)
                    :draw (lambda ()
                            (propertize (t3-agent-timeline--draw-request timeline request)
                                        't3-agent-request (alist-get 'id request))))))
               (t3-agent-timeline-pending-requests timeline))))))

(defun t3-agent-timeline--same-inputs-p (old new)
  "Return non-nil when the input lists OLD and NEW hold the same objects."
  (and (= (length old) (length new)) (cl-every #'eql old new)))

(defun t3-agent-timeline--delete-block (block)
  "Delete the text of the drawn BLOCK."
  (delete-region (t3-agent-timeline--block-beg block) (t3-agent-timeline--block-end block))
  (set-marker (t3-agent-timeline--block-beg block) nil)
  (set-marker (t3-agent-timeline--block-end block) nil))

(defun t3-agent-timeline--block-render (block)
  "Set the text of BLOCK, followed by a blank line."
  (setf (t3-agent-timeline--block-text block)
        (concat (funcall (t3-agent-timeline--block-draw block)) "\n")))

(defun t3-agent-timeline--insert-block (block position)
  "Insert the new BLOCK at POSITION."
  (goto-char position)
  (insert (t3-agent-timeline--block-render block))
  (setf (t3-agent-timeline--block-beg block) (copy-marker position t)
        (t3-agent-timeline--block-end block) (copy-marker (point))))

(defun t3-agent-timeline--common-prefix (old new)
  "Return the number of characters that OLD and NEW share at their start."
  (let ((difference (compare-strings old nil nil new nil nil)))
    (if (eq difference t) (length old) (1- (abs difference)))))

(defun t3-agent-timeline--common-suffix (old new prefix)
  "Return how many characters OLD and NEW share at their end.
The first PREFIX characters do not count."
  (let ((limit (- (min (length old) (length new)) prefix))
        (count 0))
    (while (and (< count limit)
                (eq (aref old (- (length old) count 1)) (aref new (- (length new) count 1))))
      (cl-incf count))
    count))

(defun t3-agent-timeline--copy-properties (text start end position)
  "Give the buffer text at POSITION the properties of TEXT from START to END."
  (while (< start end)
    (let* ((next (next-property-change start text end))
           (from (+ position start))
           (to (+ position next))
           (properties (text-properties-at start text)))
      (set-text-properties from to properties)
      (setq start next))))

(defun t3-agent-timeline--update-block (old new)
  "Turn the drawn block OLD into the block NEW in place.
Only the characters that differ are replaced, so text that grows at its
end keeps point and the scroll position."
  (let ((beg (marker-position (t3-agent-timeline--block-beg old)))
        (end-marker (t3-agent-timeline--block-end old))
        (old-text (t3-agent-timeline--block-text old)))
    (setf (t3-agent-timeline--block-beg new) (t3-agent-timeline--block-beg old)
          (t3-agent-timeline--block-end new) end-marker)
    (if (t3-agent-timeline--same-inputs-p (t3-agent-timeline--block-inputs old)
                                          (t3-agent-timeline--block-inputs new))
        (setf (t3-agent-timeline--block-text new) old-text)
      (let ((text (t3-agent-timeline--block-render new)))
        (unless (equal-including-properties old-text text)
          (let* ((prefix (t3-agent-timeline--common-prefix old-text text))
                 (suffix (t3-agent-timeline--common-suffix old-text text prefix)))
            (goto-char (+ beg prefix))
            (delete-region (point) (+ beg (- (length old-text) suffix)))
            (insert (substring text prefix (- (length text) suffix)))
            (set-marker (t3-agent-timeline--block-beg new) beg)
            (set-marker end-marker (+ beg (length text)))
            (t3-agent-timeline--copy-properties text 0 prefix beg)
            (t3-agent-timeline--copy-properties text (- (length text) suffix) (length text)
                                                beg)))))))

(defun t3-agent-timeline--sync-blocks (blocks)
  "Change the current buffer so that it shows BLOCKS."
  (let ((wanted (make-hash-table :test #'equal))
        (old nil)
        (position (point-min)))
    (dolist (block blocks)
      (puthash (t3-agent-timeline--block-key block) t wanted))
    (dolist (block t3-agent-timeline--drawn)
      (if (gethash (t3-agent-timeline--block-key block) wanted)
          (push block old)
        (t3-agent-timeline--delete-block block)))
    (setq old (nreverse old))
    (dolist (block blocks)
      (let ((key (t3-agent-timeline--block-key block)))
        (if (and old (equal key (t3-agent-timeline--block-key (car old))))
            (t3-agent-timeline--update-block (pop old) block)
          (when-let* ((moved (seq-find (lambda (other)
                                         (equal key (t3-agent-timeline--block-key other)))
                                       old)))
            (t3-agent-timeline--delete-block moved)
            (setq old (delq moved old)))
          (t3-agent-timeline--insert-block block position))
        (setq position (marker-position (t3-agent-timeline--block-end block)))))
    (setq t3-agent-timeline--drawn blocks)))

(defun t3-agent-timeline--apply-folds (timeline)
  "Hide the folded sections of TIMELINE in the current buffer."
  (let ((folded nil))
    (dolist (block t3-agent-timeline--drawn)
      (let ((position (marker-position (t3-agent-timeline--block-beg block)))
            (end (marker-position (t3-agent-timeline--block-end block))))
        (while (< position end)
          (when (get-text-property position 't3-agent-fold-header)
            (when (eq (char-after (t3-agent-timeline--header-mark position)) ?>)
              (push (t3-agent-timeline--fold-symbol
                     timeline (get-text-property position 't3-agent-fold))
                    folded)))
          (setq position (next-single-property-change position 't3-agent-fold nil end)))))
    (unless (equal folded buffer-invisibility-spec)
      (setq buffer-invisibility-spec folded)
      (force-window-update (current-buffer)))))

(defun t3-agent-timeline--header-mark (position)
  "Return the position of the fold mark in the section header at POSITION."
  (save-excursion
    (goto-char position)
    (skip-chars-forward " ")
    (point)))

(defun t3-agent-timeline-draw (timeline)
  "Show TIMELINE in the current buffer, changing only what differs.
A window whose point is at the end of the buffer follows the end."
  (let* ((inhibit-read-only t)
         (buffer-undo-list t)
         (following (seq-filter (lambda (window) (= (window-point window) (point-max)))
                                (get-buffer-window-list nil nil t)))
         (at-end (eobp)))
    (save-excursion
      (t3-agent-timeline--sync-blocks (t3-agent-timeline--make-blocks timeline))
      (t3-agent-timeline--apply-folds timeline))
    (when at-end (goto-char (point-max)))
    (dolist (window following)
      (set-window-point window (point-max))
      (with-selected-window window
        (condition-case nil (recenter -1) (error nil))))
    (set-buffer-modified-p nil)))

(defun t3-agent-timeline-set-folded (timeline key folded)
  "Fold the section KEY of TIMELINE when FOLDED is non-nil, or open it."
  (puthash key (and folded t) (t3-agent-timeline-folded-groups timeline)))

(defun t3-agent-timeline-section-at-point ()
  "Return the section at point as (KEY HEADER FOLDED), or nil.
HEADER is the position of its header line."
  (save-excursion
    (when-let* ((key (or (get-text-property (point) 't3-agent-fold)
                         (get-text-property (pos-bol) 't3-agent-fold))))
      (forward-line 0)
      (let ((found nil))
        (while (not (or (setq found (and (get-text-property (point) 't3-agent-fold-header)
                                         (equal (get-text-property (point) 't3-agent-fold) key)))
                        (bobp)))
          (forward-line -1))
        (when found
          (list key (point)
                (eq (char-after (t3-agent-timeline--header-mark (point))) ?>)))))))

(defun t3-agent-timeline-fold-keys ()
  "Return the keys of the sections in the current buffer, in order."
  (let ((position (point-min)) keys)
    (while position
      (when (get-text-property position 't3-agent-fold-header)
        (cl-pushnew (get-text-property position 't3-agent-fold) keys :test #'equal))
      (setq position (next-single-property-change position 't3-agent-fold)))
    (nreverse keys)))

(defun t3-agent-timeline-show-older (timeline &optional all)
  "Show 100 more items of TIMELINE in the current buffer, or ALL of them.
The text that was shown first stays where it is on the screen."
  (let* ((first (seq-find (lambda (block)
                            (not (equal (t3-agent-timeline--block-key block) "older")))
                          t3-agent-timeline--drawn))
         (key (and first (t3-agent-timeline--block-key first)))
         (window (get-buffer-window)))
    (if all
        (setf (t3-agent-timeline-window-size timeline)
              (max (t3-agent-timeline-window-size timeline)
                   (length (t3-agent-timeline-order timeline))))
      (cl-incf (t3-agent-timeline-window-size timeline) 100))
    (t3-agent-timeline-draw timeline)
    (when-let* ((block (seq-find (lambda (block)
                                   (equal (t3-agent-timeline--block-key block) key))
                                 t3-agent-timeline--drawn)))
      (goto-char (t3-agent-timeline--block-beg block))
      (when window
        (set-window-point window (point))
        (with-selected-window window
          (condition-case nil (recenter 2) (error nil)))))))

;;; Diffs

(defvar-local t3-agent-timeline--diff-path nil
  "File whose change the diff buffer shows.")

(defvar-local t3-agent-timeline--diff-failed nil
  "Non-nil when the change in the diff buffer was not made.")

(defun t3-agent-timeline--diff-header ()
  "Return the header line of a diff."
  (t3-agent--fit-header
   (t3-agent--window-width)
   (list (cons (propertize (or t3-agent-timeline--diff-path "") 'face 't3-agent-strong) 12)
         (list (when t3-agent-timeline--diff-failed (propertize "Failed" 'face 't3-agent-failed))))
   (list (t3-agent--key-hint "q" "close" ": "))))

(defvar-keymap t3-agent-diff-mode-map
  :doc "Keymap of the diff of a file change."
  "q" #'quit-window)

(define-derived-mode t3-agent-diff-mode diff-mode "T3-Diff"
  "Major mode for the diff of a file change.

\\{t3-agent-diff-mode-map}"
  :interactive nil
  ;; The server names the files, so do not open them to find their faces.
  (setq-local diff-font-lock-syntax 'hunk-only)
  (setq header-line-format '(:eval (t3-agent-timeline--diff-header))
        buffer-read-only t
        diff-mode-read-only t))

(defun t3-agent-timeline-show-diff (path text directory &optional failed message)
  "Show the diff TEXT of PATH in a buffer that visits files in DIRECTORY.
FAILED means that the change was not made.  When MESSAGE is non-nil,
TEXT is not a diff but tells why."
  (let ((buffer (get-buffer-create (format "*t3 diff: %s*" path))))
    (with-current-buffer buffer
      (t3-agent-diff-mode)
      (setq t3-agent-timeline--diff-path path
            t3-agent-timeline--diff-failed (or failed message))
      (when directory
        (setq default-directory (file-name-as-directory directory)))
      (when message
        ;; A list in the message would look like removed lines.
        (font-lock-mode -1)
        (setq-local font-lock-fontify-region-function #'ignore)
        (visual-line-mode 1))
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (erase-buffer)
        (insert (if message (propertize text 'face 't3-agent-failed) text))
        (unless (bolp) (insert "\n"))
        (goto-char (point-min)))
      (set-buffer-modified-p nil))
    (pop-to-buffer buffer)))

(provide 't3-agent-timeline)

;;; t3-agent-timeline.el ends here
