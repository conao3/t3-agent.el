;;; t3-agent-compose.el --- Composer for T3 Code messages  -*- lexical-binding: t; -*-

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

;; The composer: a text buffer for the first message of a new thread or
;; for a message to an existing one, with the model, its options and the
;; way of delivery in the header line.  The text stays in the buffer
;; until the server has accepted it.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 't3-agent-core)

(declare-function t3-agent-thread-open "t3-agent-thread")
(declare-function t3-agent-thread-buffer "t3-agent-thread")
(declare-function t3-agent-thread-active-run-id "t3-agent-thread")
(declare-function t3-agent-thread-selection "t3-agent-thread")

(defconst t3-agent-compose-new-buffer-name "*t3 new thread*"
  "Name of the composer of a new thread.")

(defvar-local t3-agent-compose--server nil
  "Name of the server that the composer sends to.")

(defvar-local t3-agent-compose--thread-id nil
  "Thread that the composer sends to, or nil for a new thread.")

(defvar-local t3-agent-compose--title nil
  "Title of the thread that the composer sends to.")

(defvar-local t3-agent-compose--project-id nil
  "Project of the new thread, or nil.")

(defvar-local t3-agent-compose--root nil
  "Local project for which the server's project is still to be found.")

(defvar-local t3-agent-compose--selection nil
  "Model selection that you chose, or nil for the default.")

(defvar-local t3-agent-compose--delivery 'auto
  "What a message to a running thread does: `auto', `queue' or `steer'.")

(defvar-local t3-agent-compose--workspace 'root
  "Where a new thread works: `root' for the project or `worktree'.")

(defvar-local t3-agent-compose--sending nil
  "Non-nil while the message is on its way.")

(defvar-local t3-agent-compose--attempt nil
  "The last message whose outcome is unknown, as (PAYLOAD-KEY . IDS).
IDS is (COMMAND-ID . MESSAGE-ID).  Sending the same message again uses
them, so that the server does not run it twice.")


;;; Payloads

(defun t3-agent-compose--thread-title (text)
  "Return a title of at most 80 characters for a thread that starts with TEXT."
  (let ((line (t3-agent--one-line text 80)))
    (if (string-empty-p line) "New thread" line)))

(defun t3-agent-compose--runtime-mode (server)
  "Return the runtime mode for new threads that the settings of SERVER name.
It is \"full-access\", the default of T3 Code, when they are not known."
  (or (t3-agent--get (t3-agent--config-peek server) 'settings 'defaultRuntimeMode)
      "full-access"))

(defun t3-agent-compose--launch-payload (server project-id text message-id selection workspace)
  "Return the payload that starts a thread in PROJECT-ID on SERVER with TEXT.
MESSAGE-ID names the message, SELECTION is the model and WORKSPACE is
`root' or `worktree'."
  `((projectId . ,project-id)
    (title . ,(t3-agent-compose--thread-title text))
    (generateTitle . t)
    (creationSource . "web")
    (modelSelection . ,(t3-agent--wire-selection selection))
    (runtimeMode . ,(t3-agent-compose--runtime-mode server))
    (interactionMode . "default")
    (workspaceStrategy . ((type . ,(symbol-name workspace))))
    (initialMessage . ((messageId . ,message-id) (text . ,text) (attachments . [])))))

(defun t3-agent-compose--message-payload (thread-id text message-id selection delivery run-id)
  "Return the payload that sends TEXT to THREAD-ID.
MESSAGE-ID names the message and SELECTION is a new model, or nil.
DELIVERY says what the message does to the active run RUN-ID.  Without
an active run, the message starts one."
  `((createdBy . "user")
    (creationSource . "web")
    (threadId . ,thread-id)
    (messageId . ,message-id)
    (text . ,text)
    (attachments . [])
    ,@(when selection `((modelSelection . ,(t3-agent--wire-selection selection))))
    ,@(cond ((null run-id) '((dispatchMode . ((type . "start_immediately")))))
            ((eq delivery 'steer)
             `((dispatchMode . ((type . "steer_active") (targetRunId . ,run-id)))
               (deliveryIntent . "steer")))
            ((eq delivery 'queue)
             '((dispatchMode . ((type . "queue_after_active"))) (explicitQueue . t)))
            (t '((dispatchMode . ((type . "queue_after_active"))))))))

(defun t3-agent-compose--run-finished-p (reason)
  "Return non-nil when REASON says that the run to steer is over."
  (and (equal (t3-agent--error-code reason) "rpc_error")
       (let ((case-fold-search t))
         (string-match-p
          "not active\\|no longer\\|not running\\|finished\\|completed\\|ended\\|terminal\\|settled"
          (t3-agent--error-message reason)))))

(defun t3-agent-compose-deliver (name thread-id text &optional delivery selection ids)
  "Send TEXT to THREAD-ID on the server NAME and return a vow.
DELIVERY and SELECTION are as in `t3-agent-compose--message-payload'.
IDS is (COMMAND-ID . MESSAGE-ID).  When the run to steer has finished in
the meantime, send the message once more to what the thread does now."
  (let* ((server (t3-agent--server name))
         (message-id (or (cdr ids) (t3-agent--uuid)))
         (run-id (t3-agent-thread-active-run-id name thread-id))
         (send (lambda (target command-id)
                 (t3-agent--dispatch server "message.dispatch"
                                     (t3-agent-compose--message-payload
                                      thread-id text message-id selection delivery target)
                                     command-id))))
    (vow-catch
     (funcall send run-id (car ids))
     (lambda (reason)
       (let ((now (t3-agent-thread-active-run-id name thread-id)))
         (if (and (eq delivery 'steer) run-id
                  (equal (t3-agent--error-code reason) "rpc_error")
                  (or (not (equal now run-id)) (t3-agent-compose--run-finished-p reason)))
             (funcall send (unless (equal now run-id) now) (t3-agent--uuid))
           (vow-rejected reason)))))))


;;; Sending

(defun t3-agent-compose--text ()
  "Return the message in the current buffer."
  (string-trim (buffer-substring-no-properties (point-min) (point-max))))

(defun t3-agent-compose--ids (key)
  "Return the (COMMAND-ID . MESSAGE-ID) for sending the message KEY.
They stay the same while the outcome of that message is unknown."
  (if (equal (car t3-agent-compose--attempt) key)
      (cdr t3-agent-compose--attempt)
    (let ((ids (cons (t3-agent--uuid) (t3-agent--uuid))))
      (setq t3-agent-compose--attempt (cons key ids))
      ids)))

(defun t3-agent-compose--track (vow done)
  "Lock the composer until VOW settles, then call DONE with its value.
When VOW is rejected, unlock the composer and keep its text."
  (let ((buffer (current-buffer)))
    (setq t3-agent-compose--sending t
          buffer-read-only t)
    (force-mode-line-update)
    (vow-catch
     (vow-then vow done)
     (lambda (reason)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq t3-agent-compose--sending nil
                 buffer-read-only nil)
           (when (equal (t3-agent--error-code reason) "rpc_error")
             ;; The server has refused this command, so a new try is a new one.
             (setq t3-agent-compose--attempt nil))
           (force-mode-line-update)))
       (t3-agent--report reason)))))

(defun t3-agent-compose--close (buffer)
  "Kill the composer BUFFER and close the window made for it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (set-buffer-modified-p nil))
    (if-let* ((window (get-buffer-window buffer t)))
        (quit-window t window)
      (kill-buffer buffer))))

(defun t3-agent-compose-send ()
  "Send the message, or start the new thread with it."
  (interactive)
  (when t3-agent-compose--sending
    (user-error "This message is already being sent"))
  (let ((text (t3-agent-compose--text)))
    (when (string-empty-p text)
      (user-error "The message is empty"))
    (if t3-agent-compose--thread-id
        (t3-agent-compose--send-message text)
      (t3-agent-compose--launch text))))

(defun t3-agent-compose--launch (text)
  "Start a thread with the first message TEXT."
  (unless t3-agent-compose--project-id
    (user-error "Choose a project first with %s"
                (substitute-command-keys "\\[t3-agent-compose-select-project]")))
  (let* ((buffer (current-buffer))
         (name t3-agent-compose--server)
         (server (t3-agent--server name))
         (project-id t3-agent-compose--project-id)
         (workspace t3-agent-compose--workspace)
         (selection (t3-agent-compose--current-selection))
         (ids (t3-agent-compose--ids (list name project-id text selection workspace))))
    (t3-agent-compose--track
     (vow-then
      ;; The settings name the runtime mode, but only the model is a must.
      (let ((config (t3-agent--config server)))
        (if selection (vow-catch config #'ignore) config))
      (lambda (config)
        (let ((selection (or selection (t3-agent--default-selection config))))
          (unless selection
            (error "No model is ready on %s" name))
          (t3-agent--call server 'operate
                          (list "thread" "launch-thread" "--command-id" (car ids)
                                "--payload" "file:///dev/stdin")
                          (t3-agent--encode-json
                           (t3-agent-compose--launch-payload
                            server project-id text (cdr ids) selection workspace))))))
     (lambda (output)
       (let ((thread-id (t3-agent--get output 'Result 'threadId)))
         (unless thread-id
           (error "The server did not name the new thread"))
         (t3-agent-compose--close buffer)
         (t3-agent-thread-open name thread-id (t3-agent-compose--thread-title text)))))))

(defun t3-agent-compose--send-message (text)
  "Send TEXT to the thread of the composer."
  (let* ((buffer (current-buffer))
         (name t3-agent-compose--server)
         (thread-id t3-agent-compose--thread-id)
         (title t3-agent-compose--title)
         (selection t3-agent-compose--selection)
         (delivery t3-agent-compose--delivery)
         (ids (t3-agent-compose--ids (list name thread-id text selection delivery))))
    (t3-agent-compose--track
     (t3-agent-compose-deliver name thread-id text delivery selection ids)
     (lambda (_)
       (t3-agent-compose--close buffer)
       (if-let* ((thread (t3-agent-thread-buffer name thread-id)))
           (pop-to-buffer thread)
         (t3-agent-thread-open name thread-id title))
       (message "Message sent")))))

(defun t3-agent-compose-cancel ()
  "Discard the message, asking first when there is one."
  (interactive)
  (when t3-agent-compose--sending
    (user-error "This message is being sent"))
  (when (or (string-empty-p (t3-agent-compose--text))
            (y-or-n-p "Discard this message? "))
    (t3-agent-compose--close (current-buffer))))


;;; Choices

(defun t3-agent-compose--read-choice (prompt choices)
  "Read one of CHOICES with PROMPT and return its value.
CHOICES is a list of (LABEL VALUE NOTE), kept in this order."
  (let* ((labels (mapcar #'car choices))
         (metadata `(metadata
                     (display-sort-function . identity)
                     (cycle-sort-function . identity)
                     (annotation-function
                      . ,(lambda (label)
                           (when-let* ((note (nth 2 (assoc label choices))))
                             (concat "  " (propertize note 'face 'completions-annotations)))))))
         (label (completing-read prompt
                                 (lambda (string predicate action)
                                   (if (eq action 'metadata) metadata
                                     (complete-with-action action labels string predicate)))
                                 nil t)))
    (nth 1 (or (assoc label choices) (user-error "Nothing was chosen")))))

(defun t3-agent-compose--project ()
  "Return the project of the new thread, or nil."
  (and t3-agent-compose--project-id
       (t3-agent--shell-project t3-agent-compose--server t3-agent-compose--project-id)))

(defun t3-agent-compose--current-selection ()
  "Return the model selection that the message will use, or nil if unknown."
  (or t3-agent-compose--selection
      (if t3-agent-compose--thread-id
          (t3-agent-thread-selection t3-agent-compose--server t3-agent-compose--thread-id)
        (alist-get 'defaultModelSelection (t3-agent-compose--project)))))

(defun t3-agent-compose--config (&optional refresh)
  "Return the server configuration, waiting for it if needed.
Read it from the server again when REFRESH is non-nil."
  (condition-case err
      (vow-wait (t3-agent--config (t3-agent--server t3-agent-compose--server) refresh) 30)
    (t3-agent-error (user-error "%s" (t3-agent--error-message err)))
    (vow-timeout (user-error "The server did not answer in time"))))

(defun t3-agent-compose-select-model (&optional refresh)
  "Choose the provider and model of the message.
With a prefix argument REFRESH, read the models from the server again."
  (interactive "P")
  (let ((choices (or (t3-agent--model-choices (t3-agent-compose--config refresh))
                     (user-error "No model is ready on %s" t3-agent-compose--server))))
    (setq t3-agent-compose--selection (t3-agent-compose--read-choice "Model: " choices))
    (force-mode-line-update)))

(defun t3-agent-compose--option-choices (descriptor)
  "Return the choices of the option DESCRIPTOR for `completing-read'."
  (if (equal (alist-get 'type descriptor) "boolean")
      '(("on" t nil) ("off" :false nil))
    (mapcar (lambda (option)
              (let ((value (or (alist-get 'id option) (alist-get 'value option))))
                (list value value
                      (string-join (delq nil (list (alist-get 'label option)
                                                   (and (alist-get 'isDefault option) "default")))
                                   ", "))))
            (alist-get 'options descriptor))))

(defun t3-agent-compose-select-options ()
  "Choose an option of the model, such as the reasoning effort."
  (interactive)
  (let* ((config (t3-agent-compose--config))
         (selection (or (t3-agent-compose--current-selection)
                        (t3-agent--default-selection config)))
         (descriptors (or (t3-agent--option-descriptors config selection)
                          (user-error "The model %s has no options" (alist-get 'model selection))))
         (descriptor (if (cdr descriptors)
                         (t3-agent-compose--read-choice
                          "Option: "
                          (mapcar (lambda (descriptor)
                                    (list (alist-get 'id descriptor) descriptor
                                          (alist-get 'label descriptor)))
                                  descriptors))
                       (car descriptors)))
         (id (alist-get 'id descriptor))
         (value (t3-agent-compose--read-choice
                 (format "%s: " (or (alist-get 'label descriptor) id))
                 (t3-agent-compose--option-choices descriptor)))
         (options (seq-remove (lambda (option) (equal (car option) id))
                              (t3-agent--selection-options selection))))
    (setq t3-agent-compose--selection
          `((instanceId . ,(alist-get 'instanceId selection))
            (model . ,(alist-get 'model selection))
            (options . ,(mapcar (lambda (option)
                                  `((id . ,(car option)) (value . ,(cdr option))))
                                (append options (list (cons id value)))))))
    (force-mode-line-update)))

(defun t3-agent-compose-cycle-delivery ()
  "Switch how the message is delivered, or where a new thread works.
A message to a running thread waits for its turn with `auto' and
`queue', and joins the current turn with `steer'."
  (interactive)
  (if t3-agent-compose--thread-id
      (setq t3-agent-compose--delivery
            (pcase t3-agent-compose--delivery ('auto 'queue) ('queue 'steer) (_ 'auto)))
    (setq t3-agent-compose--workspace
          (if (eq t3-agent-compose--workspace 'root) 'worktree 'root)))
  (force-mode-line-update))

(defun t3-agent-compose--require-new ()
  "Signal an error unless the composer is for a new thread."
  (when t3-agent-compose--thread-id
    (user-error "This message goes to an existing thread")))

(defun t3-agent-compose--wait-for-projects ()
  "Return the projects of the server, waiting for the first list."
  (let* ((name t3-agent-compose--server)
         (shell (t3-agent--shell-follow name))
         (deadline (+ (float-time) 30)))
    (while (and (eq (t3-agent--shell-state shell) 'connecting) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (or (t3-agent--shell-projects name)
        (user-error "%s" (or (t3-agent--shell-error shell) (format "No projects on %s" name))))))

(defun t3-agent-compose-select-project ()
  "Choose the project of the new thread."
  (interactive)
  (t3-agent-compose--require-new)
  (let* ((projects (t3-agent-compose--wait-for-projects))
         (titles (mapcar (lambda (project) (alist-get 'title project)) projects)))
    (setq t3-agent-compose--project-id
          (t3-agent-compose--read-choice
           "Project: "
           (mapcar (lambda (project)
                     (let ((title (alist-get 'title project))
                           (directory (t3-agent--project-directory project)))
                       (list (if (cdr (seq-filter (lambda (other) (equal other title)) titles))
                                 (format "%s (%s)" title directory)
                               title)
                             (alist-get 'id project) directory)))
                   projects))
          t3-agent-compose--root nil)
    (force-mode-line-update)))

(defun t3-agent-compose-select-server ()
  "Choose the server of the new thread."
  (interactive)
  (t3-agent-compose--require-new)
  (let ((name (t3-agent-compose--read-choice
               "Server: " (mapcar (lambda (server)
                                    (list (plist-get server :name) (plist-get server :name)
                                          (plist-get server :server-url)))
                                  (t3-agent--servers))))
        (root (t3-agent-compose--local-root)))
    (unless (equal name t3-agent-compose--server)
      (setq t3-agent-compose--server name
            t3-agent-compose--project-id nil
            t3-agent-compose--selection nil
            t3-agent-compose--root root)
      (t3-agent--shell-follow name)
      (t3-agent-compose--read-config)
      (t3-agent-compose--guess-project (list name)))
    (force-mode-line-update)))

(defun t3-agent-compose--local-root ()
  "Return the local directory of the project of the new thread, or nil."
  (or t3-agent-compose--root
      (when-let* ((directory (t3-agent--project-directory (t3-agent-compose--project))))
        (t3-agent--local-path (t3-agent--server t3-agent-compose--server) directory))))

(defun t3-agent-compose--guess-project (names)
  "Choose the project for `t3-agent-compose--root' among the servers NAMES.
A project in the same directory wins over one with the same name."
  (when-let* ((root t3-agent-compose--root)
              (found (seq-some
                      (lambda (matches)
                        (seq-some (lambda (name)
                                    (when-let* ((project (seq-find (lambda (project)
                                                                     (funcall matches name project))
                                                                   (t3-agent--shell-projects name))))
                                      (cons name (alist-get 'id project))))
                                  names))
                      (list (lambda (name project)
                              (t3-agent--project-matches-p (t3-agent--server name) project root))
                            (lambda (_ project) (t3-agent--project-named-p project root))))))
    (setq t3-agent-compose--server (car found)
          t3-agent-compose--project-id (cdr found)
          t3-agent-compose--root nil)
    (t3-agent-compose--read-config)))


;;; References to files

(defun t3-agent-compose--reference-path (file)
  "Return the name of the local FILE for the agent of this composer.
It is relative to the project when FILE is inside, and the name on the
server otherwise."
  (let* ((server (t3-agent--server t3-agent-compose--server))
         (project (if t3-agent-compose--thread-id
                      (t3-agent--shell-project
                       t3-agent-compose--server
                       (alist-get 'projectId (t3-agent--shell-thread t3-agent-compose--server
                                                                     t3-agent-compose--thread-id)))
                    (t3-agent-compose--project)))
         (directory (t3-agent--project-directory project))
         (root (cond (directory (t3-agent--local-path server directory))
                     (t3-agent-compose--root)))
         (inside (lambda (name directory)
                   (when (string-prefix-p (file-name-as-directory directory) name)
                     (substring name (length (file-name-as-directory directory)))))))
    (or (and root (funcall inside file root))
        (and root (not (file-remote-p file))
             (funcall inside (file-truename file) (file-truename root)))
        (and directory (file-remote-p file)
             (funcall inside (file-remote-p file 'localname) directory))
        (t3-agent--server-path server file))))

(defun t3-agent-compose--lines (start end)
  "Return the lines from START to END as (FIRST . LAST).
A region that ends at the start of a line does not include that line."
  (save-restriction
    (widen)
    (cons (line-number-at-pos start)
          (line-number-at-pos (if (and (> end start)
                                       (save-excursion (goto-char end) (bolp)))
                                  (1- end)
                                end)))))

(defun t3-agent-compose-context (&optional snippet)
  "Return a reference to the region or line of the current buffer.
The value is a property list with the keys :file, :lines and :text.
:text is the text of the lines when SNIPPET is non-nil."
  (let* ((file (or (buffer-file-name (buffer-base-buffer))
                   (user-error "This buffer does not visit a file")))
         (region (use-region-p))
         (lines (if region (t3-agent-compose--lines (region-beginning) (region-end))
                  (t3-agent-compose--lines (point) (point)))))
    (list :file file
          :lines lines
          :language (string-remove-suffix "-mode" (string-remove-suffix "-ts-mode"
                                                                        (symbol-name major-mode)))
          :text (when snippet
                  (if region
                      (buffer-substring-no-properties (region-beginning) (region-end))
                    (buffer-substring-no-properties (pos-bol) (pos-eol)))))))

(defun t3-agent-compose--format-context (context)
  "Return the CONTEXT of `t3-agent-compose-context' as text for the agent."
  (pcase-let* ((`(,first . ,last) (plist-get context :lines))
               (reference (concat (t3-agent-compose--reference-path (plist-get context :file))
                                  (cond ((null first) "")
                                        ((= first last) (format ":%d" first))
                                        (t (format ":%d-%d" first last)))))
               (text (plist-get context :text)))
    (if (null text) reference
      (let ((fence "```"))
        (while (string-search fence text)
          (setq fence (concat fence "`")))
        (format "%s\n%s%s\n%s\n%s\n" reference fence (plist-get context :language)
                (string-trim-right text "\n+") fence)))))

(defun t3-agent-compose-add-context (buffer context)
  "Insert CONTEXT at point in the composer BUFFER."
  (let ((insert-text
         (lambda ()
           (when t3-agent-compose--sending
             (user-error "The composer is sending its message"))
           (let ((text (t3-agent-compose--format-context context)))
             (cond ((plist-get context :text) (unless (bolp) (insert "\n")))
                   ((not (or (bolp) (memq (char-before) '(?\s ?\t)))) (insert " ")))
             (insert text)
             (unless (plist-get context :text) (insert " "))))))
    (if-let* ((window (get-buffer-window buffer t)))
        (with-selected-window window (funcall insert-text))
      (with-current-buffer buffer (funcall insert-text)))))

(defun t3-agent-compose-insert-context (buffer &optional snippet)
  "Insert a reference to the file that BUFFER visits.
The reference names the region of BUFFER or else its current line.
With a prefix argument SNIPPET, insert the text too."
  (interactive
   (let ((buffers (seq-filter (lambda (buffer) (buffer-local-value 'buffer-file-name buffer))
                              (delete-dups (append (mapcar #'window-buffer (window-list nil 'no-minibuf))
                                                   (buffer-list))))))
     (unless buffers
       (user-error "No buffer visits a file"))
     (list (completing-read (format-prompt "Refer to" (buffer-name (car buffers)))
                            (mapcar #'buffer-name buffers) nil t nil nil
                            (buffer-name (car buffers)))
           current-prefix-arg)))
  (t3-agent-compose-add-context
   (current-buffer)
   (let ((window (get-buffer-window buffer)))
     (with-current-buffer buffer
       (save-excursion
         (when window (goto-char (window-point window)))
         (t3-agent-compose-context snippet))))))

(defun t3-agent-compose-current-buffer ()
  "Return the composer that you used last, or nil."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer (derived-mode-p 't3-agent-compose-mode)))
            (buffer-list)))


;;; Mode

(defun t3-agent-compose--mode-text ()
  "Return where a new thread works and what it may do, or the delivery."
  (if t3-agent-compose--thread-id
      (symbol-name t3-agent-compose--delivery)
    (format "%s (%s)"
            (if (eq t3-agent-compose--workspace 'root) "in project" "in worktree")
            (t3-agent-compose--runtime-mode (t3-agent--server t3-agent-compose--server)))))

(defun t3-agent-compose--server-text ()
  "Return the name of the server, or an empty string for the only one."
  (or (and (cdr (t3-agent--servers)) t3-agent-compose--server) ""))

(defun t3-agent-compose--mode-line ()
  "Return the name of the server for the mode line, or an empty string."
  (let ((name (t3-agent--escape-percent (t3-agent-compose--server-text))))
    (if (string-empty-p name) "" (concat ":" name))))

(defun t3-agent-compose--hints ()
  "Return the key hints of the composer, longest first.
Every hint keeps its full key sequence so none reads as a bare key."
  (let ((keys '(("C-c C-c" "send") ("C-c C-k" "cancel")
                ("C-c C-m" "model") ("C-c C-q" "mode"))))
    (cons (mapconcat (pcase-lambda (`(,key ,label))
                       (t3-agent--key-hint key label " "))
                     keys " ")
          (cl-loop for count from (length keys) downto 1
                   collect (mapconcat (lambda (entry) (apply #'t3-agent--key-hint entry))
                                      (seq-take keys count) " ")))))

(defun t3-agent-compose--header ()
  "Return the header line of the composer, which fits into its window."
  (let* ((width (t3-agent--window-width))
         (new (null t3-agent-compose--thread-id))
         (project (alist-get 'title (t3-agent-compose--project)))
         (selection (t3-agent-compose--current-selection))
         (model (if selection (t3-agent--selection-label selection) "default"))
         (hints (if t3-agent-compose--sending
                    (list (propertize "Sending..." 'face 't3-agent-running))
                  (t3-agent-compose--hints))))
    (t3-agent--fit-header
     width
     (list (if new (cons (propertize "New thread" 'face 't3-agent-strong) 0)
             (cons (propertize (t3-agent--one-line (or t3-agent-compose--title "Message") width)
                               'face 't3-agent-strong)
                   20))
           (when new
             (if project (cons (propertize project 'face 't3-agent-project) 12)
               (list (t3-agent--key-hint "C-c C-o" "project"))))
           (cons model (if selection 16 0))
           ;; The mode line names the server too, so it may go away here.
           (cons (propertize (t3-agent-compose--server-text) 'face 't3-agent-server) 0)
           (list (t3-agent-compose--mode-text)))
     (or (cdr hints) hints)
     (car hints))))

(defun t3-agent-compose--read-config ()
  "Read the settings of the server, which name the mode of new threads."
  (let ((buffer (current-buffer)))
    (vow-catch
     (vow-then (t3-agent--config (t3-agent--server t3-agent-compose--server))
               (lambda (_)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer (force-mode-line-update)))))
     ;; Sending the message reads them again and reports an error.
     #'ignore)))

(defun t3-agent-compose--shell-changed ()
  "Look for the project of a new thread after a list changed."
  (when t3-agent-compose--root
    (t3-agent-compose--guess-project (t3-agent--server-names)))
  (force-mode-line-update))

(defvar-keymap t3-agent-compose-mode-map
  :doc "Keymap of the composer."
  :parent text-mode-map
  "C-c C-c" #'t3-agent-compose-send
  "C-c C-k" #'t3-agent-compose-cancel
  "C-c C-m" #'t3-agent-compose-select-model
  "C-c C-r" #'t3-agent-compose-select-options
  "C-c C-q" #'t3-agent-compose-cycle-delivery
  "C-c C-o" #'t3-agent-compose-select-project
  "C-c C-s" #'t3-agent-compose-select-server
  "C-c C-x" #'t3-agent-compose-insert-context)

(define-derived-mode t3-agent-compose-mode text-mode "T3-Compose"
  "Major mode for writing a message to a T3 Code thread.

\\{t3-agent-compose-mode-map}"
  :interactive nil
  (setq header-line-format '(:eval (t3-agent-compose--header))
        mode-line-process '(:eval (t3-agent-compose--mode-line)))
  (setq-local t3-agent--shell-function #'t3-agent-compose--shell-changed)
  (visual-line-mode 1))

(defun t3-agent-compose--find (name thread-id)
  "Return the composer for THREAD-ID on the server NAME, or nil."
  (seq-find (lambda (buffer)
              (and (equal (buffer-local-value 't3-agent-compose--thread-id buffer) thread-id)
                   (equal (buffer-local-value 't3-agent-compose--server buffer) name)
                   (with-current-buffer buffer (derived-mode-p 't3-agent-compose-mode))))
            (buffer-list)))

(defun t3-agent-compose-open (name thread-id title)
  "Open the composer for THREAD-ID, called TITLE, on the server NAME."
  (let ((buffer (or (t3-agent-compose--find name thread-id)
                    (generate-new-buffer (format "*t3 compose: %s*" (t3-agent--buffer-title title))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 't3-agent-compose-mode)
        (t3-agent-compose-mode)
        (setq t3-agent-compose--server name
              t3-agent-compose--thread-id thread-id)
        (t3-agent--shell-follow name))
      (setq t3-agent-compose--title title))
    (pop-to-buffer buffer)
    buffer))

(defun t3-agent-compose-new-buffer (&optional name root)
  "Return the composer of a new thread, on the server NAME.
ROOT is the local project whose counterpart on the server is chosen.
Without NAME, use the first server that has such a project."
  (let ((buffer (get-buffer-create t3-agent-compose-new-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 't3-agent-compose-mode)
        (t3-agent-compose-mode)
        (setq t3-agent-compose--server (or name (car (t3-agent--server-names))))
        (dolist (server (if name (list name) (t3-agent--server-names)))
          (t3-agent--shell-follow server))
        (t3-agent-compose--read-config))
      (when (and root (string-empty-p (t3-agent-compose--text)))
        (setq t3-agent-compose--root root)
        (t3-agent-compose--guess-project (if name (list name) (t3-agent--server-names)))))
    buffer))

(defun t3-agent-compose-new-thread (&optional name root)
  "Write a new thread on the server NAME for the local project ROOT."
  (pop-to-buffer (t3-agent-compose-new-buffer name root)))

(provide 't3-agent-compose)

;;; t3-agent-compose.el ends here
