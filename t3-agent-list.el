;;; t3-agent-list.el --- List of T3 Code threads  -*- lexical-binding: t; -*-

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

;; The list of threads of every configured server, kept up to date by
;; `t3wire shell follow-updates'.  A mark shows which threads run, which
;; wait for you and which have a result that you have not read.

;;; Code:

(require 'bookmark)
(require 'cl-lib)
(require 'hl-line)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 't3-agent-core)

(declare-function t3-agent-thread-open "t3-agent-thread")
(declare-function t3-agent-compose-new-thread "t3-agent-compose")

(defconst t3-agent-list-buffer-name "*t3 threads*"
  "Name of the thread list buffer.")

(defconst t3-agent-list--statuses
  '((approval "!" "Approval" t3-agent-attention)
    (input "?" "Input" t3-agent-attention)
    (action "?" "Action" t3-agent-attention)
    (request "?" "Request" t3-agent-attention)
    (working "*" "Running" t3-agent-running)
    (waiting "~" "Waiting" t3-agent-dim)
    (failed "x" "Failed" t3-agent-failed)
    (limited "x" "Limited" t3-agent-failed)
    (done "@" "Done" t3-agent-done))
  "Thread statuses with their mark, name and face.")

(defconst t3-agent-list--attention '(approval input action failed limited done)
  "Statuses of the threads that need you.")

(defvar-local t3-agent-list--server nil
  "Name of the only server shown, or nil for all.")

(defvar-local t3-agent-list--filter nil
  "Text that a shown thread contains, or nil.")

(defvar-local t3-agent-list--project nil
  "The project whose threads are shown, or nil for all.
It is the root of a local project, or (title . TITLE) for the projects
with that title on the servers.")

(defvar-local t3-agent-list--origin nil
  "Root of the local project from which the list was opened, or nil.")

(defvar-local t3-agent-list--settled t
  "Non-nil means show settled threads.")

(defvar-local t3-agent-list--archived nil
  "Non-nil means show the archived threads instead of the others.")

(defvar-local t3-agent-list--draw-timer nil
  "Timer of the next redraw, or nil.")

(defvar-local t3-agent-list--clock nil
  "Timer that keeps ages and running times up to date.")

(defvar t3-agent-list--drawing nil
  "Non-nil while `t3-agent-list--draw' changes the buffer.")

(defvar-local t3-agent-list--shown 0
  "Number of threads in the list.")

(defvar-local t3-agent-list--width nil
  "Window width for which the list was drawn.")


;;; Rows

(cl-defstruct (t3-agent-list--row (:constructor t3-agent-list--row-create) (:copier nil))
  "One thread of the list."
  server thread project status)

(defun t3-agent-list--listed-p (thread)
  "Return non-nil when THREAD has a row of its own.
Subagents, side chats and workflow steps belong to their parent."
  (let ((lineage (alist-get 'lineage thread)))
    (not (or (equal (alist-get 'relationshipToParent lineage) "subagent")
             (alist-get 'sideChat lineage)
             (alist-get 'workflowStep lineage)))))

(defun t3-agent-list--live-p (thread)
  "Return non-nil when a run of THREAD is in progress."
  (and (member (alist-get 'status thread) (cons "queued" t3-agent--active-run-statuses)) t))

(defun t3-agent-list--subagent-requests (threads)
  "Return what the subagents in the table THREADS ask, by parent id.
A parent that runs answers the questions of its subagents itself."
  (let ((requests (make-hash-table :test #'equal)))
    (maphash
     (lambda (_ child)
       (let* ((kind (t3-agent--get child 'pendingRuntimeRequest 'kind))
              (request (cond ((member kind '(nil "auth_refresh")) nil)
                             ((equal kind "user_input") "user_input")
                             (t "approval")))
              (parent-id (t3-agent--get child 'lineage 'parentThreadId))
              (seen (list (alist-get 'id child))))
         (when (and request (not (t3-agent-list--listed-p child))
                    (or (t3-agent-list--live-p child)
                        (t3-agent--get child 'pendingRuntimeRequest 'userOnly)))
           (while (and parent-id (not (member parent-id seen)))
             (push parent-id seen)
             (let ((parent (gethash parent-id threads)))
               (if (and (equal request "user_input")
                        (or (null parent) (t3-agent-list--live-p parent)))
                   (setq parent-id nil)
                 (unless (equal (gethash parent-id requests) "approval")
                   (puthash parent-id request requests))
                 (setq parent-id (and parent (not (t3-agent-list--listed-p parent))
                                      (t3-agent--get parent 'lineage 'parentThreadId)))))))))
     threads)
    requests))

(defun t3-agent-list--project-ids (server)
  "Return the ids of the projects of SERVER that pass the project filter.
A local project matches those in the same directory, or else those with
the same name."
  (let ((projects (t3-agent--shell-projects (plist-get server :name)))
        (title (and (consp t3-agent-list--project) (cdr t3-agent-list--project))))
    (mapcar (lambda (project) (alist-get 'id project))
            (if title
                (seq-filter (lambda (project) (equal (alist-get 'title project) title)) projects)
              (t3-agent-list--local-projects server projects)))))

(defun t3-agent-list--local-projects (server projects)
  "Return those of the PROJECTS of SERVER that are the local project shown."
  (or (seq-filter (lambda (project)
                    (t3-agent--project-matches-p server project t3-agent-list--project))
                  projects)
      (seq-filter (lambda (project)
                    (t3-agent--project-named-p project t3-agent-list--project))
                  projects)))

(defun t3-agent-list--settled-p (thread)
  "Return non-nil when THREAD is settled."
  (equal (alist-get 'settledOverride thread) "settled"))

(defun t3-agent-list--matches-p (row)
  "Return non-nil when ROW contains the text filter."
  (or (null t3-agent-list--filter)
      (let ((thread (t3-agent-list--row-thread row))
            (needle (downcase t3-agent-list--filter)))
        (seq-some (lambda (text) (and text (string-search needle (downcase text))))
                  (append (list (alist-get 'title thread)
                                (alist-get 'title (t3-agent-list--row-project row))
                                (t3-agent--get thread 'modelSelection 'model)
                                (alist-get 'id thread))
                          (alist-get 'tags thread))))))

(defun t3-agent-list--server-rows (server)
  "Return the rows of the threads of SERVER that pass the filters."
  (when-let* ((name (plist-get server :name))
              (shell (gethash name t3-agent--shells)))
    (let* ((tables (t3-agent--shell-tables shell))
           (active (t3-agent--tables-threads tables))
           (requests (t3-agent-list--subagent-requests active))
           (project-ids (and t3-agent-list--project (t3-agent-list--project-ids server)))
           (rows nil))
      (maphash
       (lambda (id thread)
         (when (and (t3-agent-list--listed-p thread)
                    (or t3-agent-list--archived t3-agent-list--settled
                        (not (t3-agent-list--settled-p thread)))
                    (or (null t3-agent-list--project)
                        (member (alist-get 'projectId thread) project-ids)))
           (let ((row (t3-agent-list--row-create
                       :server name :thread thread
                       :project (gethash (alist-get 'projectId thread)
                                         (t3-agent--tables-projects tables))
                       :status (t3-agent--thread-status thread (gethash id requests)))))
             (when (t3-agent-list--matches-p row)
               (push row rows)))))
       (if t3-agent-list--archived (t3-agent--tables-archived tables) active))
      rows)))

(defun t3-agent-list--badge (row)
  "Return the status of ROW in brackets, or an empty string."
  (if-let* ((status (alist-get (t3-agent-list--row-status row) t3-agent-list--statuses)))
      (let* ((thread (t3-agent-list--row-thread row))
             (started (or (alist-get 'activityRunStartedAt thread)
                          (alist-get 'startedAt (t3-agent--thread-latest-run thread)))))
        (propertize (if (and (eq (t3-agent-list--row-status row) 'working) started)
                        (format "[%s %s]" (nth 1 status) (t3-agent--elapsed started))
                      (format "[%s]" (nth 1 status)))
                    'face (nth 2 status)))
    ""))

(defun t3-agent-list--title (row)
  "Return the title column of ROW: its status, the title and its tags.
The status comes first, so that a narrow window still shows it."
  (let* ((thread (t3-agent-list--row-thread row))
         (title (t3-agent--one-line (alist-get 'title thread) 200))
         (done (eq (t3-agent-list--row-status row) 'done)))
    (string-join
     (seq-remove #'string-empty-p
                 (append (list (t3-agent-list--badge row)
                               (propertize title 'face (if done 't3-agent-unread 'default)
                                           'help-echo (alist-get 'title thread)))
                         (mapcar (lambda (tag) (propertize (concat "#" tag) 'face 't3-agent-tag))
                                 (alist-get 'tags thread))))
     " ")))

(defun t3-agent-list--fit-title (title)
  "Return the column text TITLE cut to the width that the window leaves.
The whole text stays in the tooltip."
  (propertize (if t3-agent-list--width
                  (t3-agent--cut title (t3-agent-list--title-width))
                title)
              'help-echo (substring-no-properties title)))

(defun t3-agent-list--entry (row)
  "Return the `tabulated-list-entries' element of ROW."
  (let* ((thread (t3-agent-list--row-thread row))
         (status (alist-get (t3-agent-list--row-status row) t3-agent-list--statuses))
         (updated (alist-get 'updatedAt thread))
         (dim (or (alist-get 'archivedAt thread)
                  (and (t3-agent-list--settled-p thread)
                       (eq (t3-agent-list--row-status row) 'ready))))
         (cells (append
                 (list (propertize (or (nth 0 status) "") 'face (or (nth 2 status) 'default)))
                 (when (t3-agent-list--host-column-p)
                   (list (propertize (t3-agent-list--row-server row) 'face 't3-agent-server)))
                 (list (propertize (or (alist-get 'title (t3-agent-list--row-project row)) "")
                                   'face 't3-agent-project)
                       (copy-sequence (or (t3-agent--get thread 'modelSelection 'model) ""))
                       (propertize (t3-agent--age updated) 'face 't3-agent-dim
                                   'help-echo updated)
                       (t3-agent-list--fit-title (t3-agent-list--title row))))))
    (when dim
      (dolist (cell cells)
        (put-text-property 0 (length cell) 'face 't3-agent-settled cell)))
    (list (cons (t3-agent-list--row-server row) (alist-get 'id thread))
          (vconcat cells))))

(defun t3-agent-list--newer-p (entry other)
  "Return non-nil when the thread of ENTRY changed after that of OTHER."
  (let ((time (lambda (entry)
                (or (t3-agent--time
                     (alist-get 'updatedAt (t3-agent--shell-thread (caar entry) (cdar entry))))
                    0))))
    (> (funcall time entry) (funcall time other))))

(defun t3-agent-list--title-before-p (entry other)
  "Return non-nil when the thread title of ENTRY sorts before that of OTHER."
  (let ((title (lambda (entry)
                 (downcase (or (alist-get 'title (t3-agent--shell-thread (caar entry) (cdar entry)))
                               "")))))
    (string< (funcall title entry) (funcall title other))))


;;; Drawing

(defun t3-agent-list--visible-servers ()
  "Return the servers whose threads are shown."
  (seq-filter (lambda (server)
                (or (null t3-agent-list--server)
                    (equal (plist-get server :name) t3-agent-list--server)))
              (t3-agent--servers)))

(defun t3-agent-list--filter-text ()
  "Return a description of the active filters, or an empty string."
  (string-join
   (delq nil (list (when t3-agent-list--archived "archived")
                   (unless t3-agent-list--settled "unsettled")
                   (when t3-agent-list--server (concat "server:" t3-agent-list--server))
                   (when t3-agent-list--project
                     (concat "project:"
                             (if (consp t3-agent-list--project) (cdr t3-agent-list--project)
                               (file-name-nondirectory
                                (directory-file-name t3-agent-list--project)))))
                   (when t3-agent-list--filter (format "\"%s\"" t3-agent-list--filter))))
   " "))

(defun t3-agent-list--header-suffix ()
  "Return the filters for the end of the header line."
  (let ((text (t3-agent-list--filter-text)))
    (if (string-empty-p text) ""
      (concat "  " (propertize (t3-agent--escape-percent (format "[%s]" text))
                               'face 't3-agent-attention)))))

(defun t3-agent-list--states ()
  "Return the states of the connections to the servers that are shown."
  (seq-keep (lambda (server)
              (when-let* ((shell (gethash (plist-get server :name) t3-agent--shells)))
                (t3-agent--shell-state shell)))
            (t3-agent-list--visible-servers)))

(defun t3-agent-list--empty-text ()
  "Return the line that explains why the list has no thread."
  (pcase-let ((`(,text ,key ,action)
               (cond ((memq 'connecting (t3-agent-list--states)) '("Loading threads..."))
                     (t3-agent-list--filter '("No threads match filter." "F" "to clear filter"))
                     (t3-agent-list--project
                      '("No threads match filter." "p" "to show all projects"))
                     (t3-agent-list--server '("No threads match filter." "H" "to change the server"))
                     (t3-agent-list--archived
                      '("No archived threads." "A" "to return to active threads"))
                     ((not t3-agent-list--settled)
                      '("No unsettled threads." "S" "to show settled threads"))
                     (t '("No threads yet." "c" "to start a new thread")))))
    (concat (propertize (concat text (when key "  (Press ")) 'face 't3-agent-dim)
            (when key (t3-agent--key-hint key (concat action ".)") " ")))))

(defun t3-agent-list--footer ()
  "Return the lines below the last thread."
  (let ((empty (zerop t3-agent-list--shown)) (lines nil) (errors nil) (older 0))
    (dolist (server (t3-agent-list--visible-servers))
      (let* ((name (plist-get server :name))
             (shell (gethash name t3-agent--shells)))
        (when shell
          (cl-incf older (t3-agent--tables-older (t3-agent--shell-tables shell)))
          (pcase (t3-agent--shell-state shell)
            ('connecting
             (unless empty
               (push (propertize (if (cdr (t3-agent--servers))
                                     (format "Connecting to %s..." name)
                                   "Connecting...")
                                 'face 't3-agent-dim)
                     lines)))
            ((or 'failed 'retrying)
             (push (propertize (format "%s: %s" name (or (t3-agent--shell-error shell) "stopped"))
                               'face 't3-agent-failed)
                   errors))))))
    (when empty
      (push (t3-agent-list--empty-text) lines))
    (setq lines (append errors lines))
    (when (and (> older 0) t3-agent-list--settled (not t3-agent-list--archived)
               (seq-every-p (lambda (state) (eq state 'live)) (t3-agent-list--states)))
      (push (propertize (format "%d older settled threads are not listed." older)
                        'face 't3-agent-dim)
            lines))
    (mapconcat (lambda (line) (concat line "\n")) (nreverse lines) "")))

(defun t3-agent-list--mode-line ()
  "Return the number of threads, the filters and the errors for the mode line."
  (let* ((states (t3-agent-list--states))
         (failed (seq-count (lambda (state) (eq state 'failed)) states))
         (tags (delq nil (list (when t3-agent-list--archived "archived")
                               (unless t3-agent-list--settled "unsettled")
                               (when (or t3-agent-list--filter t3-agent-list--project
                                         t3-agent-list--server)
                                 "filter")))))
    (concat (format ":%d" t3-agent-list--shown)
            (when tags (format " [%s]" (string-join tags " ")))
            (cond ((> failed 0) (format " (%d %s)" failed (if (= failed 1) "error" "errors")))
                  ((memq 'retrying states) " (reconnecting)")
                  ((memq 'connecting states) " (connecting)")))))


;;; Columns

(defun t3-agent-list--host-column-p ()
  "Return non-nil when the list says on which server a thread is."
  (and (cdr (t3-agent--servers)) t))

(defun t3-agent-list--format ()
  "Return the columns for the servers and the width of the window."
  (let ((narrow (and t3-agent-list--width (< t3-agent-list--width 105))))
    (vconcat [("St" 2 nil)]
             (when (t3-agent-list--host-column-p) [("Host" 10 t)])
             `[("Project" ,(if narrow 14 16) t)
               ("Model" ,(if narrow 18 20) t)
               ("Age" 5 t3-agent-list--newer-p)
               ("Title" 0 t3-agent-list--title-before-p)])))

(defun t3-agent-list--title-width ()
  "Return how many columns the window leaves for the title."
  (max 10 (- t3-agent-list--width 1
             (seq-reduce (lambda (sum column) (+ sum 1 (nth 1 column)))
                         (butlast (append tabulated-list-format nil)) 0))))

(defun t3-agent-list--fit-columns ()
  "Choose the columns for the window that shows the list."
  (setq t3-agent-list--width (t3-agent--window-width))
  (let ((format (t3-agent-list--format)))
    (unless (equal format tabulated-list-format)
      (setq tabulated-list-format format)
      (unless (assoc (car tabulated-list-sort-key) (append format nil))
        (setq tabulated-list-sort-key '("Age" . nil)))
      (tabulated-list-init-header)
      (t3-agent-list--complete-header))))

(defun t3-agent-list--resized (window)
  "Draw the list again when the width of its WINDOW changed."
  (with-current-buffer (window-buffer window)
    (when (and (derived-mode-p 't3-agent-list-mode)
               (not (equal t3-agent-list--width (t3-agent--window-width))))
      (t3-agent-list--schedule))))


;;; Printing

(defun t3-agent-list--goto (id line)
  "Move to the row ID, or to LINE when there is no such row."
  (goto-char (point-min))
  (while (not (or (eobp) (equal (tabulated-list-get-id) id)))
    (forward-line 1))
  (when (or (null id) (eobp))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun t3-agent-list--complete-header ()
  "Add the filters to the header line that `tabulated-list-init-header' made."
  (let ((suffix '(:eval (t3-agent-list--header-suffix))))
    (unless (and (consp header-line-format) (member suffix header-line-format))
      (setq header-line-format (list header-line-format suffix)))))

(defun t3-agent-list--changed (&rest _)
  "Draw the list again after a command of Tabulated List mode printed it.
Sorting, for one, removes the filters from the header and the footer."
  (unless t3-agent-list--drawing
    (t3-agent-list--complete-header)
    (t3-agent-list--schedule)))

(defun t3-agent-list--draw ()
  "Draw the list again, keeping each window on its thread."
  (when t3-agent-list--draw-timer
    (cancel-timer t3-agent-list--draw-timer)
    (setq t3-agent-list--draw-timer nil))
  (let* ((inhibit-read-only t)
         (t3-agent-list--drawing t)
         (_ (t3-agent-list--fit-columns))
         (rows (seq-mapcat #'t3-agent-list--server-rows (t3-agent-list--visible-servers)))
         (id (tabulated-list-get-id))
         (line (line-number-at-pos))
         (windows (mapcar (lambda (window)
                            (list window
                                  (save-excursion
                                    (goto-char (window-point window))
                                    (cons (tabulated-list-get-id) (line-number-at-pos)))
                                  (line-number-at-pos (window-start window))))
                          (get-buffer-window-list nil nil t))))
    (setq t3-agent-list--shown (length rows)
          tabulated-list-entries (mapcar #'t3-agent-list--entry rows)
          mode-line-process (t3-agent-list--mode-line))
    (tabulated-list-print t)
    (save-excursion
      (goto-char (point-max))
      (insert (t3-agent-list--footer)))
    (unless (and id (equal (tabulated-list-get-id) id))
      (t3-agent-list--goto id line))
    (pcase-dolist (`(,window ,place ,start) windows)
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- start))
        (set-window-start window (point) t)
        (t3-agent-list--goto (car place) (cdr place))
        (set-window-point window (point))))
    (set-buffer-modified-p nil)))

(defun t3-agent-list--schedule ()
  "Draw the list soon, once for all changes until then."
  (unless t3-agent-list--draw-timer
    (setq t3-agent-list--draw-timer
          (run-with-timer 0.1 nil
                          (lambda (buffer)
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (setq t3-agent-list--draw-timer nil)
                                (t3-agent-list--draw))))
                          (current-buffer)))))

(defun t3-agent-list--tick (buffer)
  "Update the ages in BUFFER while a window shows it."
  (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
    (with-current-buffer buffer
      (t3-agent-list--schedule))))

(defun t3-agent-list--stop-timers ()
  "Cancel the timers of the current buffer."
  (dolist (timer (list t3-agent-list--draw-timer t3-agent-list--clock))
    (when timer (cancel-timer timer)))
  (setq t3-agent-list--draw-timer nil
        t3-agent-list--clock nil))


;;; Commands

(defun t3-agent-list--id ()
  "Return the (SERVER . THREAD-ID) of the row at point, or signal an error."
  (or (tabulated-list-get-id) (user-error "No thread on this line")))

(defun t3-agent-list--thread ()
  "Return the thread of the row at point, or signal an error."
  (let ((id (t3-agent-list--id)))
    (or (t3-agent--shell-thread (car id) (cdr id)) (user-error "This thread is gone"))))

(defun t3-agent-list--send (type &rest fields)
  "Send the command TYPE with FIELDS for the thread at point."
  (let ((id (t3-agent-list--id)))
    (vow-catch (t3-agent--dispatch (t3-agent--server (car id)) type
                                   `((threadId . ,(cdr id)) ,@fields))
               #'t3-agent--report)))

(defun t3-agent-list-open (&optional other-window)
  "Open the thread at point, in another window when OTHER-WINDOW is non-nil."
  (interactive)
  (let ((id (t3-agent-list--id)))
    (t3-agent-thread-open (car id) (cdr id) (alist-get 'title (t3-agent-list--thread))
                          (and other-window '(nil (inhibit-same-window . t))))))

(defun t3-agent-list-open-other-window ()
  "Open the thread at point in another window."
  (interactive)
  (t3-agent-list-open t))

(defun t3-agent-list--status-at-point ()
  "Return the status of the row at point, or nil."
  (when-let* ((id (tabulated-list-get-id))
              (shell (gethash (car id) t3-agent--shells))
              (threads (t3-agent--tables-threads (t3-agent--shell-tables shell)))
              (thread (t3-agent--shell-thread (car id) (cdr id))))
    (t3-agent--thread-status thread (gethash (cdr id) (t3-agent-list--subagent-requests threads)))))

(defun t3-agent-list-next-attention ()
  "Move to the next thread that needs you, starting over at the end."
  (interactive)
  (let ((start (pos-bol)) (found nil) (wrapped nil))
    (save-excursion
      (forward-line 1)
      (while (not (or found (and wrapped (>= (point) start))))
        (cond ((eobp) (if wrapped (goto-char start)
                        (setq wrapped t)
                        (goto-char (point-min))))
              ((memq (t3-agent-list--status-at-point) t3-agent-list--attention)
               (setq found (point)))
              (t (forward-line 1)))))
    (cond (found (goto-char found))
          ((memq (t3-agent-list--status-at-point) t3-agent-list--attention)
           (message "No other thread needs you"))
          (t (message "No thread needs you")))))

(defun t3-agent-list-filter (text)
  "Show only threads that contain TEXT, or all when it is empty.
The title, project, model, tags and id of a thread count."
  (interactive (list (read-string "Filter threads: " t3-agent-list--filter)))
  (setq t3-agent-list--filter (unless (string-blank-p text) (string-trim text)))
  (t3-agent-list--draw))

(defun t3-agent-list--read-project ()
  "Read the title of a project on the servers that are shown."
  (let ((titles (seq-uniq
                 (seq-mapcat (lambda (server)
                               (seq-keep (lambda (project) (alist-get 'title project))
                                         (t3-agent--shell-projects (plist-get server :name))))
                             (t3-agent-list--visible-servers)))))
    (unless titles
      (user-error "No projects are known yet"))
    (let ((title (completing-read "Project: " titles nil t)))
      (when (string-empty-p title)
        (user-error "No project was chosen"))
      (cons 'title title))))

(defun t3-agent-list-toggle-project ()
  "Show only the threads of one project, or all again.
That is the project from which the list was opened, or else one that you
choose."
  (interactive)
  (setq t3-agent-list--project
        (unless t3-agent-list--project
          (or t3-agent-list--origin (t3-agent-list--read-project))))
  (t3-agent-list--draw))

(defun t3-agent-list-cycle-server ()
  "Show the threads of the next server, or of all after the last one."
  (interactive)
  (let ((names (t3-agent--server-names)))
    (setq t3-agent-list--server
          (if t3-agent-list--server (cadr (member t3-agent-list--server names)) (car names))))
  (t3-agent-list--draw)
  (message "Showing %s" (or t3-agent-list--server "all servers")))

(defun t3-agent-list-toggle-settled ()
  "Show or hide settled threads."
  (interactive)
  (setq t3-agent-list--settled (not t3-agent-list--settled))
  (t3-agent-list--draw))

(defun t3-agent-list-toggle-archived ()
  "Switch between the archived threads and the others."
  (interactive)
  (setq t3-agent-list--archived (not t3-agent-list--archived))
  (t3-agent-list--draw))

(defun t3-agent-list-settle ()
  "Settle the thread at point, or make a settled one active."
  (interactive)
  (if (t3-agent-list--settled-p (t3-agent-list--thread))
      (t3-agent-list--send "thread.unsettle" '(reason . "user"))
    (t3-agent-list--send "thread.settle")))

(defun t3-agent-list-archive ()
  "Archive the thread at point, or restore an archived one.
Point moves to the next thread at once."
  (interactive)
  (t3-agent-list--send (if (alist-get 'archivedAt (t3-agent-list--thread))
                           "thread.unarchive"
                         "thread.archive"))
  (forward-line 1)
  (unless (tabulated-list-get-id)
    (forward-line -1)))

(defun t3-agent-list-toggle-read ()
  "Mark the thread at point as read, or as unread when it is read."
  (interactive)
  (let ((thread (t3-agent-list--thread))
        (id (t3-agent-list--id)))
    (if (or (t3-agent--unseen-completion-p thread) (t3-agent--unseen-failure-p thread))
        (vow-catch (t3-agent--visit (t3-agent--server (car id)) (cdr id)
                                    (t3-agent--thread-times thread))
                   #'t3-agent--report)
      (t3-agent-list--send "thread.mark-unread"))))

(defun t3-agent-list-new-thread ()
  "Write the first message of a new thread."
  (interactive)
  (t3-agent-compose-new-thread
   (or t3-agent-list--server (car (tabulated-list-get-id)))
   (if (stringp t3-agent-list--project) t3-agent-list--project t3-agent-list--origin)))

(defun t3-agent-list--revert (&rest _)
  "Connect to the servers again; with a prefix argument, read all lists anew."
  (dolist (server (t3-agent--servers))
    (let ((shell (t3-agent--shell-follow (plist-get server :name))))
      (when current-prefix-arg
        (setf (t3-agent--shell-sequence shell) nil))
      (t3-agent--shell-connect shell)))
  (t3-agent-list--draw))

(defun t3-agent-list-neighbor (server thread-id step)
  "Return the (SERVER . THREAD-ID) of the row STEP lines from another row.
SERVER and THREAD-ID name that other row.  Return nil at an end of the
list or when the list is not open."
  (when-let* ((buffer (get-buffer t3-agent-list-buffer-name)))
    (with-current-buffer buffer
      (save-excursion
        (t3-agent-list--goto (cons server thread-id) 1)
        (when (and (equal (tabulated-list-get-id) (cons server thread-id))
                   (zerop (forward-line step)))
          (tabulated-list-get-id))))))


;;; Mode

(defvar-keymap t3-agent-list-mode-map
  :doc "Keymap of the thread list."
  :parent tabulated-list-mode-map
  "RET" #'t3-agent-list-open
  "o" #'t3-agent-list-open-other-window
  "N" #'t3-agent-list-next-attention
  "F" #'t3-agent-list-filter
  "p" #'t3-agent-list-toggle-project
  "H" #'t3-agent-list-cycle-server
  "S" #'t3-agent-list-toggle-settled
  "A" #'t3-agent-list-toggle-archived
  "s" #'t3-agent-list-settle
  "D" #'t3-agent-list-archive
  "r" #'t3-agent-list-toggle-read
  "+" #'t3-agent-list-new-thread
  "c" #'t3-agent-list-new-thread)

(define-derived-mode t3-agent-list-mode tabulated-list-mode "T3-Threads"
  "Major mode for the list of T3 Code threads.

The first column marks the status of a thread: `!' waits for an
approval, `?' waits for an answer, `*' runs, `~' waits for other work,
`x' failed, and `@' has a result that you have not read.

\\{t3-agent-list-mode-map}"
  :interactive nil
  (setq tabulated-list-format (t3-agent-list--format)
        tabulated-list-padding 0
        tabulated-list-sort-key '("Age" . nil))
  (tabulated-list-init-header)
  (t3-agent-list--complete-header)
  (setq-local revert-buffer-function #'t3-agent-list--revert
              bookmark-make-record-function #'t3-agent-list--bookmark
              t3-agent--shell-function #'t3-agent-list--schedule)
  (hl-line-mode 1)
  (add-hook 'after-change-functions #'t3-agent-list--changed nil t)
  (add-hook 'window-size-change-functions #'t3-agent-list--resized nil t)
  (add-hook 'window-buffer-change-functions #'t3-agent-list--resized nil t)
  (add-hook 'kill-buffer-hook #'t3-agent-list--stop-timers nil t)
  (add-hook 'change-major-mode-hook #'t3-agent-list--stop-timers nil t)
  (setq t3-agent-list--clock (run-with-timer 10 10 #'t3-agent-list--tick (current-buffer))))

(defun t3-agent-list-buffer (&optional root)
  "Return the thread list buffer, following every configured server.
ROOT is the local project from which the list is opened."
  (with-current-buffer (get-buffer-create t3-agent-list-buffer-name)
    (unless (derived-mode-p 't3-agent-list-mode)
      (t3-agent-list-mode))
    (when root
      (setq t3-agent-list--origin root))
    (dolist (name (t3-agent--server-names))
      (t3-agent--shell-follow name))
    (t3-agent-list--draw)
    (current-buffer)))

(defun t3-agent-list-show-project (root)
  "Open the thread list with only the threads of the local project ROOT."
  (let ((buffer (t3-agent-list-buffer root)))
    (with-current-buffer buffer
      (setq t3-agent-list--project root)
      (t3-agent-list--draw))
    (pop-to-buffer-same-window buffer)))

(defun t3-agent-list--bookmark ()
  "Return a bookmark record of the list and its filters."
  `("T3 Code threads"
    (filter . ,t3-agent-list--filter)
    (project . ,t3-agent-list--project)
    (server . ,t3-agent-list--server)
    (handler . t3-agent-list-bookmark-jump)))

;;;###autoload
(defun t3-agent-list-bookmark-jump (bookmark)
  "Open the thread list that BOOKMARK describes."
  (set-buffer (t3-agent-list-buffer))
  (setq t3-agent-list--filter (bookmark-prop-get bookmark 'filter)
        t3-agent-list--project (bookmark-prop-get bookmark 'project)
        t3-agent-list--server (bookmark-prop-get bookmark 'server))
  (t3-agent-list--draw))

(provide 't3-agent-list)

;;; t3-agent-list.el ends here
