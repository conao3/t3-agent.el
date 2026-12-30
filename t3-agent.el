;;; t3-agent.el --- Frontend for T3 Code agent threads  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience tools processes
;; Package-Requires: ((emacs "31.1") (vow "0.0.1"))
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

;; t3-agent.el is an Emacs frontend for T3 Code
;; (https://github.com/pingdotgg/t3code), which runs coding agents in
;; threads.  It follows the server with `t3wire'
;; (https://github.com/conao3/rust-t3wire) 0.2.0 or newer, so nothing is
;; polled, and what you write is recorded as written by you.
;;
;; `M-x t3-agent' lists the threads of every server in
;; `t3-agent-servers'.  A mark shows which threads run, which wait for
;; you and which have a result that you have not read; `N' moves to the
;; next one that needs you.  RET opens a thread: its conversation
;; streams in as the agent works, the work between messages folds into
;; one line (TAB opens it), and `a' answers an approval or a question.
;; `c' writes a message to the thread, and `+' in the list starts a new
;; thread.
;;
;; `M-x t3-agent-new-thread' starts a thread for the current project,
;; `M-x t3-agent-insert-context' puts a reference such as
;; src/main.rs:10-20 into the message that you are writing, and
;; `M-x t3-agent-send-region' does so with the text of the region.
;;
;; For a server on another machine, give its URL and SSH host:
;;
;;   (setq t3-agent-servers
;;         \='((:name "local")
;;           (:name "desk" :server-url "https://desk.example.ts.net:8443"
;;            :ssh-host "desk")))
;;
;; Access tokens are issued there with the `t3' command over SSH and
;; saved for you only.  A token that can write is first issued when you
;; first write.

;;; Code:

(require 't3-agent-core)
(require 't3-agent-timeline)
(require 't3-agent-compose)
(require 't3-agent-thread)
(require 't3-agent-list)

;;;###autoload
(defun t3-agent ()
  "Open the list of T3 Code threads."
  (interactive)
  (pop-to-buffer-same-window (t3-agent-list-buffer (t3-agent--project-root))))

;;;###autoload
(defun t3-agent-project-threads ()
  "Open the list of the T3 Code threads of the current project."
  (interactive)
  (t3-agent-list-show-project (or (t3-agent--project-root)
                                  (user-error "This buffer is not in a project"))))

;;;###autoload
(defun t3-agent-new-thread ()
  "Write the first message of a new thread for the current project.
When the region is active, start with a reference to it."
  (interactive)
  (let ((context (and (use-region-p) (buffer-file-name (buffer-base-buffer))
                      (t3-agent-compose-context t)))
        (buffer (t3-agent-compose-new-buffer nil (t3-agent--project-root))))
    (when context
      (t3-agent-compose-add-context buffer context))
    (pop-to-buffer buffer)))

(defun t3-agent--composer ()
  "Return the composer that you used last, or one for a new thread."
  (or (t3-agent-compose-current-buffer)
      (t3-agent-compose-new-buffer nil (t3-agent--project-root))))

;;;###autoload
(defun t3-agent-insert-context (&optional snippet)
  "Put a reference to the region or the current line into the composer.
With a prefix argument SNIPPET, add the text itself.  Use the composer
that you used last, or start one for a new thread."
  (interactive "P")
  (let ((context (t3-agent-compose-context snippet))
        (buffer (t3-agent--composer)))
    (t3-agent-compose-add-context buffer context)
    (display-buffer buffer)))

;;;###autoload
(defun t3-agent-send-region ()
  "Open the composer with a reference to the region and its text."
  (interactive)
  (unless (use-region-p)
    (user-error "The region is not active"))
  (let ((context (t3-agent-compose-context t))
        (buffer (t3-agent--composer)))
    (t3-agent-compose-add-context buffer context)
    (pop-to-buffer buffer)))

(provide 't3-agent)

;;; t3-agent.el ends here
