;;; t3-agent-core.el --- Shared parts of t3-agent  -*- lexical-binding: t; -*-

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

;; Options, faces, servers and tokens, the `t3wire' runners, and the
;; project and thread lists that the t3-agent buffers share.
;;
;; Every read and write goes through `t3wire'.  The `t3' command only
;; issues, lists and revokes session tokens, on this machine or over SSH.

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'iso8601)
(require 'json)
(require 'message)
(require 'outline)
(require 'seq)
(require 'subr-x)
(require 'vow)

(defgroup t3-agent nil
  "Frontend for T3 Code agent threads."
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/t3-agent.el"))

(defcustom t3-agent-t3wire-program "t3wire"
  "Program that talks to the T3 Code server."
  :type 'string)

(defcustom t3-agent-t3-program "t3"
  "Program that issues session tokens for a T3 Code server."
  :type 'string)

(defcustom t3-agent-servers '((:name "local"))
  "T3 Code servers to connect to, as a list of property lists.
Each server has these properties, and only `:name' is required:

`:name' is the name that the buffers show.
`:server-url' is the URL of the server.  Without it, t3wire finds the
server that runs on this machine.
`:base-dir' is the data directory of the server.
`:ssh-host' is the SSH host that runs the server named by `:server-url'.
Tokens are issued there, and remote files open through it.
`:read-token-file' and `:operate-token-file' are files that hold a
token.  Without them, tokens are issued with the t3 command.

When the list is empty, the server on this machine is used."
  :type '(repeat (plist :key-type (choice (const :name) (const :server-url)
                                          (const :base-dir) (const :ssh-host)
                                          (const :read-token-file)
                                          (const :operate-token-file))
                        :value-type string)))

(defcustom t3-agent-timeline-initial-limit 100
  "Number of items at the end of a thread that are shown first."
  :type 'natnum)

(defcustom t3-agent-auto-visit t
  "Non-nil means mark a thread as read when you open or watch it.
This writes to the server, so it happens only when a token for writing
exists already.  It never issues one."
  :type 'boolean)

(defconst t3-agent--t3wire-minimum-version "0.2.0"
  "Oldest t3wire that has every command t3-agent uses.")

(defconst t3-agent--server-version "0.1.17"
  "Version of T3 Code that t3-agent was checked against.")

(defvar t3-agent--ssh-program "ssh"
  "Program that runs the t3 command on a remote host.")


;;; Faces

(defface t3-agent-unread '((t :inherit bold))
  "Face for the title of a thread with an unread result.")

(defface t3-agent-settled '((t :inherit shadow))
  "Face for the row of a settled or archived thread.")

(defface t3-agent-dim '((t :inherit shadow))
  "Face for times, hints and other secondary text.")

(defface t3-agent-server '((t :inherit font-lock-constant-face))
  "Face for server names.")

(defface t3-agent-project '((t :inherit font-lock-type-face))
  "Face for project names.")

(defface t3-agent-tag '((t :inherit font-lock-constant-face))
  "Face for thread tags.")

(defface t3-agent-attention '((t :inherit warning))
  "Face for threads and requests that wait for you.")

(defface t3-agent-running '((t :inherit font-lock-function-name-face))
  "Face for work in progress.")

(defface t3-agent-failed '((t :inherit error))
  "Face for failed work and error messages.")

(defface t3-agent-done '((t :inherit success))
  "Face for finished work.")

(defface t3-agent-heading '((t :inherit (header-line hl-line)))
  "Face for the header band of a message.")

(defface t3-agent-role '((t :inherit (bold font-lock-function-name-face)))
  "Face for the name of the author of a message.")

(defface t3-agent-section '((t :inherit shadow))
  "Face for the header of folded work.")

(defface t3-agent-strong '((t :inherit bold))
  "Face for headings inside messages.")

(defface t3-agent-emphasis '((t :inherit italic))
  "Face for emphasized text inside messages.")

(defface t3-agent-h1 '((t :inherit outline-1))
  "Face for headings of level 1 inside messages.")

(defface t3-agent-h2 '((t :inherit outline-2))
  "Face for headings of level 2 inside messages.")

(defface t3-agent-h3 '((t :inherit outline-3))
  "Face for the deeper headings inside messages.")

(defface t3-agent-quote-1 '((t :inherit message-cited-text-1))
  "Face for quotations inside messages.")

(defface t3-agent-quote-2 '((t :inherit message-cited-text-2))
  "Face for quotations inside quotations.")

(defface t3-agent-code '((t :inherit font-lock-constant-face))
  "Face for code inside messages.")

(defface t3-agent-button '((t :inherit link))
  "Face for buttons.")

(defface t3-agent-added '((t :inherit diff-added))
  "Face for counts of added lines.")

(defface t3-agent-removed '((t :inherit diff-removed))
  "Face for counts of removed lines.")


;;; JSON, identifiers and times

(defun t3-agent--parse-json (string)
  "Parse STRING as JSON into alists and lists."
  (json-parse-string string
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun t3-agent--encode-json (value)
  "Return VALUE as JSON text.
Objects are alists with symbol keys and arrays are vectors, so an
empty array is [] and false is `:false'."
  (let ((text (json-serialize value)))
    (if (multibyte-string-p text) text (decode-coding-string text 'utf-8))))

(defun t3-agent--get (alist &rest keys)
  "Follow KEYS through the nested ALIST."
  (while (and keys alist)
    (setq alist (and (consp alist) (alist-get (pop keys) alist))))
  alist)

(defun t3-agent--has-key-p (key alist)
  "Return non-nil when ALIST has an entry for KEY, even a nil one."
  (and (assq key alist) t))

(defun t3-agent--uuid ()
  "Return a new random UUID of version 4."
  (let ((bytes (secure-hash 'sha256 (format "%s-%s-%s-%s" (random) (random)
                                            (float-time) (emacs-pid)))))
    (format "%s-%s-4%s-%x%s-%s"
            (substring bytes 0 8) (substring bytes 8 12) (substring bytes 13 16)
            (logior 8 (logand 3 (string-to-number (substring bytes 16 17) 16)))
            (substring bytes 17 20) (substring bytes 20 32))))

(defun t3-agent--now ()
  "Return the current time in UTC as an ISO 8601 string with milliseconds."
  (format-time-string "%Y-%m-%dT%H:%M:%S.%3NZ" nil t))

(defvar t3-agent--time-cache (make-hash-table :test #'equal)
  "Parsed ISO 8601 strings.")

(defun t3-agent--time (string)
  "Return the ISO 8601 STRING as seconds since the epoch, or nil."
  (when (and (stringp string) (not (string-empty-p string)))
    (when (> (hash-table-count t3-agent--time-cache) 20000)
      (clrhash t3-agent--time-cache))
    (let ((cached (gethash string t3-agent--time-cache :missing)))
      (if (not (eq cached :missing))
          cached
        (puthash string
                 (condition-case nil
                     (float-time (encode-time (iso8601-parse string t)))
                   (error nil))
                 t3-agent--time-cache)))))

(defun t3-agent--age (string &optional now)
  "Return the age of the ISO 8601 STRING at NOW, such as 18s, 4m, 2h or 3d."
  (if-let* ((time (t3-agent--time string)))
      (let ((seconds (max 0 (floor (- (or now (float-time)) time)))))
        (cond ((< seconds 60) (format "%ds" seconds))
              ((< seconds 3600) (format "%dm" (/ seconds 60)))
              ((< seconds 86400) (format "%dh" (/ seconds 3600)))
              (t (format "%dd" (/ seconds 86400)))))
    ""))

(defun t3-agent--elapsed (string &optional now)
  "Return the time from the ISO 8601 STRING to NOW, such as 0:18 or 1:02:03."
  (if-let* ((time (t3-agent--time string)))
      (let ((seconds (max 0 (floor (- (or now (float-time)) time)))))
        (if (< seconds 3600)
            (format "%d:%02d" (/ seconds 60) (% seconds 60))
          (format "%d:%02d:%02d" (/ seconds 3600) (/ (% seconds 3600) 60) (% seconds 60))))
    ""))

(defun t3-agent--clock (string)
  "Return the ISO 8601 STRING as a short local time."
  (if-let* ((time (t3-agent--time string)))
      (format-time-string
       (if (equal (format-time-string "%F" time) (format-time-string "%F")) "%H:%M" "%F %H:%M")
       time)
    ""))

(defun t3-agent--escape-percent (string)
  "Return STRING for a mode line or header line, with each % doubled."
  (replace-regexp-in-string "%" "%%" (or string "") t t))

(defun t3-agent--one-line (string &optional width)
  "Return the first line of STRING that is not blank, cut to WIDTH columns."
  (let ((line (or (seq-find (lambda (line) (not (string-blank-p line)))
                            (split-string (or string "") "\n"))
                  "")))
    (truncate-string-to-width (string-trim line) (or width 100) nil nil "...")))


;;; Header lines and buffer names

(defun t3-agent--buffer-title (title)
  "Return TITLE cut to a length that leaves room in the mode line."
  (t3-agent--one-line title 36))

(defun t3-agent--key-hint (key label &optional separator)
  "Return text that says that KEY does LABEL.
SEPARATOR stands between them and is a colon by default."
  (concat (substitute-command-keys (format "\\`%s'" key))
          (propertize (concat (or separator ":") label) 'face 't3-agent-dim)))

(defun t3-agent--window-width ()
  "Return the width of the narrowest window that shows the current buffer.
Without such a window, it is the width of the selected window, where the
buffer is likely to appear."
  (let ((windows (get-buffer-window-list nil nil t)))
    (cond ((memq (selected-window) windows) (window-width))
          (windows (apply #'min (mapcar #'window-width windows)))
          (t (window-width)))))

(defun t3-agent--cut (text width)
  "Return TEXT cut to WIDTH columns, with an ellipsis that has its face."
  (if (<= (string-width text) width) text
    (truncate-string-to-width text (max width 0) nil nil
                              (propertize (substring "..." 0 (min 3 (max width 0)))
                                          'face (get-text-property 0 'face text)))))

(defun t3-agent--fit-header (width fields hints &optional roomy)
  "Return a header line of at most WIDTH columns with FIELDS and a hint.
FIELDS is a list of (TEXT . MINIMUM).  A MINIMUM of nil means that TEXT
is never cut, and 0 that it may go away.  Fields are cut in their order,
each down to its minimum before the next one.

HINTS is a list of hints that ends with the shortest one.  The first one
for which the fields can make room is used.  ROOMY is a longer hint for
when nothing has to be cut."
  (let* ((fields (seq-remove (lambda (field) (string-empty-p (or (car field) ""))) fields))
         (size (lambda (fields hint)
                 (apply #'+ 1 (string-width hint)
                        (mapcar (lambda (field) (+ 3 (string-width (car field)))) fields))))
         (smallest (seq-keep (pcase-lambda (`(,text . ,minimum))
                               (cond ((null minimum) (list text))
                                     ((> minimum 0) (list (t3-agent--cut text minimum)))))
                             fields))
         (hint (cond ((and roomy (<= (funcall size fields roomy) width)) roomy)
                     ((seq-find (lambda (hint) (<= (funcall size smallest hint) width)) hints))
                     ((car (last hints)))))
         (excess (- (funcall size fields hint) width))
         (parts (seq-keep (pcase-lambda (`(,text . ,minimum))
                            (let* ((full (string-width text))
                                   (cut (cond ((or (<= excess 0) (null minimum)) text)
                                              ((zerop minimum) nil)
                                              (t (t3-agent--cut
                                                  text (max (- full excess) (min full minimum)))))))
                              (setq excess (- excess (if cut (- full (string-width cut)) (+ full 3))))
                              cut))
                          fields)))
    ;; A % is one column wide on the screen, so it is doubled last.
    (concat " " (t3-agent--escape-percent (string-join (append parts (list hint)) " | ")))))


;;; Servers

(defun t3-agent--servers ()
  "Return the configured servers, or the one on this machine."
  (or t3-agent-servers '((:name "local"))))

(defun t3-agent--server (name)
  "Return the server called NAME, or signal an error."
  (or (seq-find (lambda (server) (equal (plist-get server :name) name)) (t3-agent--servers))
      (user-error "No server named %s in `t3-agent-servers'" name)))

(defun t3-agent--server-names ()
  "Return the names of the configured servers."
  (mapcar (lambda (server) (plist-get server :name)) (t3-agent--servers)))

(defun t3-agent--loopback-p (server)
  "Return non-nil when SERVER runs on this machine."
  (let ((url (plist-get server :server-url)))
    (or (null url)
        (and (string-match-p
              "\\`[a-z]+://\\(?:localhost\\|127\\.[0-9.]+\\|\\[::1\\]\\)\\(?:[:/]\\|\\'\\)" url)
             t))))

(defun t3-agent--ssh-host (server)
  "Return the SSH host of SERVER when it runs on another machine, or nil."
  (and (plist-get server :server-url) (plist-get server :ssh-host)))

(defun t3-agent--connection-args (server &optional token-file)
  "Return the t3wire arguments that connect to SERVER with TOKEN-FILE."
  (append (when-let* ((url (plist-get server :server-url)))
            (list "--server-url" url))
          (when-let* ((dir (and (not (t3-agent--ssh-host server)) (plist-get server :base-dir))))
            (list "--base-dir" (expand-file-name dir)))
          (when token-file
            (list "--token" (concat "file://" (expand-file-name token-file))))))


;;; Running commands

(define-error 't3-agent-error "T3 Code error")
(define-error 't3-agent-rpc-failed "T3 Code request failed" 't3-agent-error)

(defun t3-agent--local-directory ()
  "Return a local directory to run commands in."
  (if (and (not (file-remote-p default-directory))
           (file-directory-p default-directory))
      default-directory
    (expand-file-name "~/")))

(defun t3-agent--environment ()
  "Return the environment for commands.
It lacks the variables that would give t3wire another server or token
than the configured one."
  (append '("T3_SERVER_URL" "T3_TOKEN") process-environment))

(defun t3-agent--error-line (output)
  "Return the last error line that t3wire printed in OUTPUT, or nil."
  (seq-some (lambda (line)
              (when (string-prefix-p "{" line)
                (let ((record (condition-case nil
                                  (t3-agent--parse-json line)
                                (error nil))))
                  (and (equal (alist-get 'Type record) "error") record))))
            (reverse (split-string output "\n" t "[ \t\r]+"))))

(defun t3-agent--command-name (command)
  "Return COMMAND without its options, for messages."
  (let ((words (seq-take-while (lambda (word) (not (string-prefix-p "-" word))) command)))
    (string-join (cons (file-name-nondirectory (car words)) (seq-take (cdr words) 4)) " ")))

(defun t3-agent--run (command &optional input)
  "Run COMMAND with INPUT on its standard input and return a vow for its output.
Standard input is closed after INPUT, or at once without it.  When
COMMAND fails, the vow is rejected with (t3-agent-rpc-failed MESSAGE
CODE), where CODE is the machine-readable code that t3wire printed on
standard output, or nil."
  (let* ((default-directory (t3-agent--local-directory))
         (chunks nil)
         (start (lambda (&rest arguments)
                  (let ((process-environment (t3-agent--environment)))
                    (apply #'make-process
                           :noquery t
                           :filter (lambda (process chunk)
                                     (push chunk chunks)
                                     (internal-default-process-filter process chunk))
                           arguments)))))
    (vow-catch
     (vow-process-run command :input (or input "") :coding 'utf-8-unix :make-process start)
     (lambda (reason)
       (vow-rejected
        (pcase reason
          (`(vow-process-failed ,_ ,_ ,code ,stderr)
           (let ((line (t3-agent--error-line (string-join (nreverse chunks)))))
             (list 't3-agent-rpc-failed
                   (or (alist-get 'Message line)
                       (t3-agent--stderr-message stderr)
                       (format "%s exited with %s" (t3-agent--command-name command) code))
                   (alist-get 'Code line))))
          (_ reason)))))))

(defun t3-agent--warning-p (message)
  "Return non-nil when the standard error MESSAGE is only a warning."
  (string-prefix-p "warning:" message t))

(defun t3-agent--stderr-message (text)
  "Return the last line of the standard error TEXT that is not blank, or nil.
A warning counts only when there is nothing else."
  (let ((lines (mapcar (lambda (line) (string-remove-prefix "t3wire: " line))
                       (nreverse (split-string (or text "") "\n" t "[ \t\r]+")))))
    (or (seq-find (lambda (line) (not (t3-agent--warning-p line))) lines)
        (car lines))))

(defun t3-agent--error-code (reason)
  "Return the t3wire error code of the rejection REASON, or nil."
  (and (eq (car-safe reason) 't3-agent-rpc-failed) (nth 2 reason)))

(defun t3-agent--error-message (reason)
  "Return a one-line message for the rejection REASON."
  (pcase reason
    (`(t3-agent-rpc-failed ,message . ,_) (t3-agent--one-line message 300))
    (`(,(or 'error 'user-error) ,(and message (pred stringp))) message)
    (`(,(and symbol (pred symbolp)) . ,data) (error-message-string (cons symbol data)))
    (_ (format "%S" reason))))

(defun t3-agent--report (reason)
  "Show the rejection REASON in the echo area."
  (unless (memq (car-safe reason) '(vow-buffer-killed quit))
    (message "T3 Code: %s" (t3-agent--error-message reason))))

(defvar t3-agent--version-check nil
  "Cons of the checked t3wire program and the vow of its check, or nil.")

(defun t3-agent--check-version ()
  "Return a vow that is rejected unless t3wire is new enough.
The program is asked for its version once per session."
  (unless (equal (car t3-agent--version-check) t3-agent-t3wire-program)
    (setq t3-agent--version-check
          (cons t3-agent-t3wire-program
                (vow-catch
                 (vow-then
                  (t3-agent--run (list t3-agent-t3wire-program "--version"))
                  (lambda (output)
                    (let ((version (and (string-match "[0-9]+\\(?:\\.[0-9]+\\)+" output)
                                        (match-string 0 output))))
                      (when (or (null version)
                                (version< version t3-agent--t3wire-minimum-version))
                        (error "The t3wire %s is too old; t3-agent needs %s or newer"
                               (or version "found") t3-agent--t3wire-minimum-version))
                      version)))
                 (lambda (reason)
                   (setq t3-agent--version-check nil)
                   (vow-rejected reason))))))
  (cdr t3-agent--version-check))


;;; Tokens

(defun t3-agent--token-directory ()
  "Return the private directory of the saved tokens, creating it."
  (let ((dir (expand-file-name
              "t3-agent/tokens"
              (let ((state (getenv "XDG_STATE_HOME")))
                (if (and state (file-name-absolute-p state)) state
                  (expand-file-name "~/.local/state"))))))
    (with-file-modes #o700
      (make-directory dir t))
    (set-file-modes dir #o700)
    dir))

(defun t3-agent--server-hash (server)
  "Return 12 digits that name the sessions of this user and machine on SERVER."
  (substring (secure-hash 'sha256 (format "%S" (list (user-login-name)
                                                     (system-name)
                                                     (plist-get server :server-url)
                                                     (plist-get server :base-dir)
                                                     (t3-agent--ssh-host server))))
             0 12))

(defun t3-agent--token-path (server scope)
  "Return the file that holds the token of SERVER for SCOPE.
SCOPE is the symbol `read' or `operate'."
  (expand-file-name (format "%s-%s" (t3-agent--server-hash server) scope)
                    (t3-agent--token-directory)))

(defun t3-agent--write-token (file token)
  "Save TOKEN in FILE so that only the user can read it."
  (with-file-modes #o600
    (let ((coding-system-for-write 'utf-8-unix)
          (temporary (make-temp-file (concat file "."))))
      (unwind-protect
          (progn
            (write-region token nil temporary nil 'silent)
            (set-file-modes temporary #o600)
            (rename-file temporary file t))
        (when (file-exists-p temporary)
          (delete-file temporary)))))
  file)

(defun t3-agent--file-text (file)
  "Return the contents of FILE, or nil when it cannot be read."
  (when (and file (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (string-trim (buffer-string)))))

(defun t3-agent--token-text (file)
  "Return the token in FILE, or nil when it cannot be read or is empty."
  (let ((text (t3-agent--file-text file)))
    (unless (string-empty-p (or text ""))
      text)))

(defun t3-agent--remote-quote (argument)
  "Quote ARGUMENT for the shell of a remote host, keeping a leading ~/."
  (if (string-prefix-p "~/" argument)
      (concat "~/" (shell-quote-argument (substring argument 2) t))
    (shell-quote-argument argument t)))

(defun t3-agent--session-command (server action &rest args)
  "Return the command that runs `t3 auth session ACTION' with ARGS for SERVER."
  (let* ((host (t3-agent--ssh-host server))
         (dir (plist-get server :base-dir))
         (words (append (list "auth" "session" action)
                        (when dir (list "--base-dir" (if host dir (expand-file-name dir))))
                        args)))
    (if host
        ;; Nobody can answer a prompt here.
        (append (list t3-agent--ssh-program "-o" "BatchMode=yes" "-o" "ConnectTimeout=10" "--"
                      host "t3")
                (mapcar #'t3-agent--remote-quote words))
      (cons t3-agent-t3-program words))))

(defun t3-agent--issue-token (server scope)
  "Issue a token of SERVER for SCOPE and return a vow for its file.
Sessions that this machine issued before for the same purpose are
revoked first."
  (unless (or (t3-agent--loopback-p server) (t3-agent--ssh-host server))
    (user-error "Set `:ssh-host' or `:%s-token-file' of the server %s"
                scope (plist-get server :name)))
  (let ((label (format "t3-agent-%s-%s" scope (t3-agent--server-hash server)))
        (file (t3-agent--token-path server scope)))
    (vow-then
     (vow-then
      (vow-then
       (t3-agent--run (t3-agent--session-command server "list" "--json"))
       (lambda (output)
         (let (last)
           (dolist (session (t3-agent--parse-json output))
             (when-let* ((id (and (equal label (or (t3-agent--get session 'client 'label)
                                                   (alist-get 'label session)))
                                  (or (alist-get 'sessionId session) (alist-get 'id session))))
                         (command (t3-agent--session-command server "revoke" id)))
               (setq last (vow-then last (lambda (_) (t3-agent--run command))))))
           last)))
      (lambda (_)
        (t3-agent--run
         (t3-agent--session-command server "issue"
                                    "--ttl" (if (eq scope 'read) "30d" "12h")
                                    "--label" label
                                    "--scope" (format "orchestration:%s" scope)
                                    "--token-only"))))
     (lambda (output)
       (let ((token (string-trim output)))
         (when (or (string-empty-p token) (string-match-p "[[:space:]]" token))
           (error "The t3 command did not print a token"))
         (t3-agent--write-token file token))))))

(defvar t3-agent--token-vows (make-hash-table :test #'equal)
  "Vows of the tokens being issued, by file.")

(defun t3-agent--issue-token-once (server scope)
  "Issue a token of SERVER for SCOPE unless that is already happening.
Two issues at once would revoke each other's sessions."
  (let ((file (t3-agent--token-path server scope)))
    (or (gethash file t3-agent--token-vows)
        (puthash file
                 (vow-finally (vow-try #'t3-agent--issue-token server scope)
                              (lambda () (remhash file t3-agent--token-vows)))
                 t3-agent--token-vows))))

(defun t3-agent--token-managed-p (server scope)
  "Return non-nil when t3-agent issues the token of SERVER for SCOPE.
The t3wire command reads only a server that it finds itself, without a
URL, with a session of its own."
  (pcase scope
    ('operate (not (plist-get server :operate-token-file)))
    (_ (and (not (plist-get server :read-token-file))
            (plist-get server :server-url)
            (or (t3-agent--ssh-host server) (t3-agent--loopback-p server))
            t))))

(defun t3-agent--token (server scope)
  "Return a vow for the token file of SERVER for SCOPE, or for nil.
Nil leaves the token to t3wire."
  (let ((configured (plist-get server (if (eq scope 'operate) :operate-token-file
                                        :read-token-file))))
    (cond (configured (vow-resolved (expand-file-name configured)))
          ((t3-agent--token-managed-p server scope)
           (let ((file (t3-agent--token-path server scope)))
             (cond ((gethash file t3-agent--token-vows))
                   ((t3-agent--token-text file) (vow-resolved file))
                   (t (t3-agent--issue-token-once server scope)))))
          (t (vow-resolved nil)))))

(defun t3-agent--saved-operate-token (server)
  "Return the file of the operate token of SERVER, or nil when there is none.
This never issues a token."
  (let ((file (expand-file-name (or (plist-get server :operate-token-file)
                                    (t3-agent--token-path server 'operate)))))
    (and (t3-agent--token-text file) file)))

(defun t3-agent--renew-token (server scope rejected)
  "Replace the REJECTED token of SERVER for SCOPE and return a vow for its file.
When another request already replaced it, the new one is kept."
  (let* ((file (t3-agent--token-path server scope))
         (current (t3-agent--token-text file)))
    (if (and current (not (equal current rejected)))
        (vow-resolved file)
      (t3-agent--issue-token-once server scope))))


;;; Requests

(defun t3-agent--call (server scope words &optional input token-file)
  "Run t3wire with WORDS on SERVER and return a vow for its parsed output.
SCOPE is `read' or `operate'.  INPUT goes to standard input.  When the
server refuses a token that t3-agent issued, issue a new one and try
once more.  When TOKEN-FILE is non-nil, use the token in it and never
issue one."
  (vow-then
   (t3-agent--check-version)
   (lambda (_)
     (vow-then
      (or token-file (t3-agent--token server scope))
      (lambda (file)
        (let* ((used (t3-agent--file-text file))
               (request (lambda (file)
                          (vow-then
                           (t3-agent--run (append (list t3-agent-t3wire-program) words
                                                  (t3-agent--connection-args server file))
                                          input)
                           #'t3-agent--parse-json))))
          (vow-catch
           (funcall request file)
           (lambda (reason)
             (if (and (null token-file)
                      (equal (t3-agent--error-code reason) "unauthorized")
                      (t3-agent--token-managed-p server scope))
                 (vow-then (t3-agent--renew-token server scope used) request)
               (vow-rejected reason))))))))))

(defun t3-agent--dispatch (server type payload &optional command-id token-file)
  "Send the command TYPE with PAYLOAD to SERVER and return a vow.
PAYLOAD is an alist.  COMMAND-ID names the command, so that the server
runs a repeated one only once.  TOKEN-FILE is as in `t3-agent--call'."
  (t3-agent--call server 'operate
                  (list "orchestration" "dispatch-command" "--command-type" type
                        "--command-id" (or command-id (t3-agent--uuid))
                        "--payload" "file:///dev/stdin")
                  (t3-agent--encode-json payload) token-file))

(defun t3-agent--turn-item (server thread-id item-id)
  "Return a vow for the full item ITEM-ID of THREAD-ID on SERVER."
  (vow-then (t3-agent--call server 'read
                            (list "thread" "get-turn-item" "--thread-id" thread-id
                                  "--item-id" item-id))
            (lambda (output)
              (let ((result (alist-get 'Result output)))
                (or (if (t3-agent--has-key-p 'item result) (alist-get 'item result) result)
                    (error "Turn item is unavailable"))))))

(defun t3-agent--visit-time (reference-times)
  "Return the latest of now and the ISO 8601 strings REFERENCE-TIMES.
The clock of the server may be ahead of the one here."
  (let ((latest (t3-agent--now)))
    (dolist (time reference-times latest)
      (when (t3-agent--later-p time latest)
        (setq latest time)))))

(defun t3-agent--visit (server thread-id &optional reference-times opened auto)
  "Mark THREAD-ID on SERVER as read and return a vow.
The visit is not before any of the ISO 8601 strings REFERENCE-TIMES.
OPENED means that you opened the thread.  AUTO means that you did not
ask for the visit: skip it unless there is an operate token that works,
since reading must not issue one."
  (let ((token-file (and auto (t3-agent--saved-operate-token server)))
        (payload `((threadId . ,thread-id)
                   (visitedAt . ,(t3-agent--visit-time reference-times))
                   ,@(when opened '((opened . t))))))
    (cond ((not auto) (t3-agent--dispatch server "thread.visit" payload))
          ((null token-file) (vow-resolved nil))
          (t (vow-catch
              (t3-agent--dispatch server "thread.visit" payload nil token-file)
              (lambda (reason)
                ;; The next command that you give renews an expired token.
                (unless (and (equal (t3-agent--error-code reason) "unauthorized")
                             (t3-agent--token-managed-p server 'operate))
                  (vow-rejected reason))))))))


;;; Streams

(defun t3-agent--split-chunk (tail chunk)
  "Split the bytes of CHUNK, which follow TAIL, into lines.
TAIL is a list of byte strings, latest first, that hold an unfinished
line.  Return (LINES . TAIL), where LINES are the finished lines as
decoded text and TAIL is the new unfinished line."
  (if (not (string-search "\n" chunk))
      (cons nil (if (string-empty-p chunk) tail (cons chunk tail)))
    (let* ((parts (split-string (apply #'concat (nreverse (cons chunk (copy-sequence tail))))
                                "\n"))
           (rest (car (last parts))))
      (cons (mapcar (lambda (line) (decode-coding-string line 'utf-8)) (butlast parts))
            (unless (string-empty-p rest) (list rest))))))

(cl-defstruct (t3-agent--stream (:constructor t3-agent--stream-create) (:copier nil))
  "A running t3wire subscription."
  server words on-record on-exit process errors tail stopped renewed last-error)

(defun t3-agent--follow (server words on-record on-exit)
  "Subscribe with the t3wire WORDS on SERVER and return the stream.
Call ON-RECORD with each output line as an alist.  Call ON-EXIT with a
message when the stream ends without `t3-agent--stream-stop'."
  (let ((stream (t3-agent--stream-create :server server :words words
                                         :on-record on-record :on-exit on-exit)))
    (t3-agent--stream-start stream (vow-then (t3-agent--check-version)
                                             (lambda (_) (t3-agent--token server 'read))))
    stream))

(defun t3-agent--stream-start (stream token)
  "Start the process of STREAM once the vow TOKEN has a token file."
  (vow-catch
   (vow-then token
             (lambda (file)
               (unless (t3-agent--stream-stopped stream)
                 (t3-agent--stream-spawn stream file))
               nil))
   (lambda (reason)
     (t3-agent--stream-finish stream (t3-agent--error-message reason)))))

(defun t3-agent--stream-spawn (stream token-file)
  "Run the t3wire process of STREAM with TOKEN-FILE."
  (let* ((default-directory (t3-agent--local-directory))
         (process-environment (t3-agent--environment))
         (server (t3-agent--stream-server stream))
         (used (t3-agent--file-text token-file))
         (errors (make-pipe-process
                  :name "t3-agent stderr" :noquery t :coding 'utf-8-unix
                  :buffer (generate-new-buffer " *t3-agent stderr*" t)
                  :sentinel #'ignore
                  :filter (lambda (_ text) (t3-agent--stream-stderr stream text)))))
    (setf (t3-agent--stream-errors stream) errors
          (t3-agent--stream-tail stream) nil
          (t3-agent--stream-last-error stream) nil)
    (condition-case err
        (setf (t3-agent--stream-process stream)
              (make-process
               :name "t3-agent stream"
               :command (append (list t3-agent-t3wire-program) (t3-agent--stream-words stream)
                                (t3-agent--connection-args server token-file))
               :buffer nil
               :stderr errors
               :coding 'no-conversion
               :connection-type 'pipe
               :noquery t
               :filter (lambda (_ chunk) (t3-agent--stream-read stream chunk))
               :sentinel
               (lambda (process event)
                 (unless (or (process-live-p process) (t3-agent--stream-stopped stream))
                   (t3-agent--stream-read stream "\n")
                   ;; The reason of a usage error is still on its way through the pipe.
                   (run-at-time 0.05 nil #'t3-agent--stream-exited stream used
                                (string-trim event))))))
      (error
       (t3-agent--stream-close-errors stream)
       (signal (car err) (cdr err))))))

(defun t3-agent--stream-read (stream chunk)
  "Pass the lines that CHUNK finishes to the callback of STREAM."
  (unless (t3-agent--stream-stopped stream)
    (let ((split (t3-agent--split-chunk (t3-agent--stream-tail stream) chunk)))
      (setf (t3-agent--stream-tail stream) (cdr split))
      (dolist (line (car split))
        (unless (or (string-blank-p line) (t3-agent--stream-stopped stream))
          (t3-agent--stream-line stream line))))))

(defun t3-agent--stream-line (stream line)
  "Parse LINE and pass it to the callback of STREAM."
  (condition-case err
      (let ((record (t3-agent--parse-json line)))
        (if (equal (alist-get 'Type record) "error")
            (setf (t3-agent--stream-last-error stream) record)
          (funcall (t3-agent--stream-on-record stream) record)))
    (json-error (message "T3 Code: ignored a malformed line from t3wire"))
    (error (message "T3 Code: %s" (error-message-string err)))))

(defun t3-agent--stream-stderr (stream text)
  "Read the standard error TEXT of STREAM.
A line about a new attempt becomes a record of the type \"retrying\".
An error replaces a warning that came before it."
  (when-let* ((message (and (not (t3-agent--stream-stopped stream))
                            (t3-agent--stderr-message text))))
    (if (string-match-p "trying again in" message)
        (funcall (t3-agent--stream-on-record stream) `((Type . "retrying") (Message . ,message)))
      (let ((last (t3-agent--stream-last-error stream)))
        (when (or (null last)
                  (and (null (alist-get 'Type last))
                       (t3-agent--warning-p (alist-get 'Message last))
                       (not (t3-agent--warning-p message))))
          (setf (t3-agent--stream-last-error stream) `((Message . ,message))))))))

(defun t3-agent--stream-exited (stream used event)
  "Handle the end of the process of STREAM with the EVENT text.
When the server refused the token USED, renew it and start again once."
  (let ((record (t3-agent--stream-last-error stream))
        (server (t3-agent--stream-server stream)))
    (t3-agent--stream-close-errors stream)
    (cond ((t3-agent--stream-stopped stream))
          ((and (equal (alist-get 'Code record) "unauthorized")
                (t3-agent--token-managed-p server 'read)
                (not (t3-agent--stream-renewed stream)))
           (setf (t3-agent--stream-renewed stream) t)
           (t3-agent--stream-start stream (vow-try #'t3-agent--renew-token server 'read used)))
          (t (t3-agent--stream-finish stream (or (alist-get 'Message record) event))))))

(defun t3-agent--stream-close-errors (stream)
  "Close the standard error pipe of STREAM and kill its buffer."
  (when-let* ((errors (t3-agent--stream-errors stream)))
    (let ((buffer (process-buffer errors)))
      (delete-process errors)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (setf (t3-agent--stream-errors stream) nil)))

(defun t3-agent--stream-finish (stream message)
  "End STREAM and pass MESSAGE to its exit callback."
  (unless (t3-agent--stream-stopped stream)
    (setf (t3-agent--stream-stopped stream) t)
    (funcall (t3-agent--stream-on-exit stream) (t3-agent--one-line message 300))))

(defun t3-agent--stream-stop (stream)
  "Stop STREAM without calling its exit callback."
  (when stream
    (setf (t3-agent--stream-stopped stream) t)
    (when-let* ((process (t3-agent--stream-process stream)))
      (when (process-live-p process)
        (delete-process process)))
    (t3-agent--stream-close-errors stream)))

(defvar t3-agent--version-warnings nil
  "Names of the servers whose version was already mentioned.")

(defun t3-agent--check-server-version (server record)
  "Mention once when the \"connected\" RECORD of SERVER has another version."
  (let ((version (alist-get 'ServerVersion record))
        (name (plist-get server :name)))
    (when (and version (not (equal version t3-agent--server-version))
               (not (member name t3-agent--version-warnings)))
      (push name t3-agent--version-warnings)
      (message "T3 Code %s on %s; t3-agent was checked with %s"
               version name t3-agent--server-version))))


;;; Server configuration

(defvar t3-agent--configs (make-hash-table :test #'equal)
  "Server configurations, by server name.")

(defun t3-agent--config (server &optional refresh)
  "Return a vow for the configuration of SERVER.
Read it from the server at first, and again when REFRESH is non-nil."
  (let ((name (plist-get server :name)))
    (if-let* ((config (and (not refresh) (gethash name t3-agent--configs))))
        (vow-resolved config)
      (vow-then (t3-agent--call server 'read (list "server" "get-config"))
                (lambda (output)
                  (puthash name (or (alist-get 'Result output) output) t3-agent--configs))))))

(defun t3-agent--config-peek (server)
  "Return the configuration of SERVER if it is known, or nil."
  (gethash (plist-get server :name) t3-agent--configs))

(defun t3-agent--provider-id (provider)
  "Return the instance id of PROVIDER."
  (or (alist-get 'instanceId provider) (alist-get 'id provider)))

(defun t3-agent--providers (config)
  "Return the providers of CONFIG that can run a thread now."
  (let* ((value (alist-get 'providers config))
         (providers (if (t3-agent--has-key-p 'providers value) (alist-get 'providers value) value)))
    (seq-filter (lambda (provider)
                  (and (t3-agent--provider-id provider)
                       (alist-get 'enabled provider)
                       (member (alist-get 'status provider) '("ready" "warning"))))
                providers)))

(defun t3-agent--model-slug (model)
  "Return the slug of MODEL."
  (or (alist-get 'slug model) (alist-get 'id model)))

(defun t3-agent--model-choices (config)
  "Return the models of CONFIG as (LABEL SELECTION NAME) lists.
LABEL is \"INSTANCE: MODEL\" and SELECTION is an alist for the server."
  (seq-mapcat
   (lambda (provider)
     (let ((id (t3-agent--provider-id provider)))
       (mapcar (lambda (model)
                 (let ((slug (t3-agent--model-slug model)))
                   (list (format "%s: %s" id slug)
                         `((instanceId . ,id) (model . ,slug))
                         (or (alist-get 'name model) (alist-get 'label model)))))
               (alist-get 'models provider))))
   (t3-agent--providers config)))

(defun t3-agent--default-selection (config)
  "Return the default model selection of CONFIG, or nil."
  (when-let* ((provider (seq-find (lambda (provider) (alist-get 'models provider))
                                  (t3-agent--providers config)))
              (models (alist-get 'models provider)))
    `((instanceId . ,(t3-agent--provider-id provider))
      (model . ,(t3-agent--model-slug
                 (or (seq-find (lambda (model) (alist-get 'isDefault model)) models)
                     (car models)))))))

(defun t3-agent--option-descriptors (config selection)
  "Return the option descriptors in CONFIG for the model SELECTION."
  (when-let* ((provider (seq-find (lambda (provider)
                                    (equal (t3-agent--provider-id provider)
                                           (alist-get 'instanceId selection)))
                                  (t3-agent--providers config))))
    (or (t3-agent--get (seq-find (lambda (model)
                                   (equal (t3-agent--model-slug model) (alist-get 'model selection)))
                                 (alist-get 'models provider))
                       'capabilities 'optionDescriptors)
        (alist-get 'optionDescriptors provider))))

(defun t3-agent--selection-options (selection)
  "Return the options of the model SELECTION as a list of (ID . VALUE)."
  (mapcar (lambda (option)
            (if (consp (cdr option))
                (cons (alist-get 'id option) (alist-get 'value option))
              ;; Older selections hold an object instead of a list.
              (cons (symbol-name (car option)) (cdr option))))
          (append (alist-get 'options selection) nil)))

(defun t3-agent--wire-selection (selection)
  "Return the model SELECTION in the form that the server reads."
  (when selection
    (let ((options (t3-agent--selection-options selection)))
      `((instanceId . ,(alist-get 'instanceId selection))
        (model . ,(alist-get 'model selection))
        ,@(when options
            `((options . ,(vconcat (mapcar (lambda (option)
                                             `((id . ,(car option))
                                               (value . ,(or (cdr option) :false))))
                                           options)))))))))

(defun t3-agent--selection-label (selection)
  "Return the model SELECTION as short text."
  (string-join (cons (or (alist-get 'model selection) "default")
                     (mapcar (lambda (option)
                               (pcase (cdr option)
                                 ((or 'nil :false) (format "no %s" (car option)))
                                 ('t (car option))
                                 (value (format "%s" value))))
                             (t3-agent--selection-options selection)))
               " "))


;;; Files

(defun t3-agent--home-relative (server path)
  "Return PATH on SERVER as a file name in the home directory, or nil."
  (let ((home (alist-get 'homeDirectory (t3-agent--config-peek server))))
    (cond ((null path) nil)
          ((string-prefix-p "~/" path) (substring path 2))
          ((and home (string-prefix-p (file-name-as-directory home) path))
           (substring path (length (file-name-as-directory home))))
          ((and (null home) (string-match "\\`/\\(?:home\\|Users\\)/[^/]+/" path))
           (substring path (match-end 0))))))

(defun t3-agent--check-server-path (path &optional name)
  "Signal an error when the server's PATH could open a connection.
Emacs would connect to the host in a name such as /ssh:host:/file, also
when the name takes that form only once it is expanded.  Return PATH.
NAME is the name for the error, instead of PATH."
  (when path
    (let ((expanded (let ((file-name-handler-alist nil))
                      (expand-file-name path "/"))))
      (when (or (file-remote-p path)
                (file-remote-p (replace-regexp-in-string "\\`/+" "/" expanded)))
        (user-error "Refusing remote file syntax in server path: %s" (or name path)))))
  path)

(defun t3-agent--local-path (server path)
  "Return the local file name that corresponds to PATH on SERVER.
The file may not exist.  Signal an error when PATH has remote syntax."
  (t3-agent--check-server-path path)
  (let ((local (let ((file-name-handler-alist nil))
                 (if (t3-agent--loopback-p server)
                     (expand-file-name path)
                   (if-let* ((relative (t3-agent--home-relative server path)))
                       (expand-file-name relative "~/")
                     path)))))
    (t3-agent--check-server-path local path)))

(defun t3-agent--resolve-path (server path &optional directory)
  "Return a file name that opens PATH, which is on SERVER.
A relative PATH is in DIRECTORY on SERVER.  Prefer the local file that
corresponds to a remote one, and use TRAMP when there is none.  Only the
`:ssh-host' of SERVER can name the host; signal an error when PATH or
DIRECTORY does."
  (when (or (file-remote-p path) (and directory (file-remote-p directory)))
    (user-error "Refusing remote file syntax in server path: %s"
                (if (file-remote-p path) path directory)))
  (let* ((full (if (or (file-name-absolute-p path) (null directory)) path
                 (concat (file-name-as-directory directory) path)))
         (local (t3-agent--local-path server full))
         (host (t3-agent--ssh-host server)))
    (if (or (file-exists-p local) (null host) (t3-agent--loopback-p server))
        local
      (format "/ssh:%s:%s" host full))))

(defun t3-agent--server-path (server file)
  "Return the name that the local FILE has on SERVER."
  (let ((remote (file-remote-p file))
        (home (alist-get 'homeDirectory (t3-agent--config-peek server)))
        (local-home (file-name-as-directory (expand-file-name "~/"))))
    (cond (remote (file-remote-p file 'localname))
          ((and home (not (t3-agent--loopback-p server)) (string-prefix-p local-home file))
           (concat (file-name-as-directory home) (substring file (length local-home))))
          (t file))))

(defun t3-agent--project-directory (project)
  "Return the directory of PROJECT on its server."
  (or (alist-get 'workspaceRoot project) (alist-get 'cwd project)))

(defun t3-agent--project-matches-p (server project root)
  "Return non-nil when PROJECT on SERVER is the local project ROOT."
  (when-let* ((directory (t3-agent--project-directory project))
              (local (ignore-error user-error (t3-agent--local-path server directory))))
    (let ((clean (lambda (name) (directory-file-name (file-truename name)))))
      (equal (funcall clean local) (funcall clean root)))))

(defun t3-agent--project-named-p (project root)
  "Return non-nil when PROJECT has the repository name of the local ROOT."
  (let ((name (file-name-nondirectory (directory-file-name root))))
    (or (equal name (t3-agent--get project 'repositoryIdentity 'name))
        (when-let* ((directory (t3-agent--project-directory project)))
          (equal name (file-name-nondirectory (directory-file-name directory)))))))


;;; Projects and threads

(cl-defstruct (t3-agent--tables (:constructor t3-agent--tables-create) (:copier nil))
  "The projects and threads of one server, by id."
  (projects (make-hash-table :test #'equal))
  (threads (make-hash-table :test #'equal))
  (archived (make-hash-table :test #'equal))
  (older 0))

(cl-defstruct (t3-agent--shell (:constructor t3-agent--shell-create) (:copier nil))
  "The live project and thread lists of one server.
STATE is `connecting', `live', `retrying' or `failed'."
  server stream (state 'connecting) error sequence
  (tables (t3-agent--tables-create)) staging subscribers)

(defvar t3-agent--shells (make-hash-table :test #'equal)
  "Lists of the followed servers, by server name.")

(defvar-local t3-agent--shell-function nil
  "Function that the current buffer calls after a followed list changed.")

(defun t3-agent--shell-notify (shell)
  "Tell the buffers that follow SHELL that it changed."
  (dolist (buffer (t3-agent--shell-subscribers shell))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when t3-agent--shell-function
          (funcall t3-agent--shell-function))))))

(defun t3-agent--shell-apply (shell record)
  "Apply the stream RECORD to SHELL and return non-nil when it changed.
A snapshot collects in a staging area, so the lists stay complete
until the new ones are."
  (let ((sequence (alist-get 'Sequence record))
        (value (alist-get 'Value record))
        (staging (t3-agent--shell-staging shell)))
    (when (and sequence (member (alist-get 'Type record) '("synchronized" "changed")))
      (setf (t3-agent--shell-sequence shell) sequence))
    (pcase (alist-get 'Type record)
      ("connected"
       (t3-agent--check-server-version (t3-agent--shell-server shell) record)
       (setf (t3-agent--shell-error shell) nil)
       t)
      ("retrying"
       (setf (t3-agent--shell-state shell) 'retrying
             (t3-agent--shell-error shell) (alist-get 'Message record))
       t)
      ("reset"
       (setf (t3-agent--shell-staging shell) (t3-agent--tables-create))
       nil)
      ("entity"
       (when staging
         (pcase (alist-get 'Collection record)
           ("projects" (puthash (alist-get 'id value) value (t3-agent--tables-projects staging)))
           ("threads" (puthash (alist-get 'id value) value (t3-agent--tables-threads staging)))
           ("archivedThreads"
            (puthash (alist-get 'id value) value (t3-agent--tables-archived staging)))
           ("olderSettled"
            (setf (t3-agent--tables-older staging)
                  (apply #'+ (mapcar (lambda (entry) (or (alist-get 'count entry) 0))
                                     (alist-get 'counts value)))))))
       nil)
      ("enrichment"
       (let ((projects (t3-agent--tables-projects (or staging (t3-agent--shell-tables shell)))))
         (dolist (project (t3-agent--get record 'Item 'snapshot 'projects))
           (puthash (alist-get 'id project) project projects)))
       (null staging))
      ("synchronized"
       (when staging
         (setf (t3-agent--shell-tables shell) staging
               (t3-agent--shell-staging shell) nil))
       (setf (t3-agent--shell-state shell) 'live
             (t3-agent--shell-error shell) nil)
       t)
      ("changed"
       (t3-agent--tables-change (or staging (t3-agent--shell-tables shell))
                                (alist-get 'Kind record) (alist-get 'Item record))
       (null staging)))))

(defun t3-agent--tables-change (tables kind item)
  "Apply the change ITEM of KIND to TABLES."
  (let ((active (t3-agent--tables-threads tables))
        (archived (t3-agent--tables-archived tables))
        (location (alist-get 'location item)))
    (pcase kind
      ("thread.updated"
       (when-let* ((thread (alist-get 'thread item))
                   (id (alist-get 'id thread)))
         (remhash id active)
         (remhash id archived)
         (unless (alist-get 'deletedAt thread)
           (puthash id thread (if (or (alist-get 'archivedAt thread) (equal location "archive"))
                                  archived
                                active)))))
      ("thread.removed"
       (unless (equal location "archive") (remhash (alist-get 'threadId item) active))
       (unless (equal location "active") (remhash (alist-get 'threadId item) archived)))
      ("project.updated"
       (when-let* ((project (alist-get 'project item)))
         (puthash (alist-get 'id project) project (t3-agent--tables-projects tables))))
      ("project.removed"
       (remhash (alist-get 'projectId item) (t3-agent--tables-projects tables))))))

(defun t3-agent--shell-connect (shell)
  "Start the stream of SHELL, after the last change it has seen if any."
  (t3-agent--stream-stop (t3-agent--shell-stream shell))
  (when (t3-agent--shell-staging shell)
    ;; Changes after an unfinished snapshot make no sense without it.
    (setf (t3-agent--shell-sequence shell) nil))
  (let ((sequence (t3-agent--shell-sequence shell))
        (server (t3-agent--shell-server shell)))
    (setf (t3-agent--shell-state shell) 'connecting
          (t3-agent--shell-error shell) nil
          (t3-agent--shell-staging shell) nil
          (t3-agent--shell-stream shell)
          (t3-agent--follow
           server
           (append (list "shell" "follow-updates")
                   (when sequence (list "--after-sequence" (number-to-string sequence))))
           (lambda (record)
             (when (t3-agent--shell-apply shell record)
               (t3-agent--shell-notify shell)))
           (lambda (message)
             (setf (t3-agent--shell-state shell) 'failed
                   (t3-agent--shell-error shell) message)
             (t3-agent--shell-notify shell))))
    ;; Remote paths need the home directory of the server.
    (unless (or (t3-agent--loopback-p server) (t3-agent--config-peek server))
      (vow-catch (vow-then (t3-agent--config server)
                           (lambda (_) (t3-agent--shell-notify shell)))
                 #'ignore))))

(defun t3-agent--shell-follow (name)
  "Follow the lists of the server NAME for the current buffer.
The stream stops when no live buffer follows it."
  (let ((shell (gethash name t3-agent--shells))
        (server (t3-agent--server name))
        (subscribers nil))
    (when (and shell (not (equal (t3-agent--shell-server shell) server)))
      ;; The options of this server changed.
      (t3-agent--stream-stop (t3-agent--shell-stream shell))
      (remhash name t3-agent--configs)
      (setq subscribers (seq-filter #'buffer-live-p (t3-agent--shell-subscribers shell))
            shell nil))
    (unless shell
      (setq shell (puthash name (t3-agent--shell-create :server server :subscribers subscribers)
                           t3-agent--shells))
      (t3-agent--shell-connect shell))
    (cl-pushnew (current-buffer) (t3-agent--shell-subscribers shell))
    (add-hook 'kill-buffer-hook #'t3-agent--shell-unfollow nil t)
    shell))

(defun t3-agent--shell-unfollow ()
  "Stop following lists for the current buffer."
  (let ((buffer (current-buffer)) finished)
    (maphash (lambda (name shell)
               (setf (t3-agent--shell-subscribers shell)
                     (seq-filter (lambda (other) (and (buffer-live-p other) (not (eq other buffer))))
                                 (t3-agent--shell-subscribers shell)))
               (unless (t3-agent--shell-subscribers shell)
                 (push name finished)))
             t3-agent--shells)
    (dolist (name finished)
      (t3-agent--stream-stop (t3-agent--shell-stream (gethash name t3-agent--shells)))
      (remhash name t3-agent--shells))))

(defun t3-agent--shell-project (name project-id)
  "Return the project PROJECT-ID of the server NAME, or nil."
  (when-let* ((shell (gethash name t3-agent--shells)))
    (gethash project-id (t3-agent--tables-projects (t3-agent--shell-tables shell)))))

(defun t3-agent--shell-projects (name)
  "Return the projects of the server NAME that are not archived, by title."
  (when-let* ((shell (gethash name t3-agent--shells)))
    (sort (seq-remove (lambda (project) (alist-get 'archivedAt project))
                      (hash-table-values (t3-agent--tables-projects (t3-agent--shell-tables shell))))
          :key (lambda (project) (downcase (or (alist-get 'title project) ""))))))

(defun t3-agent--shell-thread (name thread-id)
  "Return the thread THREAD-ID of the server NAME, or nil."
  (when-let* ((shell (gethash name t3-agent--shells))
              (tables (t3-agent--shell-tables shell)))
    (or (gethash thread-id (t3-agent--tables-threads tables))
        (gethash thread-id (t3-agent--tables-archived tables)))))


;;; Thread status

(defconst t3-agent--active-run-statuses '("preparing" "starting" "running" "waiting")
  "Statuses of a run that owns its thread.")

(defun t3-agent--thread-tasks (thread)
  "Return the background work that THREAD waits for or left running."
  (alist-get 'pendingBackgroundTasks thread))

(defun t3-agent--holding-task-p (task)
  "Return non-nil when a thread is not finished before the background TASK."
  (or (alist-get 'awaited task)
      (not (member (alist-get 'kind task) '("command" "monitor")))))

(defun t3-agent--thread-latest-run (thread)
  "Return the latest run of the list row THREAD as an alist, or nil.
The server sends its fields in the row itself."
  (cond ((t3-agent--has-key-p 'latestRun thread) (alist-get 'latestRun thread))
        ((alist-get 'latestRunId thread)
         (let ((status (alist-get 'status thread)))
           `((id . ,(alist-get 'latestRunId thread))
             (status . ,(if (equal status "idle") "completed" status))
             (requestedAt . ,(alist-get 'latestRunRequestedAt thread))
             (startedAt . ,(alist-get 'latestRunStartedAt thread))
             (completedAt . ,(if (t3-agent--has-key-p 'latestRunCompletedAt thread)
                                 (alist-get 'latestRunCompletedAt thread)
                               (unless (member status (cons "queued" t3-agent--active-run-statuses))
                                 (alist-get 'updatedAt thread)))))))))

(defun t3-agent--thread-times (thread)
  "Return the times in the list row THREAD that a visit must not precede."
  (list (alist-get 'completedAt (t3-agent--thread-latest-run thread))
        (alist-get 'updatedAt thread)))

(defun t3-agent--thread-runtime (thread)
  "Return the runtime status and error class of the list row THREAD.
The value is an alist, or nil for a thread that never ran."
  (if (t3-agent--has-key-p 'runtime thread)
      (alist-get 'runtime thread)
    (let ((parked (and (seq-some #'t3-agent--holding-task-p (t3-agent--thread-tasks thread))
                       (not (equal (alist-get 'status thread) "failed"))))
          (activity (alist-get 'activityRunStatus thread)))
      (when (or parked activity (alist-get 'latestRunId thread))
        `((status . ,(cond (parked "idle") (activity) (t (alist-get 'status thread))))
          (lastErrorClass . ,(alist-get 'lastErrorClass thread)))))))

(defun t3-agent--later-p (time visited)
  "Return non-nil when the ISO 8601 TIME is after VISITED."
  (let ((time (t3-agent--time time))
        (visited (t3-agent--time visited)))
    (and time (or (null visited) (> time visited)))))

(defun t3-agent--unseen-completion-p (thread)
  "Return non-nil when THREAD finished after you last visited it."
  (let ((run (t3-agent--thread-latest-run thread)))
    (and (alist-get 'completedAt run)
         (not (member (alist-get 'status run) '("interrupted" "cancelled")))
         (not (alist-get 'latestRunQuiet thread))
         (not (t3-agent--get thread 'source 'latestRunQuiet))
         (alist-get 'lastVisitedAt thread)
         (t3-agent--later-p (alist-get 'completedAt run) (alist-get 'lastVisitedAt thread)))))

(defun t3-agent--unseen-failure-p (thread)
  "Return non-nil when the latest run of THREAD failed after your last visit."
  (let ((run (t3-agent--thread-latest-run thread)))
    (and (equal (alist-get 'status run) "failed")
         (or (null (alist-get 'lastVisitedAt thread))
             (let ((failed (or (alist-get 'completedAt run) (alist-get 'startedAt run)
                               (alist-get 'requestedAt run))))
               (or (null (t3-agent--time failed))
                   (t3-agent--later-p failed (alist-get 'lastVisitedAt thread))))))))

(defun t3-agent--thread-status (thread &optional subagent-request)
  "Return the status of the list row THREAD as a symbol.
The value is `approval', `input', `action', `request', `working',
`waiting', `failed', `limited', `done' or `ready', in the order that
T3 Code gives them.  SUBAGENT-REQUEST is \"approval\" or \"user_input\"
when a subagent of THREAD asks for it."
  (let* ((kind (t3-agent--get thread 'pendingRuntimeRequest 'kind))
         (subagent (or subagent-request (alist-get 'pendingSubagentRequest thread)))
         (action (seq-some (lambda (task) (alist-get 'needsUserAction task))
                           (t3-agent--thread-tasks thread)))
         (runtime (t3-agent--thread-runtime thread))
         (status (alist-get 'status runtime))
         (run (t3-agent--thread-latest-run thread)))
    (cond
     ((or (alist-get 'hasPendingApprovals thread)
          (and kind (not (member kind '("user_input" "auth_refresh"))))
          (equal subagent "approval"))
      'approval)
     ((or (alist-get 'hasPendingUserInput thread) (equal kind "user_input") action
          (equal subagent "user_input"))
      (if (and action (not (equal kind "user_input")) (not (equal subagent "user_input")))
          'action
        'input))
     ((> (or (alist-get 'pendingGuestMessageCount thread) 0) 0) 'request)
     ((and (equal status "running") (alist-get 'blockedOnThreadWait thread)) 'waiting)
     ((member status (cons "queued" t3-agent--active-run-statuses)) 'working)
     ((equal status "idle") 'waiting)
     ((alist-get 'remoteWorking thread) 'working)
     ((and (equal status "failed") (equal (alist-get 'lastErrorClass runtime) "usage_limit"))
      'limited)
     ((and (equal status "failed")
           (or (not (equal (alist-get 'status run) "failed"))
               (t3-agent--unseen-failure-p thread)))
      'failed)
     ((equal status "failed") 'ready)
     ((t3-agent--unseen-completion-p thread) 'done)
     (t 'ready))))

(declare-function project-root "project")

(defun t3-agent--project-root ()
  "Return the root of the current project, or nil."
  (when-let* ((project (project-current)))
    (expand-file-name (project-root project))))

(provide 't3-agent-core)

;;; t3-agent-core.el ends here
