;;; t3-agent-tests.el --- Test definitions for t3-agent  -*- lexical-binding: t; -*-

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

;; Test definitions for `t3-agent'.  Nothing here reaches a T3 Code
;; server: test/fake-t3wire and test/fake-t3 serve the lines and records
;; of test/fixtures/v0.1.17, which have the shapes that T3 Code 0.1.17
;; sends, and record how they were called.


;;; Code:

(require 'cl-lib)
(require 'cort)
(require 't3-agent)

(set-time-zone-rule t)
(setq text-quoting-style 'grave)

(defconst t3-agent-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this file.")

(defconst t3-agent-tests--fixtures
  (expand-file-name "fixtures/v0.1.17/" t3-agent-tests--directory)
  "Directory of the fixtures.")

(defconst t3-agent-tests--remote
  '(:name "desk" :server-url "https://desk.example.test:8443" :ssh-host "desk")
  "A server on another machine.")


;;; Running against the stand-ins

(defun t3-agent-tests--reset ()
  "Close every t3-agent buffer and stream and forget all state."
  (dolist (buffer (buffer-list))
    ;; Killing one buffer can end processes whose buffers go with them.
    (when (string-match-p "\\`\\*t3" (or (buffer-name buffer) ""))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)))
  (maphash (lambda (_ shell) (t3-agent--stream-stop (t3-agent--shell-stream shell)))
           t3-agent--shells)
  (clrhash t3-agent--shells)
  (clrhash t3-agent--configs)
  (clrhash t3-agent--token-vows)
  (setq t3-agent--version-check nil
        t3-agent--version-warnings nil))

(defun t3-agent-tests--delete (dir)
  "Delete DIR, in which a stand-in that was just stopped may still write."
  (let ((tries 0))
    (while (and (file-directory-p dir) (< tries 50))
      (condition-case nil
          (delete-directory dir t)
        (file-error (cl-incf tries)
                    (sleep-for 0.02))))))

(defmacro t3-agent-tests--with-fake (dir &rest body)
  "Run BODY with the stand-ins, whose files are in a new directory DIR."
  (declare (indent 1))
  `(let* ((,dir (file-name-as-directory (make-temp-file "t3-agent-test" t)))
          (default-directory ,dir)
          (process-environment (append (list (concat "T3_AGENT_FAKE_DIR=" ,dir)
                                             (concat "XDG_STATE_HOME=" ,dir "state"))
                                       process-environment))
          (t3-agent-t3wire-program (expand-file-name "fake-t3wire" t3-agent-tests--directory))
          (t3-agent-t3-program (expand-file-name "fake-t3" t3-agent-tests--directory))
          (t3-agent--ssh-program (expand-file-name "fake-t3" t3-agent-tests--directory))
          (t3-agent-servers '((:name "local")))
          (t3-agent-auto-visit nil)
          (inhibit-message t))
     (dolist (file (directory-files t3-agent-tests--fixtures t "json\\'"))
       (copy-file file ,dir))
     (t3-agent-tests--reset)
     (unwind-protect
         (save-window-excursion ,@body)
       (t3-agent-tests--reset)
       (t3-agent-tests--delete ,dir))))

(defun t3-agent-tests--wait (function)
  "Wait until FUNCTION returns non-nil and return its value."
  (let ((deadline (+ (float-time) 10)) value)
    (while (not (or (setq value (funcall function)) (> (float-time) deadline)))
      (accept-process-output nil 0.01))
    (or value (error "Timed out"))))

(defun t3-agent-tests--file (dir name)
  "Return the contents of the file NAME in DIR, or an empty string."
  (or (t3-agent--file-text (expand-file-name name dir)) ""))

(defun t3-agent-tests--lines (dir name)
  "Return the lines of the file NAME in DIR, without an unfinished last one."
  (let ((file (expand-file-name name dir)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (seq-remove #'string-empty-p (butlast (split-string (buffer-string) "\n")))))))

(defun t3-agent-tests--write (dir name &rest records)
  "Write RECORDS as JSON lines to the file NAME in DIR."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (mapconcat (lambda (record) (concat (t3-agent--encode-json record) "\n"))
                             records "")
                  nil (expand-file-name name dir) nil 'silent)))

(defun t3-agent-tests--append (dir name &rest records)
  "Append RECORDS as JSON lines to the file NAME in DIR."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (mapconcat (lambda (record) (concat (t3-agent--encode-json record) "\n"))
                             records "")
                  nil (expand-file-name name dir) t 'silent)))

(defun t3-agent-tests--stdin (dir name)
  "Return the parsed payloads that the command NAME read in DIR."
  (mapcar #'t3-agent--parse-json (t3-agent-tests--lines dir (concat "stdin-" name))))

(defun t3-agent-tests--fixture (name)
  "Return the parsed lines of the fixture NAME."
  (mapcar #'t3-agent--parse-json (t3-agent-tests--lines t3-agent-tests--fixtures name)))

(defun t3-agent-tests--rejection (vow)
  "Wait for VOW and return the reason of its rejection."
  (condition-case err
      (progn (vow-wait vow 10) 'fulfilled)
    (error err)))

(defmacro t3-agent-tests--answering (answers &rest body)
  "Run BODY while minibuffer prompts return ANSWERS one after the other."
  (declare (indent 1))
  (let ((rest (make-symbol "rest")))
    `(let ((,rest ,answers))
       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop ,rest)))
                 ((symbol-function 'completing-read-multiple) (lambda (&rest _) (pop ,rest)))
                 ((symbol-function 'read-string) (lambda (&rest _) (pop ,rest))))
         ,@body))))


;;; Core

(cort-deftest t3-agent/feature
  '((:eq (featurep 't3-agent) t)
    (:equal (seq-filter #'commandp '(t3-agent t3-agent-project-threads t3-agent-new-thread
                                              t3-agent-insert-context t3-agent-send-region))
            '(t3-agent t3-agent-project-threads t3-agent-new-thread
                       t3-agent-insert-context t3-agent-send-region))))

(defun t3-agent-tests--split (size)
  "Split two lines of multibyte text into chunks of SIZE bytes and join them."
  (let* ((bytes (encode-coding-string "{\"a\":\"日本語 é\"}\n{\"b\":\"🚀\"}\npartial" 'utf-8))
         (tail nil) (lines nil) (position 0))
    (while (< position (length bytes))
      (let ((split (t3-agent--split-chunk
                    tail (substring bytes position (min (length bytes) (+ position size))))))
        (setq lines (append lines (car split))
              tail (cdr split)
              position (+ position size))))
    (list lines (apply #'concat (reverse tail)))))

(cort-deftest t3-agent/split-chunk
  '((:equal (mapcar #'t3-agent-tests--split '(1 2 3 5 7 1000))
            (make-list 6 '(("{\"a\":\"日本語 é\"}" "{\"b\":\"🚀\"}") "partial")))
    (:equal (t3-agent--split-chunk nil "a\n\nb\n") '(("a" "" "b")))
    (:equal (t3-agent--split-chunk '("b" "a") "") '(nil "b" "a"))))

(cort-deftest t3-agent/encode-json
  '((:equal (t3-agent--encode-json '((attachments . []) (Name . "日本") (no . :false)))
            "{\"attachments\":[],\"Name\":\"日本\",\"no\":false}")
    (:eq (multibyte-string-p (t3-agent--encode-json '((a . "日本")))) t)))

(cort-deftest t3-agent/uuid
  '((:string-match-p
     "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}\\'"
     (t3-agent--uuid))
    (:eq (equal (t3-agent--uuid) (t3-agent--uuid)) nil)))

(cort-deftest t3-agent/times
  '((:string-match-p "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]T[0-9:]\\{8\\}\\.[0-9]\\{3\\}Z\\'"
                     (t3-agent--now))
    ;; Now has the precision of the times that the server sends.
    (:equal (cl-letf* ((format (symbol-function 'format-time-string))
                       ((symbol-function 'format-time-string)
                        (lambda (string &optional _ zone) (funcall format string 1.25 zone))))
              (t3-agent--now))
            "1970-01-01T00:00:01.250Z")
    ;; A visit is not before what you have seen, whatever the clock here says.
    (:equal (cl-letf (((symbol-function 't3-agent--now) (lambda () "2026-12-28T10:00:00.400Z")))
              (mapcar #'t3-agent--visit-time
                      '(nil (nil "" "soon")
                            ("2026-12-28T10:00:00.399Z" "2026-12-28T09:59:59Z")
                            ("2026-12-28T10:00:00.500Z" nil "2026-12-28T10:00:01Z"))))
            '("2026-12-28T10:00:00.400Z" "2026-12-28T10:00:00.400Z"
              "2026-12-28T10:00:00.400Z" "2026-12-28T10:00:01Z"))
    (:equal (mapcar (lambda (now) (t3-agent--age "2026-12-28T00:00:00.000Z" now))
                    (mapcar (lambda (seconds) (+ seconds (t3-agent--time "2026-12-28T00:00:00.000Z")))
                            '(-5 18 240 7200 259200)))
            '("0s" "18s" "4m" "2h" "3d"))
    (:equal (mapcar (lambda (seconds)
                      (t3-agent--elapsed "2026-12-28T00:00:00.000Z"
                                         (+ seconds (t3-agent--time "2026-12-28T00:00:00.000Z"))))
                    '(18 3723))
            '("0:18" "1:02:03"))
    (:equal (t3-agent--age nil) "")
    (:eq (t3-agent--later-p "2026-12-28T00:00:00.500Z" "2026-12-28T00:00:00.400Z") t)
    (:eq (t3-agent--later-p "2026-12-28T00:00:00.400Z" "2026-12-28T00:00:00.400Z") nil)))

(defun t3-agent-tests--version (output)
  "Return the outcome of the version check when t3wire prints OUTPUT."
  (t3-agent-tests--with-fake dir
    (write-region output nil (expand-file-name "version" dir) nil 'silent)
    (condition-case err
        (vow-wait (t3-agent--check-version) 10)
      (error (error-message-string err)))))

(cort-deftest t3-agent/check-version
  '((:equal (t3-agent-tests--version "t3wire 0.2.0\n") "0.2.0")
    (:equal (t3-agent-tests--version "t3wire 0.10.1\n") "0.10.1")
    (:equal (t3-agent-tests--version "t3wire 0.1.1\n")
            "The t3wire 0.1.1 is too old; t3-agent needs 0.2.0 or newer")))

(cort-deftest t3-agent/servers
  '((:equal (let ((t3-agent-servers nil)) (t3-agent--servers)) '((:name "local")))
    (:equal (mapcar #'t3-agent--loopback-p
                    '((:name "a") (:name "b" :server-url "http://127.0.0.1:3773")
                      (:name "c" :server-url "http://localhost.example.test")))
            '(t t nil))
    (:equal (t3-agent--connection-args '(:name "a" :base-dir "/data") "/tmp/token")
            '("--base-dir" "/data" "--token" "file:///tmp/token"))
    (:equal (t3-agent--connection-args t3-agent-tests--remote)
            '("--server-url" "https://desk.example.test:8443"))))


;;; Tokens and requests

(defun t3-agent-tests--read-local ()
  "Read a configuration from the local server and return the calls."
  (t3-agent-tests--with-fake dir
    (let ((config (vow-wait (t3-agent--config (t3-agent--server "local")) 10)))
      (list (alist-get 'hostname config)
            (t3-agent-tests--lines dir "calls")
            (t3-agent-tests--lines dir "t3-calls")))))

(cort-deftest t3-agent/read-local-without-token
  '((:equal (t3-agent-tests--read-local) '("desk" ("--version" "server get-config") nil))))

(defun t3-agent-tests--read-remote ()
  "Read from a remote server twice and return the t3 calls and the token file."
  (t3-agent-tests--with-fake dir
    (let* ((t3-agent-servers (list t3-agent-tests--remote))
           (hash (t3-agent--server-hash t3-agent-tests--remote))
           (label (concat "t3-agent-read-" hash)))
      (t3-agent-tests--write
       dir "sessions.json"
       (vector `((sessionId . "old") (client . ((label . ,label))))
               '((sessionId . "other") (client . ((label . "t3-agent-read-other"))))))
      (vow-wait (vow-all (list (t3-agent--config t3-agent-tests--remote)
                               (t3-agent--config t3-agent-tests--remote)))
                10)
      (let ((file (t3-agent--token-path t3-agent-tests--remote 'read)))
        (list (mapcar (lambda (line) (string-replace hash "HASH" line))
                      (t3-agent-tests--lines dir "t3-calls"))
              (t3-agent-tests--lines dir "tokens")
              (format "%o" (file-modes file))
              (format "%o" (file-modes (file-name-directory file)))
              (string-prefix-p dir file))))))

(cort-deftest t3-agent/read-remote-issues-one-token
  '((:equal (t3-agent-tests--read-remote)
            '(("desk: auth session list --json"
               "desk: auth session revoke old"
               "desk: auth session issue --ttl 30d --label t3-agent-read-HASH --scope orchestration:read --token-only")
              ("server-get-config token-1" "server-get-config token-1")
              "600" "700" t))))

(defun t3-agent-tests--dispatch (setup &optional server)
  "Dispatch a command to SERVER after calling SETUP with the directory.
Return the outcome, the tokens that were used, and the t3 commands."
  (t3-agent-tests--with-fake dir
    (funcall setup dir)
    (let ((outcome (t3-agent-tests--rejection
                    (t3-agent--dispatch (or server '(:name "local")) "thread.stop"
                                        '((threadId . "t")) "command-id"))))
      (list outcome
            (t3-agent-tests--lines dir "tokens")
            (mapcar (lambda (line) (nth 2 (split-string line)))
                    (t3-agent-tests--lines dir "t3-calls"))
            (seq-count (lambda (line) (string-search "--command-id command-id" line))
                       (t3-agent-tests--lines dir "calls"))))))

(cort-deftest t3-agent/operate-token
  '((:equal (t3-agent-tests--dispatch #'ignore)
            '(fulfilled ("thread.stop token-1") ("list" "issue") 1))
    ;; A refused token is replaced once, and the command keeps its id.
    (:equal (t3-agent-tests--dispatch
             (lambda (dir) (write-region "token-1\n" nil (concat dir "rejected-tokens") nil 'silent)))
            '(fulfilled ("thread.stop token-1" "thread.stop token-2")
                        ("list" "issue" "list" "issue") 2))
    (:equal (t3-agent-tests--dispatch
             (lambda (dir)
               (write-region "token-1\ntoken-2\n" nil (concat dir "rejected-tokens") nil 'silent)))
            '((t3-agent-rpc-failed "The server refused the token" "unauthorized")
              ("thread.stop token-1" "thread.stop token-2") ("list" "issue" "list" "issue") 2))
    ;; Any other failure keeps the token.
    (:equal (t3-agent-tests--dispatch
             (lambda (dir)
               (t3-agent-tests--write dir "fail-thread.stop"
                                      '((Type . "error") (Code . "rpc_error") (Message . "No run")))))
            '((t3-agent-rpc-failed "No run" "rpc_error")
              ("thread.stop token-1") ("list" "issue") 1))
    (:equal (t3-agent-tests--dispatch
             (lambda (dir)
               (t3-agent-tests--write dir "fail-thread.stop"
                                      '((Type . "error") (Code . "target_error") (Message . "Lost")))))
            '((t3-agent-rpc-failed "Lost" "target_error")
              ("thread.stop token-1") ("list" "issue") 1))))

(cort-deftest t3-agent/operate-token-over-ssh
  '((:equal (t3-agent-tests--remote-dispatch)
            '(fulfilled ("thread.stop token-1" "thread.stop token-2")
                        ("desk: auth session list --json"
                         "desk: auth session issue --ttl 12h --label t3-agent-operate-HASH --scope orchestration:operate --token-only"
                         "desk: auth session list --json"
                         "desk: auth session issue --ttl 12h --label t3-agent-operate-HASH --scope orchestration:operate --token-only")
                        t))))

(defun t3-agent-tests--remote-dispatch ()
  "Dispatch to a remote server that refuses the first token."
  (t3-agent-tests--with-fake dir
    (write-region "token-1\n" nil (concat dir "rejected-tokens") nil 'silent)
    (let ((outcome (t3-agent-tests--rejection
                    (t3-agent--dispatch t3-agent-tests--remote "thread.stop" '((threadId . "t"))))))
      (list outcome
            (t3-agent-tests--lines dir "tokens")
            (mapcar (lambda (line)
                      (string-replace (t3-agent--server-hash t3-agent-tests--remote) "HASH" line))
                    (t3-agent-tests--lines dir "t3-calls"))
            (and (string-search "--server-url https://desk.example.test:8443"
                                (car (last (t3-agent-tests--lines dir "calls"))))
                 t)))))

(defun t3-agent-tests--configured-token ()
  "Dispatch with a configured token that the server refuses."
  (t3-agent-tests--with-fake dir
    (let ((file (expand-file-name "mine" dir)))
      (write-region "my-token" nil file nil 'silent)
      (write-region "my-token\n" nil (expand-file-name "rejected-tokens" dir) nil 'silent)
      (list (t3-agent--error-code
             (t3-agent-tests--rejection
              (t3-agent--dispatch (list :name "local" :operate-token-file file) "thread.stop"
                                  '((threadId . "t")))))
            (t3-agent-tests--lines dir "tokens")
            (t3-agent-tests--lines dir "t3-calls")))))

(cort-deftest t3-agent/configured-token-is-never-replaced
  '((:equal (t3-agent-tests--configured-token)
            '("unauthorized" ("thread.stop my-token") nil))
    (:equal (car (t3-agent-tests--dispatch
                  #'ignore '(:name "far" :server-url "https://far.example.test")))
            '(user-error "Set `:ssh-host' or `:operate-token-file' of the server far"))))

(defun t3-agent-tests--remote-command ()
  "Return the command that lists sessions on a host with a data directory."
  (t3-agent--session-command '(:name "x" :server-url "https://x.test" :ssh-host "x"
                                     :base-dir "~/my data")
                             "list" "--json"))

(cort-deftest t3-agent/ssh-quoting
  '((:equal (cdr (t3-agent-tests--remote-command))
            '("-o" "BatchMode=yes" "-o" "ConnectTimeout=10" "--"
              "x" "t3" "auth" "session" "list" "--base-dir" "~/my\\ data" "--json"))
    ;; A host cannot pass for an option.
    (:equal (seq-subseq (t3-agent--session-command
                         '(:name "x" :server-url "https://x.test" :ssh-host "-oProxyCommand=x")
                         "list")
                        5 8)
            '("--" "-oProxyCommand=x" "t3"))))

(defun t3-agent-tests--read-loopback ()
  "Read from a server on this machine that has a URL.
Return the t3 calls, the tokens and the last t3wire call."
  (t3-agent-tests--with-fake dir
    (let ((server (list :name "tunnel" :server-url "http://127.0.0.1:4001" :base-dir "/data")))
      (vow-wait (t3-agent--config server) 10)
      (mapcar (lambda (line)
                (string-replace (t3-agent--server-hash server) "HASH"
                                (string-replace (t3-agent--token-path server 'read) "/FILE" line)))
              (append (t3-agent-tests--lines dir "t3-calls")
                      (t3-agent-tests--lines dir "tokens")
                      (last (t3-agent-tests--lines dir "calls")))))))

(cort-deftest t3-agent/read-loopback-url-issues-token
  '((:equal (t3-agent-tests--read-loopback)
            '("auth session list --base-dir /data --json"
              "auth session issue --base-dir /data --ttl 30d --label t3-agent-read-HASH --scope orchestration:read --token-only"
              "server-get-config token-1"
              "server get-config --server-url http://127.0.0.1:4001 --base-dir /data --token file:///FILE"))
    (:equal (mapcar (lambda (server) (t3-agent--token-managed-p server 'read))
                    '((:name "a") (:name "b" :base-dir "/data")
                      (:name "c" :server-url "http://localhost:4001")
                      (:name "d" :server-url "http://localhost:4001" :read-token-file "/token")
                      (:name "e" :server-url "https://far.example.test")
                      (:name "f" :server-url "https://far.example.test" :ssh-host "far")))
            '(nil nil t nil nil t))))

(defun t3-agent-tests--saved-token (contents)
  "Read from a remote server whose token file holds CONTENTS.
CONTENTS is `unreadable' for a file without permissions.  Return the
token that was used and the number of issued ones."
  (t3-agent-tests--with-fake dir
    (let ((file (t3-agent--token-path t3-agent-tests--remote 'read)))
      (write-region (if (stringp contents) contents "secret") nil file nil 'silent)
      (when (eq contents 'unreadable) (set-file-modes file 0))
      (vow-wait (t3-agent--config t3-agent-tests--remote) 10)
      (list (t3-agent-tests--lines dir "tokens") (t3-agent-tests--file dir "token-count")))))

(cort-deftest t3-agent/broken-token-file-is-replaced
  '((:equal (t3-agent-tests--saved-token "mine\n") '(("server-get-config mine") ""))
    (:equal (mapcar #'t3-agent-tests--saved-token '("" " \n" unreadable))
            (make-list 3 '(("server-get-config token-1") "1")))))

(cort-deftest t3-agent/server-hash-names-the-user
  '((:eq (equal (cl-letf (((symbol-function 'user-login-name) (lambda (&rest _) "ann")))
                  (t3-agent--server-hash '(:name "local")))
                (cl-letf (((symbol-function 'user-login-name) (lambda (&rest _) "bob")))
                  (t3-agent--server-hash '(:name "local"))))
         nil)))

(defun t3-agent-tests--ambient-environment ()
  "Read and follow while T3_SERVER_URL and T3_TOKEN are set.
Return the variables that t3wire got and those that Emacs still has."
  (t3-agent-tests--with-fake dir
    (let ((process-environment (append '("T3_SERVER_URL=http://other.test" "T3_TOKEN=other")
                                       process-environment)))
      (with-temp-buffer
        (t3-agent--shell-follow "local")
        (t3-agent-tests--wait
         (lambda () (eq (t3-agent--shell-state (gethash "local" t3-agent--shells)) 'live)))
        (vow-wait (t3-agent--config '(:name "local")) 10))
      (list (sort (mapcar (lambda (line) (car (split-string line " --")))
                          (t3-agent-tests--lines dir "calls")))
            (t3-agent-tests--lines dir "environment")
            (getenv "T3_SERVER_URL") (getenv "T3_TOKEN")))))

(cort-deftest t3-agent/ambient-environment
  '((:equal (t3-agent-tests--ambient-environment)
            '(("--version" "server get-config" "shell follow-updates") nil
              "http://other.test" "other"))))

(defun t3-agent-tests--stderr-buffers ()
  "Return the buffers for standard error, as (NAME...), of all streams."
  (seq-filter (lambda (name) (string-search "stderr" name)) (mapcar #'buffer-name (buffer-list))))

(defun t3-agent-tests--stream-buffers ()
  "Return the buffers for standard error during and after a stream."
  (t3-agent-tests--with-fake dir
    (with-temp-buffer
      (t3-agent--shell-follow "local")
      (t3-agent-tests--wait
       (lambda () (eq (t3-agent--shell-state (gethash "local" t3-agent--shells)) 'live)))
      (list (t3-agent-tests--stderr-buffers)
            (progn (t3-agent--shell-unfollow) (t3-agent-tests--stderr-buffers))
            ;; A program that does not start leaves none either.
            (let ((stream (t3-agent--stream-create :server '(:name "local") :words '("x")))
                  (t3-agent-t3wire-program (expand-file-name "missing" dir)))
              (list (car (t3-agent-tests--rejection
                          (vow-try #'t3-agent--stream-spawn stream nil)))
                    (t3-agent-tests--stderr-buffers)))))))

(cort-deftest t3-agent/stream-hides-stderr-buffer
  '((:equal (t3-agent-tests--stream-buffers) '((" *t3-agent stderr*") nil (file-missing nil)))))

(defun t3-agent-tests--stderr (&rest chunks)
  "Return the reason that a stream keeps from the standard error CHUNKS."
  (let ((stream (t3-agent--stream-create)))
    (dolist (chunk chunks)
      (if (stringp chunk) (t3-agent--stream-stderr stream chunk)
        (setf (t3-agent--stream-last-error stream) chunk)))
    (alist-get 'Message (t3-agent--stream-last-error stream))))

(cort-deftest t3-agent/stream-prefers-errors-to-warnings
  '((:equal (t3-agent-tests--stderr "t3wire: warning: not encrypted\n" "t3wire: refused\n") "refused")
    (:equal (t3-agent-tests--stderr "t3wire: refused\nt3wire: warning: not encrypted\n") "refused")
    (:equal (t3-agent-tests--stderr "t3wire: refused\n" "t3wire: warning: not encrypted\n") "refused")
    (:equal (t3-agent-tests--stderr "t3wire: warning: not encrypted\n") "warning: not encrypted")
    ;; An error line on standard output, which may have a code, stays.
    (:equal (t3-agent-tests--stderr '((Type . "error") (Message . "warning: x")) "t3wire: failed\n")
            "warning: x")))

(defun t3-agent-tests--stream-renewal ()
  "Follow a remote server whose saved token was refused."
  (t3-agent-tests--with-fake dir
    (let ((t3-agent-servers (list t3-agent-tests--remote)))
      (write-region "token-1\n" nil (expand-file-name "rejected-tokens" dir) nil 'silent)
      (with-temp-buffer
        (t3-agent--shell-follow "desk")
        (let ((shell (gethash "desk" t3-agent--shells)))
          (t3-agent-tests--wait (lambda () (eq (t3-agent--shell-state shell) 'live)))
          (seq-filter (lambda (line) (string-prefix-p "shell" line))
                      (t3-agent-tests--lines dir "tokens")))))))

(cort-deftest t3-agent/stream-renews-token
  '((:equal (t3-agent-tests--stream-renewal)
            '("shell-follow-updates token-1" "shell-follow-updates token-2"))))

(defun t3-agent-tests--resolve (path &optional existing)
  "Resolve PATH on a remote server after creating the local file EXISTING.
Both this and the value are relative to the local home directory."
  (t3-agent-tests--with-fake dir
    (let ((process-environment (cons (concat "HOME=" dir "home") process-environment)))
      (puthash "desk" '((homeDirectory . "/home/dev")) t3-agent--configs)
      (when existing
        (make-directory (file-name-directory (expand-file-name existing "~/")) t)
        (write-region "" nil (expand-file-name existing "~/") nil 'silent))
      (string-remove-prefix (expand-file-name "~/")
                            (t3-agent--resolve-path t3-agent-tests--remote path
                                                    "/home/dev/ghq/alpha")))))

(cort-deftest t3-agent/resolve-path
  '((:equal (t3-agent-tests--resolve "src/x.rs" "ghq/alpha/src/x.rs") "ghq/alpha/src/x.rs")
    (:equal (t3-agent-tests--resolve "/home/dev/ghq/alpha/src/x.rs")
            "/ssh:desk:/home/dev/ghq/alpha/src/x.rs")
    (:equal (t3-agent--resolve-path '(:name "local") "src/x.rs" "/work") "/work/src/x.rs")))

(defun t3-agent-tests--refused-path (function &rest arguments)
  "Call FUNCTION with ARGUMENTS and return its value or the path it refuses.
Any operation on a remote file, which could connect to its host, is an
error."
  (let ((file-name-handler-alist
         (list (cons "\\`/[a-z]+:"
                     (lambda (operation &rest _)
                       (if (eq operation 'file-remote-p) "/remote:"
                         (error "Ran %s on a remote file" operation)))))))
    (condition-case err
        (apply function arguments)
      (user-error (string-remove-prefix "Refusing remote file syntax in server path: "
                                        (error-message-string err))))))

(cort-deftest t3-agent/resolve-path-refuses-remote-syntax
  '((:equal (mapcar (lambda (server)
                      (mapcar (lambda (path)
                                (t3-agent-tests--refused-path #'t3-agent--resolve-path
                                                              server path "/work"))
                              '("/ssh:evil:/x" "/sudo::/x" "/./ssh:evil:/x"
                                "/a/../ssh:evil:/x" "//ssh:evil:/x" "../ssh:evil:/x")))
                    (list '(:name "local") t3-agent-tests--remote))
            (make-list 2 '("/ssh:evil:/x" "/sudo::/x" "/./ssh:evil:/x"
                           "/a/../ssh:evil:/x" "//ssh:evil:/x" "/work/../ssh:evil:/x")))
    (:equal (t3-agent-tests--refused-path #'t3-agent--resolve-path
                                          '(:name "local") "x.rs" "/ssh:evil:/work")
            "/ssh:evil:/work")
    ;; The home directory here can be nearer to the root than on the server.
    (:equal (let ((process-environment (cons "HOME=/root" process-environment)))
              (t3-agent-tests--refused-path #'t3-agent--local-path t3-agent-tests--remote
                                            "/home/dev/../ssh:evil:/x"))
            "/home/dev/../ssh:evil:/x")
    ;; Such a name inside a directory is a plain file.
    (:equal (t3-agent--resolve-path '(:name "local") "ssh:x:/y" "/work") "/work/ssh:x:/y")
    ;; Looking for the project of a directory does not connect either.
    (:eq (t3-agent-tests--refused-path #'t3-agent--project-matches-p '(:name "local")
                                       '((workspaceRoot . "/ssh:evil:/x")) "/x")
         nil)))


;;; Thread status

(defun t3-agent-tests--status (&rest fields)
  "Return the status of a finished and visited thread changed by FIELDS."
  (let ((thread (copy-alist
                 '((id . "t") (status . "completed") (latestRunId . "r")
                   (latestRunCompletedAt . "2026-12-28T09:00:00.000Z")
                   (lastVisitedAt . "2026-12-28T10:00:00.000Z")))))
    (while fields
      (setf (alist-get (pop fields) thread) (pop fields)))
    (t3-agent--thread-status thread)))

(cort-deftest t3-agent/status-priority
  '((:eq (t3-agent-tests--status) 'ready)
    (:eq (t3-agent-tests--status 'pendingRuntimeRequest '((kind . "command")) 'status "running")
         'approval)
    (:eq (t3-agent-tests--status 'pendingRuntimeRequest '((kind . "user_input")) 'status "running")
         'input)
    (:eq (t3-agent-tests--status 'pendingRuntimeRequest '((kind . "auth_refresh")) 'status "running")
         'working)
    (:eq (t3-agent-tests--status 'pendingBackgroundTasks
                                 '(((kind . "command") (needsUserAction . t))))
         'action)
    (:eq (t3-agent-tests--status 'pendingGuestMessageCount 1 'status "running") 'request)
    (:equal (mapcar (lambda (status) (t3-agent-tests--status 'status status))
                    '("preparing" "queued" "starting" "running" "waiting"))
            '(working working working working working))
    (:eq (t3-agent-tests--status 'status "running" 'blockedOnThreadWait t) 'waiting)
    (:eq (t3-agent-tests--status 'pendingBackgroundTasks '(((kind . "subagent")))) 'waiting)
    (:eq (t3-agent-tests--status 'pendingBackgroundTasks '(((kind . "command")))) 'ready)
    (:eq (t3-agent-tests--status 'activityRunStatus "running") 'working)))

(cort-deftest t3-agent/status-failed
  '((:eq (t3-agent-tests--status 'status "failed" 'lastVisitedAt "2026-12-28T08:00:00.000Z") 'failed)
    (:eq (t3-agent-tests--status 'status "failed" 'lastVisitedAt nil) 'failed)
    (:eq (t3-agent-tests--status 'status "failed") 'ready)
    (:eq (t3-agent-tests--status 'status "failed" 'lastErrorClass "usage_limit") 'limited)))

(cort-deftest t3-agent/status-done
  '((:eq (t3-agent-tests--status 'lastVisitedAt "2026-12-28T08:59:59.999Z") 'done)
    (:eq (t3-agent-tests--status 'lastVisitedAt "2026-12-28T08:00:00.000Z" 'status "interrupted")
         'ready)
    (:eq (t3-agent-tests--status 'lastVisitedAt "2026-12-28T08:00:00.000Z" 'status "cancelled")
         'ready)
    (:eq (t3-agent-tests--status 'lastVisitedAt "2026-12-28T08:00:00.000Z" 'latestRunQuiet t)
         'ready)
    (:eq (t3-agent-tests--status 'lastVisitedAt nil) 'ready)
    ;; Work that the thread waits for comes before its unread result.
    (:eq (t3-agent-tests--status 'lastVisitedAt "2026-12-28T08:00:00.000Z"
                                 'pendingBackgroundTasks '(((kind . "subagent"))))
         'waiting)))

(cort-deftest t3-agent/status-of-derived-rows
  '((:eq (t3-agent--thread-status '((hasPendingApprovals . t))) 'approval)
    (:eq (t3-agent--thread-status '((runtime . ((status . "running"))) (latestRun))) 'working)
    (:eq (t3-agent--thread-status '((latestRun . ((status . "completed")
                                                  (completedAt . "2026-12-28T09:00:00Z")))
                                    (lastVisitedAt . "2026-12-28T08:00:00Z")))
         'done)
    (:eq (t3-agent--thread-status '((id . "t")) "approval") 'approval)))


;;; Thread list

(defmacro t3-agent-tests--with-list (dir &rest body)
  "Open the thread list on the stand-ins of DIR and run BODY in it."
  (declare (indent 1))
  `(t3-agent-tests--with-fake ,dir
     (t3-agent)
     (with-current-buffer t3-agent-list-buffer-name
       (t3-agent-tests--wait-live)
       ,@body)))

(defun t3-agent-tests--shell ()
  "Return the lists of the local server."
  (gethash "local" t3-agent--shells))

(defun t3-agent-tests--wait-live ()
  "Wait until the lists of the local server arrived and are drawn."
  (t3-agent-tests--wait (lambda () (eq (t3-agent--shell-state (t3-agent-tests--shell)) 'live)))
  (t3-agent-list--draw))

(defun t3-agent-tests--rows ()
  "Return the thread ids of the list in order, without their common prefix."
  (save-excursion
    (goto-char (point-min))
    (let (ids)
      (while (not (eobp))
        (when-let* ((id (tabulated-list-get-id)))
          (push (string-remove-prefix "thread-" (cdr id)) ids))
        (forward-line 1))
      (nreverse ids))))

(defun t3-agent-tests--goto (id)
  "Move to the row of the thread ID."
  (t3-agent-list--goto (cons "local" (concat "thread-" id)) 1))

(defun t3-agent-tests--at-point ()
  "Return the thread id of the row at point."
  (string-remove-prefix "thread-" (cdr (tabulated-list-get-id))))

(defun t3-agent-tests--title-cell ()
  "Return the last column of the row at point."
  (car (last (append (tabulated-list-get-entry) nil))))

(defmacro t3-agent-tests--at-width (width &rest body)
  "Run BODY as if every window were WIDTH columns wide."
  (declare (indent 1))
  `(cl-letf (((symbol-function 't3-agent--window-width) (lambda () ,width)))
     ,@body))

(defconst t3-agent-tests--all-rows
  '("input" "approval" "running" "waiting" "failed" "done" "ready" "settled")
  "Threads of the fixture that the list shows, latest change first.")

(defun t3-agent-tests--marks ()
  "Return the mark and the badge of each row."
  (t3-agent-tests--with-list dir
    (goto-char (point-min))
    (cl-loop while (tabulated-list-get-id)
             for line = (buffer-substring-no-properties (pos-bol) (pos-eol))
             for title = (substring-no-properties (t3-agent-tests--title-cell))
             collect (list (substring line 0 1)
                           (and (string-match "\\`\\[\\([A-Za-z]+\\)[^]]*\\] [^ ]" title)
                                (match-string 1 title)))
             do (forward-line 1))))

(cort-deftest t3-agent/list-rows
  '((:equal (t3-agent-tests--with-list dir (t3-agent-tests--rows)) t3-agent-tests--all-rows)
    (:equal (t3-agent-tests--marks)
            '(("?" "Input") ("!" "Approval") ("*" "Running") ("~" "Waiting") ("x" "Failed")
              ("@" "Done") (" " nil) (" " nil)))
    (:string-match-p "7 older settled threads are not listed\\."
                     (t3-agent-tests--with-list dir (buffer-string)))))

(defun t3-agent-tests--faces ()
  "Return the faces of the titles of the unread and the settled thread."
  (t3-agent-tests--with-list dir
    (mapcar (lambda (id)
              (t3-agent-tests--goto id)
              (let ((title (t3-agent-tests--title-cell)))
                (get-text-property (if (string-match "\\`\\[[^]]*\\] " title) (match-end 0) 0)
                                   'face title)))
            '("done" "ready" "settled"))))

(cort-deftest t3-agent/list-faces
  '((:equal (t3-agent-tests--faces) '(t3-agent-unread default t3-agent-settled))))

(defun t3-agent-tests--title (&rest fields)
  "Return the title column of a thread with FIELDS that runs for 18 seconds."
  (cl-letf (((symbol-function 't3-agent--elapsed) (lambda (&rest _) "0:18")))
    (substring-no-properties
     (t3-agent-list--title
      (t3-agent-list--row-create
       :server "local" :status (or (plist-get fields :status) 'working)
       :thread `((title . "Retry failed webhooks") (tags . ,(plist-get fields :tags))
                 (activityRunStartedAt . "2026-12-28T09:00:00.000Z")))))))

(cort-deftest t3-agent/list-title
  '((:equal (t3-agent-tests--title) "[Running 0:18] Retry failed webhooks")
    (:equal (t3-agent-tests--title :status 'approval :tags '("auth" "api"))
            "[Approval] Retry failed webhooks #auth #api")
    (:equal (t3-agent-tests--title :status 'ready) "Retry failed webhooks")))

(defun t3-agent-tests--sort (column)
  "Sort the list by COLUMN twice.
Return how often the header has the filters after each time, and the rows
once the footer is back."
  (t3-agent-tests--with-list dir
    (cl-flet ((sort-and-count ()
                (tabulated-list--sort-by-column-name column)
                (seq-count (lambda (part) (equal part '(:eval (t3-agent-list--header-suffix))))
                           header-line-format)))
      (list (sort-and-count) (sort-and-count)
            (progn (t3-agent-tests--wait
                    (lambda () (string-search "7 older settled threads" (buffer-string))))
                   (t3-agent-tests--rows))))))

(cort-deftest t3-agent/list-sort
  '((:equal (t3-agent-tests--sort "Title")
            ;; The second sort is the reverse one, by title and not by status.
            '(1 1 ("done" "waiting" "failed" "settled" "approval" "ready" "input" "running")))))

(defun t3-agent-tests--staging ()
  "Apply a second snapshot step by step and return the thread counts."
  (let ((shell (t3-agent--shell-create :server '(:name "local")))
        (records (t3-agent-tests--fixture "shell.ndjson"))
        (counts nil))
    (cl-flet ((count () (push (hash-table-count
                               (t3-agent--tables-threads (t3-agent--shell-tables shell)))
                              counts)))
      (dolist (record records) (t3-agent--shell-apply shell record))
      (count)
      (t3-agent--shell-apply shell '((Type . "reset") (Sequence . 200)))
      (count)
      (t3-agent--shell-apply shell '((Type . "entity") (Collection . "threads") (Sequence . 200)
                                     (Value . ((id . "new")))))
      (count)
      (t3-agent--shell-apply shell '((Type . "synchronized") (Sequence . 200)))
      (count)
      (list (nreverse counts) (t3-agent--shell-sequence shell)))))

(cort-deftest t3-agent/shell-staging
  '((:equal (t3-agent-tests--staging) '((9 9 9 1) 200))))

(defun t3-agent-tests--enrichment ()
  "Apply repository details and return what they changed."
  (let ((shell (t3-agent--shell-create :server '(:name "local"))))
    (dolist (record (append (t3-agent-tests--fixture "shell.ndjson")
                            (t3-agent-tests--fixture "shell-enrichment.ndjson")))
      (t3-agent--shell-apply shell record))
    (let ((tables (t3-agent--shell-tables shell)))
      (list (hash-table-count (t3-agent--tables-threads tables))
            (hash-table-count (t3-agent--tables-projects tables))
            (t3-agent--get (gethash "project-alpha" (t3-agent--tables-projects tables))
                           'repositoryIdentity 'name)))))

(cort-deftest t3-agent/shell-enrichment
  '((:equal (t3-agent-tests--enrichment) '(9 2 "alpha"))))

(defun t3-agent-tests--changes ()
  "Apply live changes and return where the thread is after each."
  (let ((tables (t3-agent--tables-create)))
    (mapcar (pcase-lambda (`(,kind . ,item))
              (t3-agent--tables-change tables kind item)
              (cond ((gethash "a" (t3-agent--tables-threads tables)) 'active)
                    ((gethash "a" (t3-agent--tables-archived tables)) 'archived)))
            '(("thread.updated" (location . "active") (thread . ((id . "a"))))
              ("thread.updated" (location . "archive")
               (thread . ((id . "a") (archivedAt . "2026-12-28T09:00:00Z"))))
              ("thread.removed" (location . "active") (threadId . "a"))
              ("thread.updated" (location . "active") (thread . ((id . "a"))))
              ("thread.removed" (threadId . "a"))))))

(cort-deftest t3-agent/shell-changes
  '((:equal (t3-agent-tests--changes) '(active archived archived active nil))))

(defun t3-agent-tests--live-list ()
  "Send live changes to the open list and return its rows and point."
  (t3-agent-tests--with-list dir
    (t3-agent-tests--goto "done")
    (let ((thread (copy-alist (t3-agent--shell-thread "local" "thread-ready"))))
      (setf (alist-get 'updatedAt thread) "2026-12-28T11:00:00.000Z")
      (t3-agent-tests--append
       dir "shell.ndjson"
       '((Type . "changed") (Kind . "thread.removed") (Sequence . 101)
         (Item . ((kind . "thread.removed") (location . "active") (threadId . "thread-waiting"))))
       `((Type . "changed") (Kind . "thread.updated") (Sequence . 102)
         (Item . ((kind . "thread.updated") (location . "active")
                  (thread . ((id . "thread-ready") (projectId . "project-beta") (title . "Renamed")
                             (updatedAt . ,(alist-get 'updatedAt thread)))))))))
    (t3-agent-tests--wait (lambda () (string-search "Renamed" (buffer-string))))
    (list (t3-agent-tests--rows) (t3-agent-tests--at-point)
          (t3-agent--shell-sequence (t3-agent-tests--shell)))))

(cort-deftest t3-agent/list-live-changes
  '((:equal (t3-agent-tests--live-list)
            '(("ready" "input" "approval" "running" "failed" "done" "settled") "done" 102))))

(defun t3-agent-tests--changed-server ()
  "Change the options of a followed server and follow it from a new buffer.
Return the number of followers and the directory that each connection got."
  (t3-agent-tests--with-list dir
    (puthash "local" '((homeDirectory . "/old")) t3-agent--configs)
    (let ((t3-agent-servers '((:name "local" :base-dir "/data")))
          (thread-list (current-buffer)))
      (with-temp-buffer
        (t3-agent--shell-follow "local")
        (list (and (memq thread-list (t3-agent--shell-subscribers (t3-agent-tests--shell))) t)
              (length (t3-agent--shell-subscribers (t3-agent-tests--shell)))
              (t3-agent--config-peek '(:name "local"))
              (progn (t3-agent-tests--wait-live-shell)
                     (cdr (t3-agent-tests--lines dir "calls"))))))))

(defun t3-agent-tests--wait-live-shell ()
  "Wait until the lists of the local server arrived."
  (t3-agent-tests--wait (lambda () (eq (t3-agent--shell-state (t3-agent-tests--shell)) 'live))))

(cort-deftest t3-agent/shell-keeps-subscribers
  '((:equal (t3-agent-tests--changed-server)
            '(t 2 nil ("shell follow-updates" "shell follow-updates --base-dir /data")))))

(defun t3-agent-tests--reconnect ()
  "Reconnect the list and return the subscriptions and the rows meanwhile."
  (t3-agent-tests--with-list dir
    (t3-agent-tests--write dir "shell-resume.ndjson"
                           '((Type . "connected") (ServerVersion . "0.1.17") (AfterSequence . 100))
                           '((Type . "synchronized") (Sequence . 105) (ThroughSequence . 105)))
    (revert-buffer)
    (let ((rows (length (t3-agent-tests--rows)))
          (footer (and (string-search "Connecting..." (buffer-string)) t)))
      (t3-agent-tests--wait-live)
      (list rows footer (length (t3-agent-tests--rows))
            (t3-agent--shell-sequence (t3-agent-tests--shell))
            (cdr (t3-agent-tests--lines dir "calls"))))))

(cort-deftest t3-agent/list-reconnect
  '((:equal (t3-agent-tests--reconnect)
            '(8 t 8 105 ("shell follow-updates" "shell follow-updates --after-sequence 100")))))

(defun t3-agent-tests--filters ()
  "Return the rows of the list under several filters."
  (t3-agent-tests--with-list dir
    (append
     (mapcar (lambda (text)
               (t3-agent-list-filter text)
               (t3-agent-tests--rows))
             '("OAUTH" "beta" "astra" "docs" "thread-ready" "no such thread"))
     (list (and (string-search "No threads match filter." (buffer-string)) t)))))

(cort-deftest t3-agent/list-filter
  '((:equal (t3-agent-tests--filters)
            '(("input") ("approval" "failed" "ready") ("running") ("done") ("ready") nil t))))

(defun t3-agent-tests--header (filter)
  "Return the end of the header line of the list for FILTER."
  (t3-agent-tests--with-list dir
    (t3-agent-list-filter filter)
    (substring-no-properties (t3-agent-list--header-suffix))))

(cort-deftest t3-agent/header-escapes-percent
  '((:equal (t3-agent-tests--header "50% off") "  [\"50%% off\"]")
    (:equal (t3-agent-tests--header "") "")
    (:string-match-p "Delete 50%% of the logs"
                     (t3-agent-tests--with-fake dir
                       (with-current-buffer (t3-agent-compose-open "local" "thread-approval"
                                                                   "Delete 50% of the logs")
                         (t3-agent-tests--at-width 120 (t3-agent-compose--header)))))
    (:string-match-p "Delete 50%% of the logs"
                     (t3-agent-tests--with-fake dir
                       (with-current-buffer (t3-agent-thread-open "local" "thread-approval"
                                                                  "Delete 50% of the logs")
                         (t3-agent-tests--at-width 120 (t3-agent-thread--header)))))))

(defun t3-agent-tests--project-filter (directory)
  "Toggle the project filter in a list opened from DIRECTORY."
  (t3-agent-tests--with-list dir
    (setq t3-agent-list--origin directory)
    (t3-agent-list-toggle-project)
    (prog1 (list (t3-agent-tests--rows) (t3-agent-list--filter-text))
      (t3-agent-list-toggle-project)
      (cl-assert (equal (t3-agent-tests--rows) t3-agent-tests--all-rows)))))

(cort-deftest t3-agent/list-project-filter
  '((:equal (t3-agent-tests--project-filter "/home/dev/ghq/github.com/example/beta/")
            '(("approval" "failed" "ready") "project:beta"))
    ;; A checkout elsewhere matches by its name.
    (:equal (t3-agent-tests--project-filter "/somewhere/beta/")
            '(("approval" "failed" "ready") "project:beta"))
    (:equal (car (t3-agent-tests--project-filter "/somewhere/else/")) nil)))

(defun t3-agent-tests--views ()
  "Return the rows without settled threads and of the archive."
  (t3-agent-tests--with-list dir
    (list (progn (t3-agent-list-toggle-settled) (car (last (t3-agent-tests--rows))))
          (progn (t3-agent-list-toggle-archived) (t3-agent-tests--rows)))))

(cort-deftest t3-agent/list-views
  '((:equal (t3-agent-tests--views) '("ready" ("archived")))))

(defun t3-agent-tests--next-attention ()
  "Return the threads that `t3-agent-list-next-attention' visits."
  (t3-agent-tests--with-list dir
    (goto-char (point-min))
    (cl-loop repeat 5
             do (t3-agent-list-next-attention)
             collect (t3-agent-tests--at-point))))

(cort-deftest t3-agent/list-next-attention
  '((:equal (t3-agent-tests--next-attention) '("approval" "failed" "done" "input" "approval"))))

(defun t3-agent-tests--list-command (id command type)
  "Call COMMAND on the thread ID; return the payload of TYPE and the new row."
  (t3-agent-tests--with-list dir
    (when (equal id "archived") (t3-agent-list-toggle-archived))
    (t3-agent-tests--goto id)
    (funcall command)
    (let ((point (t3-agent-tests--at-point)))
      (list (car (t3-agent-tests--wait (lambda () (t3-agent-tests--stdin dir type)))) point))))

(cort-deftest t3-agent/list-settle
  '((:equal (t3-agent-tests--list-command "ready" #'t3-agent-list-settle "thread.settle")
            '(((threadId . "thread-ready")) "ready"))
    (:equal (t3-agent-tests--list-command "settled" #'t3-agent-list-settle "thread.unsettle")
            '(((threadId . "thread-settled") (reason . "user")) "settled"))))

(cort-deftest t3-agent/list-archive-moves-on
  '((:equal (t3-agent-tests--list-command "failed" #'t3-agent-list-archive "thread.archive")
            '(((threadId . "thread-failed")) "done"))
    (:equal (t3-agent-tests--list-command "archived" #'t3-agent-list-archive "thread.unarchive")
            '(((threadId . "thread-archived")) "archived"))))

(defun t3-agent-tests--read-state ()
  "Mark an unread thread as read and return the payload with a fixed time."
  (let ((payload (car (t3-agent-tests--list-command "done" #'t3-agent-list-toggle-read
                                                    "thread.visit"))))
    (list (alist-get 'threadId payload) (alist-get 'opened payload)
          (and (t3-agent--time (alist-get 'visitedAt payload)) t))))

(cort-deftest t3-agent/list-read-state
  '((:equal (t3-agent-tests--read-state) '("thread-done" nil t))
    ;; The server may have finished the run later than it is here.
    (:equal (cl-letf (((symbol-function 't3-agent--now) (lambda () "2026-12-28T10:04:00.000Z")))
              (alist-get 'visitedAt
                         (caar (list (t3-agent-tests--list-command
                                      "done" #'t3-agent-list-toggle-read "thread.visit")))))
            "2026-12-28T10:04:00.500Z")
    (:equal (t3-agent-tests--list-command "ready" #'t3-agent-list-toggle-read "thread.mark-unread")
            '(((threadId . "thread-ready")) "ready"))))

(defun t3-agent-tests--subagent-request (parent-status kind)
  "Return the status of a parent in PARENT-STATUS whose subagent asks for KIND."
  (let ((threads (make-hash-table :test #'equal)))
    (puthash "p" `((id . "p") (status . ,parent-status) (latestRunId . "r")) threads)
    (puthash "c" `((id . "c") (status . "running")
                   (lineage . ((parentThreadId . "p") (relationshipToParent . "subagent")))
                   (pendingRuntimeRequest . ((kind . ,kind))))
             threads)
    (t3-agent--thread-status (gethash "p" threads)
                             (gethash "p" (t3-agent-list--subagent-requests threads)))))

(cort-deftest t3-agent/list-subagent-requests
  '((:eq (t3-agent-tests--subagent-request "running" "command") 'approval)
    (:eq (t3-agent-tests--subagent-request "running" "user_input") 'working)
    (:eq (t3-agent-tests--subagent-request "completed" "user_input") 'input)))

(defun t3-agent-tests--list-error ()
  "Return the lines of the list when the server refuses the subscription."
  (t3-agent-tests--with-fake dir
    (t3-agent-tests--write dir "fail-shell-follow-updates"
                           '((Type . "error") (Code . "target_error") (Message . "No server runs")))
    (t3-agent)
    (with-current-buffer t3-agent-list-buffer-name
      (t3-agent-tests--wait (lambda () (string-search "No server runs" (buffer-string))))
      (goto-char (point-min))
      (list (buffer-substring-no-properties (point) (pos-eol))
            (progn (forward-line 1) (buffer-substring-no-properties (point) (pos-eol)))
            (get-text-property (point) 'face) mode-line-process))))

(cort-deftest t3-agent/list-error
  '((:equal (t3-agent-tests--list-error) '("No threads yet.  (Press c to start a new thread.)" "local: No server runs"
              t3-agent-failed ":0 (1 error)"))))

(defun t3-agent-tests--version-warning (version)
  "Return how often a server of VERSION is mentioned when it connects twice."
  (let ((t3-agent--version-warnings nil) (count 0))
    (cl-letf (((symbol-function 'message) (lambda (&rest _) (cl-incf count))))
      (dotimes (_ 2)
        (t3-agent--check-server-version '(:name "x") `((ServerVersion . ,version)))))
    count))

(cort-deftest t3-agent/server-version
  '((:equal (mapcar #'t3-agent-tests--version-warning '("0.1.17" "0.1.18" nil)) '(0 1 0))))


(defun t3-agent-tests--columns (width &rest servers)
  "Return the columns and title width of the list for WIDTH and SERVERS."
  (let ((t3-agent-servers servers))
    (with-temp-buffer
      (setq t3-agent-list--width width
            tabulated-list-format (t3-agent-list--format))
      (append (mapcar (lambda (column) (list (car column) (nth 1 column))) tabulated-list-format)
              (list (t3-agent-list--title-width))))))

(cort-deftest t3-agent/list-columns
  '((:equal (t3-agent-tests--columns 98 '(:name "a"))
            '(("St" 2) ("Project" 14) ("Model" 18) ("Age" 5) ("Title" 0) 54))
    (:equal (t3-agent-tests--columns 120 '(:name "a"))
            '(("St" 2) ("Project" 16) ("Model" 20) ("Age" 5) ("Title" 0) 72))
    (:equal (t3-agent-tests--columns 98 '(:name "a") '(:name "b"))
            '(("St" 2) ("Host" 10) ("Project" 14) ("Model" 18) ("Age" 5) ("Title" 0) 43))))

(defun t3-agent-tests--resize ()
  "Draw the list for several widths and server counts.
Return the widest line, a full title, and the columns and filters of the
header after a second server came and went while the list was sorted by it."
  (t3-agent-tests--with-list dir
    (cl-flet ((columns () (length tabulated-list-format))
              (suffixes () (seq-count (lambda (part) (equal part '(:eval (t3-agent-list--header-suffix))))
                                      header-line-format)))
      (list (t3-agent-tests--at-width 60
              (t3-agent-list--draw)
              (list (<= (cl-loop for line in (seq-take (split-string (buffer-string) "\n") 8)
                                 maximize (string-width line))
                        60)
                    (progn (t3-agent-tests--goto "input")
                           (let ((title (t3-agent-tests--title-cell)))
                             (list (substring-no-properties title)
                                   (get-text-property 0 'help-echo title))))))
            (let ((t3-agent-servers '((:name "local") (:name "desk"))))
              (t3-agent-list--draw)
              (setq tabulated-list-sort-key '("Host" . nil))
              (list (columns) (suffixes)))
            (progn (t3-agent-list--draw)
                   (list (columns) (suffixes) tabulated-list-sort-key))))))

(cort-deftest t3-agent/list-resize
  '((:equal (t3-agent-tests--resize)
            '((t ("[Input] Align..." "[Input] Align OAuth session expiry #auth"))
              (6 1) (5 1 ("Age"))))
    ;; A wide character that does not fit is left out as a whole.
    (:equal (with-temp-buffer
              (setq t3-agent-list--width 60
                    tabulated-list-format (t3-agent-list--format))
              (let ((title (t3-agent-list--fit-title "日本語のとても長いタイトル")))
                (list (substring-no-properties title) (get-text-property 0 'help-echo title))))
            '("日本語のとて..." "日本語のとても長いタイトル"))))

(defun t3-agent-tests--empty-list ()
  "Return the last lines and the mode line of the list without a row.
A second server fails all the while."
  (t3-agent-tests--with-list dir
    (let* ((t3-agent-servers '((:name "local") (:name "desk")))
           (failed (t3-agent--shell-create :server '(:name "desk") :state 'failed
                                           :error "Connection refused")))
      (puthash "desk" failed t3-agent--shells)
      (cl-flet ((look ()
                  (t3-agent-list--draw)
                  (append (mapcar #'substring-no-properties
                                  (last (split-string (buffer-string) "\n" t) 2))
                          (list mode-line-process))))
        (list (nthcdr 1 (look))
              (progn (setq t3-agent-list--filter "nothing has this") (look))
              (progn (setq t3-agent-list--filter nil t3-agent-list--project "/no/project") (look))
              (progn (setq t3-agent-list--project nil t3-agent-list--archived t)
                     (clrhash (t3-agent--tables-archived
                               (t3-agent--shell-tables (t3-agent-tests--shell))))
                     (look))
              (progn (setq t3-agent-list--archived nil)
                     (clrhash (t3-agent--tables-threads
                               (t3-agent--shell-tables (t3-agent-tests--shell))))
                     (setf (t3-agent--shell-state (t3-agent-tests--shell)) 'connecting)
                     (look)))))))

(cort-deftest t3-agent/list-empty
  '((:equal (t3-agent-tests--empty-list)
            '(("desk: Connection refused" ":8 (1 error)")
              ("No threads match filter.  (Press F to clear filter.)" "desk: Connection refused"
               ":0 [filter] (1 error)")
              ("No threads match filter.  (Press p to show all projects.)"
               "desk: Connection refused" ":0 [filter] (1 error)")
              ("No archived threads.  (Press A to return to active threads.)"
               "desk: Connection refused" ":0 [archived] (1 error)")
              ("Loading threads..." "desk: Connection refused" ":0 (1 error)")))))

(defun t3-agent-tests--chosen-project ()
  "Choose a project in a list that was opened outside of any project."
  (t3-agent-tests--with-list dir
    (setq t3-agent-list--origin nil)
    (list (t3-agent-tests--answering '("beta")
            (t3-agent-list-toggle-project)
            (list (t3-agent-tests--rows) (t3-agent-list--filter-text) mode-line-process))
          (progn (t3-agent-list-toggle-project)
                 (equal (t3-agent-tests--rows) t3-agent-tests--all-rows)))))

(cort-deftest t3-agent/list-choose-project
  '((:equal (t3-agent-tests--chosen-project)
            '((("approval" "failed" "ready") "project:beta" ":3 [filter]") t))))


;;; Timeline

(defun t3-agent-tests--timeline (&rest entities)
  "Return a timeline of ENTITIES, a list of (COLLECTION VALUE...)."
  (let ((timeline (t3-agent-timeline-create "/work")))
    (dolist (entity entities timeline)
      (dolist (value (cdr entity))
        (t3-agent-timeline-apply-entity timeline (car entity) value)))))

(defun t3-agent-tests--item (id type &rest fields)
  "Return an item ID of TYPE with FIELDS, a property list of symbols."
  `((id . ,id) (type . ,type) (status . "completed")
    ,@(cl-loop for (key value) on fields by #'cddr collect (cons key value))))

(defun t3-agent-tests--message (id ordinal text &rest fields)
  "Return an assistant message ID with ORDINAL, TEXT and FIELDS."
  (apply #'t3-agent-tests--item id "assistant_message" 'ordinal ordinal 'text text
         'messageId (concat "message-" id) fields))

(defun t3-agent-tests--visible (timeline)
  "Return the ids of the items that TIMELINE shows."
  (mapcar (lambda (item) (alist-get 'id item)) (t3-agent-timeline-visible-items timeline)))

(defun t3-agent-tests--run-visibility (status started intent)
  "Tell whether a message with INTENT shows for a run of STATUS that STARTED."
  (and (t3-agent-tests--visible
        (t3-agent-tests--timeline
         `("runs" ((id . "r") (ordinal . 1) (status . ,status) (startedAt . ,started)))
         (list "visibleTurnItems" (t3-agent-tests--item "i" "user_message" 'runId "r" 'text "Hi"
                                                        'inputIntent intent))))
       t))

(cort-deftest t3-agent/timeline-run-visibility
  '((:eq (t3-agent-tests--run-visibility "rolled_back" "2026-12-28T09:00:00Z" "turn_start") nil)
    (:eq (t3-agent-tests--run-visibility "queued" nil "queued_turn") nil)
    (:eq (t3-agent-tests--run-visibility "cancelled" nil "queued_turn") nil)
    (:eq (t3-agent-tests--run-visibility "cancelled" "2026-12-28T09:00:00Z" "queued_turn") t)
    (:eq (t3-agent-tests--run-visibility "running" "2026-12-28T09:00:00Z" "queued_turn") t)
    (:eq (t3-agent-tests--run-visibility "queued" nil "turn_start") t)))

(defun t3-agent-tests--interrupts (attempt &optional request)
  "Return what shows of a stopped ATTEMPT with a stop REQUEST in that status."
  (t3-agent-tests--visible
   (t3-agent-tests--timeline
    '("runs" ((id . "r") (ordinal . 1) (status . "running")))
    `("attempts" ((id . "a") (runId . "r") (rootNodeId . "n") (status . ,attempt)))
    (cons "visibleTurnItems"
          (append (when request
                    (list (t3-agent-tests--item "request" "run_interrupt_request" 'runId "r"
                                                'status request 'message "Stop")))
                  (list (t3-agent-tests--item "result" "run_interrupt_result" 'runId "r"
                                              'nodeId "n" 'message "Stopped")))))))

(cort-deftest t3-agent/timeline-superseded-interrupts
  '((:equal (t3-agent-tests--interrupts "superseded") nil)
    (:equal (car (last (t3-agent-tests--interrupts "superseded" "completed"))) "result")
    (:equal (t3-agent-tests--interrupts "interrupted") '("result"))))

(defun t3-agent-tests--order ()
  "Insert items out of order and return the resulting orders."
  (let ((timeline (t3-agent-tests--timeline
                   '("visibleTurnItems"
                     ((position . 0) (visibility . "inherited")
                      (item . ((id . "old") (type . "assistant_message") (ordinal . 9000) (text . "x"))))
                     ((position . 1) (visibility . "local")
                      (item . ((id . "b") (type . "assistant_message") (ordinal . 20) (text . "x"))))
                     ((position . 2) (visibility . "local")
                      (item . ((id . "d") (type . "assistant_message") (ordinal . 40) (text . "x"))))))))
    (cl-flet ((add (id ordinal)
                (t3-agent-timeline-apply-event
                 timeline `((type . "turn-item.updated")
                            (payload . ,(t3-agent-tests--message id ordinal "x"))))
                (t3-agent-timeline-ordered-ids timeline)))
      (list (add "c" 30) (add "a2" 20) (add "e" nil) (add "d" 5)
            (progn (t3-agent-timeline-apply-event
                    timeline '((type . "turn-item.removed") (payload . ((itemId . "c")))))
                   (t3-agent-timeline-ordered-ids timeline))))))

(cort-deftest t3-agent/timeline-order
  '((:equal (t3-agent-tests--order)
            '(("old" "b" "c" "d")
              ("old" "a2" "b" "c" "d")
              ("old" "a2" "b" "c" "d" "e")
              ("old" "d" "a2" "b" "c" "e")
              ("old" "d" "a2" "b" "e")))))

(defun t3-agent-tests--events ()
  "Apply domain events and return the state that they leave."
  (let ((timeline (t3-agent-tests--timeline '("thread" ((id . "t") (title . "Old"))))))
    (list
     (mapcar (lambda (event) (and (t3-agent-timeline-apply-event timeline event) t))
             '(((type . "thread.metadata-updated") (payload . ((id . "t") (title . "New"))))
               ((type . "thread.visit-recorded") (payload . ((lastVisitedAt . "now"))))
               ((type . "run.created") (payload . ((id . "r") (ordinal . 1) (status . "running"))))
               ((type . "run-attempt.created") (payload . ((id . "a") (runId . "r"))))
               ((type . "plan.updated") (payload . ((id . "p"))))
               ((type . "subagent.updated") (payload . ((subagent . ((id . "s"))))))
               ((type . "node.updated") (payload . ((id . "n"))))
               ((type . "provider-turn.updated") (payload . ((id . "v"))))))
     (t3-agent-timeline-thread timeline)
     (alist-get 'id (t3-agent-timeline-active-run timeline))
     (hash-table-keys (t3-agent-timeline-subagents timeline)))))

(cort-deftest t3-agent/timeline-events
  '((:equal (t3-agent-tests--events)
            '((t t t t t t nil nil)
              ((lastVisitedAt . "now") (id . "t") (title . "New")) "r" ("s")))))

(defun t3-agent-tests--released-message ()
  "Start a queued run whose message is only in the message list."
  (let ((timeline (t3-agent-tests--timeline
                   '("runs" ((id . "r") (ordinal . 2) (status . "queued") (userMessageId . "m")))
                   '("messages" ((id . "m") (text . "Next, the docs") (createdBy . "user"))))))
    (list (t3-agent-tests--visible timeline)
          (progn (t3-agent-timeline-apply-event
                  timeline '((type . "run.updated")
                             (payload . ((id . "r") (ordinal . 2) (status . "running")
                                         (startedAt . "2026-12-28T09:00:00Z") (userMessageId . "m")))))
                 (t3-agent-tests--visible timeline))
          (progn (t3-agent-timeline-apply-event
                  timeline `((type . "turn-item.updated")
                             (payload . ,(t3-agent-tests--item "real" "user_message" 'messageId "m"
                                                               'runId "r" 'text "Next, the docs"))))
                 (t3-agent-tests--visible timeline)))))

(cort-deftest t3-agent/timeline-released-message
  '((:equal (t3-agent-tests--released-message) '(nil ("message:m") ("real")))))

(defmacro t3-agent-tests--with-timeline (timeline value &rest body)
  "Bind TIMELINE to VALUE, draw it in a temporary buffer and run BODY there."
  (declare (indent 2))
  `(let ((,timeline ,value))
     (with-temp-buffer
       (setq buffer-invisibility-spec nil)
       (t3-agent-timeline-draw ,timeline)
       ,@body)))

(defun t3-agent-tests--shown ()
  "Return the text of the current buffer that is not hidden."
  (let ((position (point-min)) (parts nil))
    (while (< position (point-max))
      (let ((next (next-single-char-property-change position 'invisible)))
        (unless (invisible-p position)
          (push (buffer-substring-no-properties position next) parts))
        (setq position next)))
    (apply #'concat (nreverse parts))))

(defun t3-agent-tests--window ()
  "Draw 250 messages and return what shows at first and after more items."
  (t3-agent-tests--with-timeline timeline
      (t3-agent-tests--timeline
       (cons "visibleTurnItems"
             (cl-loop for n from 1 to 250
                      collect (t3-agent-tests--message (format "i%d" n) n (format "text-%d." n)))))
    (cl-flet ((look () (goto-char (point-min))
                (list (buffer-substring-no-properties (point) (pos-eol))
                      (progn (re-search-forward "text-\\([0-9]+\\)") (match-string 1)))))
      (list (look)
            (progn (t3-agent-timeline-apply-event
                    timeline `((type . "turn-item.updated")
                               (payload . ,(t3-agent-tests--message "i251" 251 "text-251."))))
                   (t3-agent-timeline-draw timeline)
                   (look))
            (progn (t3-agent-timeline-show-older timeline)
                   (append (look) (list (progn (t3-agent-timeline-show-older timeline)
                                               (car (cdr (look)))))))))))

(cort-deftest t3-agent/timeline-window
  '((:equal (t3-agent-tests--window)
            '(("[Show older items (150 hidden)]" "151")
              ("[Show older items (150 hidden)]" "151")
              ("[Show older items (50 hidden)]" "51" "1")))))

(defun t3-agent-tests--work ()
  "Return a timeline with a message, five work items and a message."
  (t3-agent-tests--timeline
   (list "visibleTurnItems"
         (t3-agent-tests--message "first" 1 "Start.")
         (t3-agent-tests--item "read" "dynamic_tool" 'toolName "Read" 'input '((path . "a.el")))
         (t3-agent-tests--item "search" "file_search" 'pattern "x")
         (t3-agent-tests--item "tests" "command_execution" 'input "make test" 'output "FAIL"
                               'exitCode 2)
         (t3-agent-tests--item "ls" "command_execution" 'input "ls" 'output "a\n\nb")
         (t3-agent-tests--item "plan" "todo_list"
                               'steps '(((text . "One") (status . "completed"))
                                        ((text . "Two") (status . "pending"))))
         (t3-agent-tests--message "last" nil "Finished."))))

(defun t3-agent-tests--group ()
  "Return the work of a turn folded, open, with an open item, and folded again."
  (t3-agent-tests--with-timeline timeline (t3-agent-tests--work)
    (cl-flet ((work () (let ((text (t3-agent-tests--shown)))
                         (string-match "Start\\.\n\n\\(\\(?:.\\|\n\\)*?\\)\nAssistant" text)
                         (split-string (match-string 1 text) "\n" t)))
              (fold (key folded)
                (t3-agent-timeline-set-folded timeline key folded)
                (t3-agent-timeline-draw timeline)))
      (list (work)
            (progn (fold "group:read" nil) (work))
            (progn (fold "item:ls" nil) (nthcdr 4 (work)))
            (progn (fold "group:read" t) (work))
            (seq-every-p #'symbolp buffer-invisibility-spec)))))

(cort-deftest t3-agent/timeline-group
  '((:equal (t3-agent-tests--group)
            '(("> Explored 2 files, ran 2 commands, updated the plan 1 time (1 failed)")
              ("v Explored 2 files, ran 2 commands, updated the plan 1 time (1 failed)"
               "  > Read" "  - Searched x" "  > x $ make test (exit 2)" "  > $ ls"
               "  > Updated the plan (1 of 2 done)")
              ("  v $ ls" "      a" "      " "      b" "  > Updated the plan (1 of 2 done)")
              ("> Explored 2 files, ran 2 commands, updated the plan 1 time (1 failed)")
              t))))

(defun t3-agent-tests--stream-text (texts)
  "Stream TEXTS into a message and return point, the text and marker state.
Point is on the last character of the first text."
  (t3-agent-tests--with-timeline timeline
      (t3-agent-tests--timeline
       (list "visibleTurnItems"
             (t3-agent-tests--message "a" 1 (car texts) 'streaming t 'status "running")
             (t3-agent-tests--message "b" 2 "After.")))
    (goto-char (point-min))
    (search-forward (car texts))
    (backward-char)
    (let ((character (char-after)) (changes nil))
      (add-hook 'after-change-functions
                (lambda (beg end length)
                  (unless (= 0 length (- end beg))
                    (push (list length (- end beg)) changes)))
                nil t)
      (dolist (text (cdr texts))
        (t3-agent-timeline-apply-event
         timeline `((type . "turn-item.updated")
                    (payload . ,(t3-agent-tests--message "a" 1 text 'streaming t
                                                         'status "running"))))
        (t3-agent-timeline-draw timeline))
      (list (eq character (char-after))
            (and (string-search (concat (car (last texts)) "\n\nAssistant") (buffer-string)) t)
            (seq-remove (lambda (change) (= (car change) (cadr change))) (nreverse changes))
            (mapcar (lambda (block)
                      (equal (t3-agent-timeline--block-text block)
                             (buffer-substring (t3-agent-timeline--block-beg block)
                                               (t3-agent-timeline--block-end block))))
                    t3-agent-timeline--drawn)))))

(cort-deftest t3-agent/timeline-streaming
  '((:equal (t3-agent-tests--stream-text '("Hello" "Hello wor" "Hello world, 日本"))
            '(t t ((0 4) (0 6)) (t t)))
    ;; A corrected text changes only where it differs.
    (:equal (nthcdr 1 (t3-agent-tests--stream-text '("one two" "one 2")))
            '(t ((3 0) (0 1)) (t t)))))

(defun t3-agent-tests--buttons (text)
  "Return the (LABEL . ACTION) of the buttons in the message TEXT."
  (with-temp-buffer
    (insert (t3-agent-timeline--format-text text))
    (goto-char (point-min))
    (let ((button (or (button-at (point)) (next-button (point)))) (result nil))
      (while button
        (push (cons (button-label button) (button-get button 't3-agent-action)) result)
        (setq button (next-button (button-end button))))
      (nreverse (mapcar (lambda (entry) (cons (substring-no-properties (car entry)) (cdr entry)))
                        result)))))

(cort-deftest t3-agent/timeline-links
  '((:equal (t3-agent-tests--buttons "See `src/a.rs:12-20`, b.el:3 and ファイルsrc/c.tsを。")
            '(("src/a.rs:12-20" visit "src/a.rs" 12) ("b.el:3" visit "b.el" 3)
              ("src/c.ts" visit "src/c.ts" nil)))
    (:equal (t3-agent-tests--buttons "At https://example.test/a/b.html. Not and/or, 1.2 or e.g. this.")
            '(("https://example.test/a/b.html")))
    (:equal (t3-agent-tests--buttons "/abs/x.py.") '(("/abs/x.py" visit "/abs/x.py" nil)))))

(defun t3-agent-tests--markdown (text)
  "Return the message TEXT as the timeline shows it, without properties."
  (substring-no-properties (t3-agent-timeline--format-text text)))

(defun t3-agent-tests--spans (text)
  "Return the (TEXT . FACE) of the parts of the message TEXT that have a face."
  (let ((shown (t3-agent-timeline--format-text text)) (position 0) (spans nil))
    (while (< position (length shown))
      (let ((next (next-single-property-change position 'face shown (length shown))))
        (when-let* ((face (get-text-property position 'face shown)))
          (push (cons (substring-no-properties shown position next) face) spans))
        (setq position next)))
    (nreverse spans)))

(cort-deftest t3-agent/markdown-headings
  '((:equal (t3-agent-tests--spans "# 見出し\n## Two ##\n### Three\n#### C#\n#tag")
            '(("見出し" . t3-agent-h1) ("Two" . t3-agent-h2) ("Three" . t3-agent-h3)
              ("C#" . t3-agent-h3)))
    (:equal (t3-agent-tests--markdown "# A\n#tag\n #\n") "A\n#tag\n #\n")
    (:equal (t3-agent-tests--spans "## The `x` **y**")
            '(("The " . t3-agent-h2) ("x" t3-agent-code t3-agent-h2) (" " . t3-agent-h2)
              ("y" t3-agent-strong t3-agent-h2)))))

(cort-deftest t3-agent/markdown-inline
  '((:equal (t3-agent-tests--spans "これは**太字**と*斜体*と`code`です。- **ファイル**: x")
            '(("太字" . t3-agent-strong) ("斜体" . t3-agent-emphasis) ("code" . t3-agent-code)
              ("ファイル" . t3-agent-strong)))
    (:equal (t3-agent-tests--markdown "これは**太字**と*斜体*と`code`です。- **ファイル**: x")
            "これは太字と斜体とcodeです。- ファイル: x")
    ;; Emphasis nests.
    (:equal (t3-agent-tests--spans "**a *b*** ***c*** **`d`**")
            '(("a " . t3-agent-strong) ("b" t3-agent-emphasis t3-agent-strong)
              ("c" t3-agent-emphasis t3-agent-strong) ("d" t3-agent-code t3-agent-strong)))
    ;; Asterisks that mark nothing stay.
    (:equal (seq-remove (lambda (text) (equal (t3-agent-tests--markdown text) text))
                        '("* item" "2 * 3 * 4" "a*b*c" "**/*.el and **/*.rs" "src/**/x and test/**/y"
                          "**open" "*open" "****" "`open" "f(*args, **kwargs)" "a[0](b)" "[x] done"
                          "[label](javascript:alert)" "[label](file://host/x.el"))
            nil)
    ;; Code keeps its asterisks, and longer fences hold backticks.
    (:equal (t3-agent-tests--markdown "`**a**` `` b`c `` **x `**` y**") "**a** b`c x ** y")
    (:equal (t3-agent-tests--markdown "\\*a\\* \\[b\\]") "*a* [b]")))

;; The time for a long line does not grow with the square of its length.
(cort-deftest t3-agent/markdown-long-lines
  '((:equal (seq-remove (lambda (mark)
                          (let ((calls 0)
                                (end (symbol-function 't3-agent-timeline--emphasis-end)))
                            (cl-letf (((symbol-function 't3-agent-timeline--emphasis-end)
                                       (lambda (width) (cl-incf calls) (funcall end width))))
                              (t3-agent-timeline--inline (apply #'concat (make-list 500 mark))))
                            (< calls 10)))
                        '("*a " "**a *b " "a*b " "[*a]("))
            nil)))

(defun t3-agent-tests--links (text)
  "Return the (LABEL HELP . ACTION) of the buttons in the message TEXT."
  (with-temp-buffer
    (insert (t3-agent-timeline--format-text text))
    (let ((position (point-min)) (links nil))
      (while (< position (point-max))
        (if-let* ((button (button-at position)))
            (progn
              (push (cons (substring-no-properties (button-label button))
                          (cons (button-get button 'help-echo)
                                (button-get button 't3-agent-action)))
                    links)
              (setq position (button-end button)))
          (cl-incf position)))
      (nreverse links))))

(cort-deftest t3-agent/markdown-links
  '((:equal (t3-agent-tests--links "See [the docs](https://example.test/a_(b)?q=1), https://x.test/c.")
            '(("the docs" "https://example.test/a_(b)?q=1") ("https://x.test/c" "Open this link")))
    (:equal (t3-agent-tests--markdown "See [the docs](https://example.test/a_(b)?q=1).")
            "See the docs.")
    (:equal (t3-agent-tests--links (concat "[demo](file:///abs/demo.gif) [b.el](file:///abs/b.el#L10)"
                                           "[`c`](file:///abs/c.el#L10-L20) [d](src/d.rs:7)"
                                           " [e](file:///abs/%E6%97%A5%20x)"))
            '(("demo" "/abs/demo.gif" visit "/abs/demo.gif" nil)
              ("b.el" "/abs/b.el:10" visit "/abs/b.el" 10)
              ("c" "/abs/c.el:10" visit "/abs/c.el" 10)
              ("d" "src/d.rs:7" visit "src/d.rs" 7)
              ("e" "/abs/日 x" visit "/abs/日 x" nil)))
    (:equal (t3-agent-tests--links "[Audit](t3-thread://v2/env/thread:a%3Ab)")
            '(("Audit" "t3-thread://v2/env/thread:a%3Ab"
               open-thread-link "t3-thread://v2/env/thread:a%3Ab")))
    ;; A URL opens in the browser.
    (:equal (let ((opened nil))
              (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
                (with-temp-buffer
                  (insert (t3-agent-timeline--format-text "[a](https://a.test/) https://b.test/x"))
                  (push-button 1)
                  (push-button (1- (point-max)))))
              opened)
            '("https://b.test/x" "https://a.test/"))))

(defun t3-agent-tests--follow-link (text)
  "Press the link in the message TEXT in a thread and return what happens."
  (t3-agent-tests--with-thread dir
    (let ((inhibit-read-only t) (opened nil))
      (goto-char (point-max))
      (let ((start (point)))
        (insert (t3-agent-timeline--format-text text))
        (cl-letf (((symbol-function 't3-agent-thread-open) (lambda (&rest arguments) arguments))
                  ((symbol-function 'find-file-other-window) (lambda (file) (setq opened file))))
          (condition-case err
              (progn (goto-char start) (push-button)
                     (or opened (t3-agent-thread--linked-id
                                 (nth 1 (button-get (button-at start) 't3-agent-action)))))
            (user-error (error-message-string err))))))))

(cort-deftest t3-agent/markdown-link-targets
  '((:equal (t3-agent-tests--follow-link "[x](t3-thread://v2/env/thread-ready)") "thread-ready")
    (:equal (t3-agent-tests--follow-link "[x](t3-thread://v2/env/thread%2Dready)") "thread-ready")
    (:equal (t3-agent-tests--follow-link "[x](t3-thread://v2/env/other)")
            "The thread list of local does not have this thread")
    ;; A link names no host to connect to, not even in escaped form.
    (:string-match-p "\\`Refusing remote file syntax"
                     (t3-agent-tests--follow-link "[x](file:///ssh:evil:/etc/passwd)"))
    (:string-match-p "\\`Refusing remote file syntax"
                     (t3-agent-tests--follow-link "[x](file:///ssh%3Aevil%3A/etc/passwd#L3)"))
    (:string-match-p "\\`Refusing remote file syntax"
                     (t3-agent-tests--follow-link "[x](file:////ssh%3Aevil%3A/etc/passwd)"))))

(defun t3-agent-tests--code-faces (text)
  "Return the text, header face and code faces of the code block TEXT.
Also return the prefix of its last line."
  (let* ((shown (t3-agent-timeline--format-text text))
         (body (1+ (string-search "\n" shown)))
         (faces nil))
    (dotimes (n (- (length shown) body))
      (cl-pushnew (get-text-property (+ body n) 'face shown) faces :test #'equal))
    (list (substring-no-properties shown) (get-text-property 0 'face shown)
          (nreverse faces) (get-text-property (1- (length shown)) 'line-prefix shown))))

(cort-deftest t3-agent/markdown-code-blocks
  '((:equal (t3-agent-tests--code-faces "```elisp\n(defun f ()\n  \"**x** `y`\")\n```")
            '("elisp\n(defun f ()\n  \"**x** `y`\")" t3-agent-dim
              (nil font-lock-keyword-face font-lock-function-name-face font-lock-doc-face) "  "))
    ;; No mode, no language and an unfinished block all have the face of code.
    (:equal (t3-agent-tests--code-faces "```no-such-language\n*a* src/b.el:3\n```")
            '("no-such-language\n*a* src/b.el:3" t3-agent-dim (t3-agent-code) "  "))
    (:equal (t3-agent-tests--code-faces "~~~\n```\n~~~")
            '("----\n```" t3-agent-dim (t3-agent-code) "  "))
    (:equal (t3-agent-tests--code-faces "```elisp\n(defun f ()")
            '("elisp\n(defun f ()" t3-agent-dim (t3-agent-code) "  "))
    (:equal (t3-agent-tests--markdown "- a\n  ```sh\n  ls\n    x\n  ```\n**b**\n```\n```")
            "- a\nsh\nls\n  x\nb\n----")
    (:equal (t3-agent-tests--links "```\nsrc/b.el:3 https://x.test [a](https://y.test)\n```") nil)
    ;; A message cannot choose which function runs.
    (:equal (mapcar #'t3-agent-timeline--code-mode '("elisp" "kill-emacs" "org" "")) 
            '(emacs-lisp-mode nil nil nil))
    ;; A mode that fails leaves the plain code.
    (:equal (cl-letf (((symbol-function 'emacs-lisp-mode) (lambda () (error "Broken"))))
              (nth 2 (t3-agent-tests--code-faces "```elisp\n(broken)\n```")))
            '(t3-agent-code))))

(cort-deftest t3-agent/markdown-tables
  '((:equal (t3-agent-tests--markdown
             "前\n| 列 A | B |\n|:--|--:|\n| 日本語 | `x` |\n| a \\| b | **12345** |\n\n後")
            (concat "前\n"
                    "| 列 A   |     B |\n"
                    "|--------+-------|\n"
                    "| 日本語 |     x |\n"
                    "| a | b  | 12345 |\n"
                    "\n後"))
    (:equal (seq-uniq (mapcar #'string-width
                              (split-string (t3-agent-tests--markdown
                                             "|見出し|x|\n|-|-|\n|a|日本|\n|[l](https://a.test)|c|d|")
                                            "\n")))
            '(23))
    (:equal (seq-take (t3-agent-tests--spans "|a|\n|-|\n|b|") 4)
            '(("|" . t3-agent-dim) ("a" . t3-agent-strong) ("|" . t3-agent-dim)
              ("|-----|" . t3-agent-dim)))
    ;; A pipe alone makes no table.
    (:equal (t3-agent-tests--markdown "a | b\n---\nc || d") "a | b\n---\nc || d")))

(cort-deftest t3-agent/markdown-quotes
  '((:equal (t3-agent-tests--spans "> 注意 **b**\n>> deep\n\nx")
            '(("| " . t3-agent-dim) ("注意 " . t3-agent-quote-1)
              ("b" t3-agent-strong t3-agent-quote-1) ("| " . t3-agent-dim)
              ("| " t3-agent-dim t3-agent-quote-1) ("deep" t3-agent-quote-2 t3-agent-quote-1)))
    (:equal (t3-agent-tests--markdown "> a\n>\n> ```\n> b\n> ```\nc")
            "| a\n| \n| ----\n| b\nc")
    (:equal (t3-agent-tests--markdown (concat (make-string 5000 ?>) " x"))
            (concat "| | | | " (make-string 4996 ?>) " x"))))

(defun t3-agent-tests--band-time (&rest fields)
  "Return the band of a message with FIELDS and where its time goes."
  (cl-letf (((symbol-function 't3-agent--clock) (lambda (time) (if time "06:15" ""))))
    (let* ((timeline (t3-agent-tests--timeline
                      '("runs" ((id . "r") (modelSelection . ((model . "opus")))))))
           (text (t3-agent-timeline--draw-item
                  timeline (apply #'t3-agent-tests--message "a" 1 "x" 'runId "r" fields)))
           (band (substring text 0 (1+ (string-search "\n" text))))
           (stretch (next-single-property-change 0 'display band)))
      (list (substring-no-properties band)
            (and stretch (get-text-property stretch 'display band))
            (seq-every-p (lambda (n) (memq 't3-agent-heading
                                           (ensure-list (get-text-property n 'face band))))
                         (number-sequence 0 (1- (length band))))))))

(cort-deftest t3-agent/timeline-band
  '((:equal (mapcar (lambda (part) (and part t))
                    (nthcdr 2 (t3-agent-tests--band-time 'startedAt "now")))
            '(t))
    (:equal (seq-take (t3-agent-tests--band-time 'startedAt "now" 'streaming t) 2)
            '("Assistant  opus  writing...  06:15\n" (space :align-to (- right 6))))
    (:equal (seq-take (t3-agent-tests--band-time) 2) '("Assistant  opus\n" nil))))

(cort-deftest t3-agent/timeline-diff-text
  '((:equal (t3-agent-timeline--diff-text '((fileName . "a.el") (diffStr . "@@ -1 +1 @@\n-a\n+b\n")))
            "--- a/a.el\n+++ b/a.el\n@@ -1 +1 @@\n-a\n+b\n")
    (:equal (t3-agent-timeline--diff-text '((fileName . "a.el") (oldStr . "x") (newStr . "y")))
            "--- a/a.el\n+++ b/a.el\n@@ -1,1 +1,1 @@\n-x\n+y\n")
    (:eq (t3-agent-timeline--diff-text '((fileName . "a.el"))) nil)
    ;; Names never start with a slash, and are relative inside of the project.
    (:equal (mapcar (lambda (name)
                      (car (split-string (t3-agent-timeline--diff-text
                                          `((fileName . ,name) (diffStr . "@@ -1 +1 @@\n-a\n+b\n"))
                                          "/work")
                                         "\n")))
                    '("/work/src/a.el" "/other/a.el" "a.el"))
            '("--- a/src/a.el" "--- a/other/a.el" "--- a/a.el"))
    (:equal (t3-agent-timeline--diff-text
             '((fileName . "x") (diffStr . "--- a//work/x\n+++ b//work/x\n@@ -1 +1 @@\n--- a//work/x\n+b\n"))
             "/work")
            "--- a/x\n+++ b/x\n@@ -1 +1 @@\n--- a//work/x\n+b\n")
    (:equal (t3-agent-timeline--diff-text
             '((fileName . "x") (diffStr . "--- /dev/null\n+++ b/x\n@@ -0,0 +1 @@\n+b\n")) "/work")
            "--- /dev/null\n+++ b/x\n@@ -0,0 +1 @@\n+b\n")
    ;; A message in place of the diff gets no header.
    (:equal (t3-agent-timeline--diff-text '((fileName . "x") (diffStr . "target not found")))
            "target not found")
    (:equal (mapcar (lambda (diff) (and (t3-agent-timeline--diff-error-p `((diffStr . ,diff))) t))
                    '("target not found" "failed:\n- edit 1" "@@ -1 +1 @@\n-a\n+b" "+a\n-b\n"
                      "diff --git a/x b/y\nrename to y" nil))
            '(t t nil nil nil nil))))

(defun t3-agent-tests--pending (&rest fields)
  "Tell whether a pending live request changed by FIELDS can be answered."
  (let ((request (copy-alist '((id . "r") (kind . "command") (status . "pending")
                               (responseCapability . ((type . "live")))))))
    (while fields
      (setf (alist-get (pop fields) request) (pop fields)))
    (and (t3-agent-timeline-pending-requests
          (t3-agent-tests--timeline (list "runtimeRequests" request)))
         t)))

(cort-deftest t3-agent/timeline-pending-requests
  '((:eq (t3-agent-tests--pending) t)
    (:eq (t3-agent-tests--pending 'kind "user_input" 'responseCapability '((type . "message"))) t)
    (:eq (t3-agent-tests--pending 'kind "auth_refresh") nil)
    (:eq (t3-agent-tests--pending 'kind "dynamic_tool_call") nil)
    (:eq (t3-agent-tests--pending 'status "resolved") nil)
    (:eq (t3-agent-tests--pending 'responseCapability '((type . "not_resumable"))) nil)))

(defun t3-agent-tests--resolved-requests ()
  "Return what shows of an answered question and a decided approval."
  (t3-agent-tests--with-timeline timeline
      (t3-agent-tests--timeline
       '("runtimeRequests"
         ((id . "q") (kind . "user_input") (status . "resolved")
          (answers . ((scope . ("web" "cli")) (ttl . "24h"))))
         ((id . "x") (kind . "user_input") (status . "expired"))
         ((id . "a") (kind . "command") (status . "resolved") (decision . "accept")))
       (list "visibleTurnItems"
             (t3-agent-tests--item "iq" "user_input_request" 'requestId "q"
                                   'questions '(((question . "Which?"))))
             (t3-agent-tests--item "ix" "user_input_request" 'requestId "x"
                                   'questions '(((question . "When?"))))
             (t3-agent-tests--item "ia" "approval_request" 'requestId "a")))
    (split-string (t3-agent-tests--shown) "\n" t)))

(cort-deftest t3-agent/timeline-resolved-requests
  '((:equal (t3-agent-tests--resolved-requests)
            '("- Answered: web, cli; 24h" "- Not answered: When?"))))

(defun t3-agent-tests--other-items ()
  "Return the lines for errors, notices and types that are not known."
  (t3-agent-tests--with-timeline timeline
      (t3-agent-tests--timeline
       (list "visibleTurnItems"
             (t3-agent-tests--item "e" "error" 'failure '((message . "Overloaded")))
             (t3-agent-tests--item "n" "system_notice" 'message "MCP is off")
             (t3-agent-tests--item "u" "brand_new_type")
             (t3-agent-tests--item "c" "checkpoint" 'files nil)
             (t3-agent-tests--item "f" "checkpoint"
                                   'files '(((path . "a.el") (additions . 2) (deletions . 1))))))
    (split-string (t3-agent-tests--shown) "\n" t)))

(cort-deftest t3-agent/timeline-other-items
  '((:equal (t3-agent-tests--other-items)
            '("x Overloaded" "! MCP is off" "- Brand New Type" "> Changed 1 file +2 -1"))))


;;; Thread buffer

(defmacro t3-agent-tests--with-thread (dir &rest body)
  "Open the fixture thread on the stand-ins of DIR and run BODY in it."
  (declare (indent 1))
  `(t3-agent-tests--with-fake ,dir
     (with-current-buffer (t3-agent-thread-open "local" "thread-input")
       (t3-agent-tests--wait (lambda () (eq t3-agent-thread--state 'live)))
       (t3-agent-tests--wait
        (lambda () (eq (t3-agent--shell-state (t3-agent-tests--shell)) 'live)))
       (t3-agent-thread--draw)
       ,@body)))

(defun t3-agent-tests--thread-event (dir type payload)
  "Append the event TYPE with PAYLOAD to the open thread in DIR."
  (t3-agent-tests--append dir "thread.ndjson"
                          `((Type . "event") (ThreadId . "thread-input") (Sequence . 201)
                            (Event . ((id . "event") (threadId . "thread-input") (type . ,type)
                                      (payload . ,payload))))))

(defun t3-agent-tests--thread-overview ()
  "Return the name, header, calls and shown lines of the thread buffer."
  (t3-agent-tests--with-thread dir
    (list (buffer-name)
          (and (string-match-p
                "\\` Align OAuth session expiry | Approval | claude-opus-5-6 | c:compose"
                (t3-agent-tests--at-width 120 (t3-agent-thread--header)))
               t)
          (seq-find (lambda (line) (string-prefix-p "thread" line))
                    (t3-agent-tests--lines dir "calls"))
          (seq-remove (lambda (line) (string-match-p "\\`\\(?:User\\|Assistant\\|Agent\\|  \\)" line))
                      (split-string (t3-agent-tests--shown) "\n" t)))))

(cort-deftest t3-agent/thread-overview
  '((:equal (t3-agent-tests--thread-overview)
            '("*t3: Align OAuth session expiry*" t
              "thread follow-events --thread-id thread-input --omit-collections turnItems nodes"
              ("Fix the session expiry, please."
               "> Explored 1 file, edited 1 file, ran 1 command, thought 1 time"
               "セッションの期限を直しました。See src/session.rs:41 for the change."
               "> Subagent: Investigate the parser (completed) [Open subagent thread]"
               "Ask the user about the scope."
               "Queued: Then update the changelog."
               "Input needed"
               "1. Scope: Which sessions should expire? (choose 2 or more)"
               "2. TTL: How long should a session live?"
               "[a] Respond"
               "Approval needed  command"
               "Run `rm -rf target`"
               "Reason: Free disk space"
               "[Accept] [Accept for session] [Decline]  a: respond")))))

(defun t3-agent-tests--fitted (width title &optional error servers)
  "Return the width and the text of the header of a thread called TITLE.
The window is WIDTH columns wide.  ERROR is why the thread stopped.
SERVERS overrides `t3-agent-servers' when non-nil."
  (t3-agent-tests--with-thread dir
    (let ((t3-agent-servers (or servers t3-agent-servers)))
      (t3-agent-tests--at-width width
        (setq t3-agent-thread--title title)
        (when error
          (setq t3-agent-thread--state 'failed t3-agent-thread--error error))
        (let ((header (substring-no-properties (t3-agent-thread--header))))
          (list (<= (string-width (string-replace "%%" "%" header)) width) header))))))

(cort-deftest t3-agent/thread-header-fits
  '((:equal (t3-agent-tests--fitted 98 "とても長い日本語のタイトルと 100% English のタイトル")
            (list t (concat " とても長い日本語のタ... | Approval | claude-opus-5-6"
                            " | c:compose a:answer s:stop TAB:fold ?:help")))
    (:equal (t3-agent-tests--fitted 98 "100% long long long title")
            (list t (concat " 100%% long long long t... | Approval | claude-opus-5-6"
                            " | c:compose a:answer s:stop TAB:fold ?:help")))
    ;; A narrow window drops the hints that matter least.
    (:equal (t3-agent-tests--fitted 70 "とても長い日本語のタイトル")
            '(t " とても長い日本語... | Approval | claude-opus-5-6 | c:compose a:answer"))
    ;; Multi-server setup prefixes the server name.
    (:string-match-p "\\` \\[local\\] Title | "
                     (cadr (t3-agent-tests--fitted 98 "Title" nil
                                                   '((:name "local") (:name "build-box")))))
    (:equal (car (t3-agent-tests--fitted 98 "Title" (make-string 300 ?e))) t)))

(cort-deftest t3-agent/thread-hints
  '((:equal (with-temp-buffer
              (setq t3-agent-thread--timeline (t3-agent-tests--timeline))
              (mapcar #'substring-no-properties (t3-agent-thread--hints)))
            '("c:compose" "TAB:fold" "?:help"))
    (:equal (get-text-property 0 'face (t3-agent--key-hint "c" "compose")) 'help-key-binding)))

(cort-deftest t3-agent/buffer-names
  '((:equal (t3-agent-thread--buffer-name "Short 50%") "*t3: Short 50%*")
    (:equal (t3-agent-thread--buffer-name "とても長い日本語のタイトルを持つスレッドの名前")
            "*t3: とても長い日本語のタイトルを持つ...*")
    (:equal (t3-agent-tests--with-fake dir
              (let ((title (make-string 60 ?a)))
                (list (buffer-name (t3-agent-compose-open "local" "thread-ready" title))
                      (buffer-name (t3-agent-compose-open "local" "thread-done" title)))))
            (let ((title (concat (make-string 33 ?a) "...")))
              (list (format "*t3 compose: %s*" title) (format "*t3 compose: %s*<2>" title))))))

(defun t3-agent-tests--load-output ()
  "Open a command whose output was left out and return what then shows."
  (t3-agent-tests--with-thread dir
    (t3-agent-thread-toggle-all-sections)
    (goto-char (point-min))
    (search-forward "$ cargo test")
    (let ((before (and (string-search "running 12 tests" (buffer-string)) t)))
      (t3-agent-thread-toggle-section)
      (t3-agent-tests--wait (lambda () (string-search "running 12 tests" (t3-agent-tests--shown))))
      (list before
            (buffer-substring-no-properties (pos-bol) (pos-eol))
            (seq-count (lambda (line)
                         (equal line (concat "thread get-turn-item --thread-id thread-input"
                                             " --item-id item-command")))
                       (progn (t3-agent-thread-toggle-section)
                              (t3-agent-thread-toggle-section)
                              (t3-agent-tests--lines dir "calls")))))))

(cort-deftest t3-agent/thread-load-output
  '((:equal (t3-agent-tests--load-output) '(nil "  v $ cargo test session" 1))))

(defun t3-agent-tests--load-nothing ()
  "Load an item that the server no longer has.
Return the message and whether the item can be loaded again."
  (t3-agent-tests--with-thread dir
    (write-region "{\"Result\":{\"item\":null}}" nil (concat dir "turn-item.json") nil 'silent)
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest arguments) (push (apply #'format format arguments) messages))))
        (t3-agent-thread--load-item "item-command")
        (t3-agent-tests--wait (lambda () messages)))
      (list messages
            (hash-table-count (t3-agent-timeline-loading t3-agent-thread--timeline))
            (and (string-search "[Load full output]" (buffer-string)) t)
            (and (string-search "[Loading...]" (buffer-string)) t)))))

(cort-deftest t3-agent/thread-load-nothing
  '((:equal (t3-agent-tests--load-nothing) '(("T3 Code: Turn item is unavailable") 0 t nil))))

(defun t3-agent-tests--diff ()
  "Show the diff of a file change and return its buffer's state."
  (t3-agent-tests--with-thread dir
    (goto-char (point-min))
    (search-forward "[View diff]")
    (backward-char)
    (push-button)
    (with-current-buffer "*t3 diff: src/session.rs*"
      (list major-mode buffer-read-only (and (string-search "+    7200" (buffer-string)) t)
            (buffer-substring-no-properties (point-min) (progn (goto-char (point-min))
                                                               (forward-line 2)
                                                               (point)))
            default-directory (key-binding "q") diff-font-lock-syntax
            (substring-no-properties (t3-agent-timeline--diff-header))))))

(cort-deftest t3-agent/thread-diff
  '((:equal (t3-agent-tests--diff)
            '(t3-agent-diff-mode t t "--- a/src/session.rs\n+++ b/src/session.rs\n"
                                 "/home/dev/ghq/github.com/example/alpha/" quit-window hunk-only
                                 " src/session.rs | q: close"))))

(defun t3-agent-tests--failed-diff (diff)
  "Show the DIFF of a change that failed and return the state of its buffer."
  (t3-agent-tests--with-fake dir
    (save-window-excursion
      (let ((item `((fileName . "a.el") (status . "failed") (diffStr . ,diff))))
        (with-current-buffer
            (progn (t3-agent-timeline-show-diff "a.el" (t3-agent-timeline--diff-text item) nil t
                                                (t3-agent-timeline--diff-error-p item))
                   "*t3 diff: a.el*")
          (font-lock-ensure)
          (list (buffer-string) (and (equal (get-text-property 1 'face) 't3-agent-failed) t)
                (substring-no-properties (t3-agent-timeline--diff-header))))))))

(cort-deftest t3-agent/diff-of-failed-change
  '((:equal (t3-agent-tests--failed-diff "fix these:\n- edit 1: no target")
            '("fix these:\n- edit 1: no target\n" t " a.el | Failed | q: close"))
    ;; A change that was not made still has a diff to look at.
    (:equal (cdr (t3-agent-tests--failed-diff "@@ -1 +1 @@\n-a\n+b\n"))
            '(nil " a.el | Failed | q: close"))))

(defun t3-agent-tests--open-subagent ()
  "Open the thread of a subagent and return its id and name."
  (t3-agent-tests--with-thread dir
    (goto-char (point-min))
    (search-forward "Subagent:")
    (t3-agent-thread-activate-at-point)
    (with-current-buffer (window-buffer (selected-window))
      (list t3-agent-thread--id (buffer-name)))))

(cort-deftest t3-agent/thread-open-subagent
  '((:equal (t3-agent-tests--open-subagent) '("thread-child" "*t3: Investigate the parser*"))))

(defun t3-agent-tests--thread-stream ()
  "Stream a message into the thread and return where it shows."
  (t3-agent-tests--with-thread dir
    (goto-char (point-min))
    (search-forward "session expiry")
    (let ((point (point)))
      (dolist (text '("Working" "Working on it."))
        (t3-agent-tests--thread-event
         dir "turn-item.updated"
         `((id . "item-live") (threadId . "thread-input") (type . "assistant_message")
           (runId . "run-3") (nodeId . :null) (ordinal . 3030) (status . "running")
           (messageId . "message-live") (text . ,text) (streaming . t))))
      (t3-agent-tests--wait (lambda () (string-search "Working on it." (buffer-string))))
      (list (= point (point)) t3-agent-thread--sequence
            (and (string-match-p "writing\\.\\.\\.\nWorking on it\\.\n\nQueued" (buffer-string)) t)))))

(cort-deftest t3-agent/thread-stream
  '((:equal (t3-agent-tests--thread-stream) '(t 201 t))))

(defun t3-agent-tests--thread-reconnect ()
  "Reconnect and reload the thread and return its subscriptions."
  (t3-agent-tests--with-thread dir
    (t3-agent-tests--write dir "thread-resume.ndjson"
                           '((Type . "connected") (ServerVersion . "0.1.17") (AfterSequence . 200))
                           '((Type . "synchronized") (Sequence . 200)))
    (revert-buffer)
    (t3-agent-tests--wait (lambda () (eq t3-agent-thread--state 'live)))
    (let ((kept (and (string-search "Subagent" (buffer-string)) t)))
      (t3-agent-thread-reload)
      (t3-agent-tests--wait (lambda () (eq t3-agent-thread--state 'live)))
      (list kept
            (mapcar (lambda (line) (string-search "--after-sequence 200" line))
                    (seq-filter (lambda (line) (string-prefix-p "thread follow" line))
                                (t3-agent-tests--lines dir "calls")))))))

(cort-deftest t3-agent/thread-reconnect
  '((:equal (mapcar (lambda (value) (if (listp value) (mapcar #'numberp value) value))
                    (t3-agent-tests--thread-reconnect))
            '(t (nil t nil)))))

(defun t3-agent-tests--kill-thread ()
  "Kill the thread buffer and return whether its process and timer are gone."
  (t3-agent-tests--with-thread dir
    (let ((process (t3-agent--stream-process t3-agent-thread--stream))
          (clock t3-agent-thread--clock))
      (list (process-live-p process) (and (memq clock timer-list) t)
            (progn (kill-buffer) (process-live-p process))
            (memq clock timer-list)
            (hash-table-count t3-agent--shells)))))

(cort-deftest t3-agent/thread-kill
  '((:equal (let ((state (t3-agent-tests--kill-thread))) (cons (and (car state) t) (cdr state)))
            '(t t nil nil 0))))

(defun t3-agent-tests--visits (auto)
  "Return the visits when a run ends in a shown thread, with AUTO visits.
There is an operate token, and the clock here is behind the server's."
  (t3-agent-tests--with-fake dir
    (cl-letf ((t3-agent-auto-visit auto)
              ((symbol-function 't3-agent--now) (lambda () "2026-12-28T09:00:00.000Z")))
      (write-region "mine" nil (t3-agent--token-path '(:name "local") 'operate) nil 'silent)
      (with-current-buffer (t3-agent-thread-open "local" "thread-input")
        (t3-agent-tests--wait (lambda () (eq t3-agent-thread--state 'live)))
        (when auto
          (t3-agent-tests--wait (lambda () (t3-agent-tests--stdin dir "thread.visit"))))
        (dotimes (_ 2)
          (t3-agent-tests--thread-event
           dir "run.updated" '((id . "run-3") (ordinal . 3) (status . "completed")
                               (completedAt . "2026-12-28T10:10:00.000Z"))))
        (t3-agent-tests--wait (lambda () (null (t3-agent-timeline-active-run
                                                t3-agent-thread--timeline))))
        (if auto
            (t3-agent-tests--wait
             (lambda () (= 2 (length (t3-agent-tests--stdin dir "thread.visit")))))
          (accept-process-output nil 0.2))
        (list (t3-agent-tests--stdin dir "thread.visit")
              (t3-agent-tests--lines dir "t3-calls"))))))

(cort-deftest t3-agent/thread-visit
  '((:equal (t3-agent-tests--visits t)
            '((((threadId . "thread-input") (visitedAt . "2026-12-28T09:00:00.000Z") (opened . t))
               ((threadId . "thread-input") (visitedAt . "2026-12-28T10:10:00.000Z")))
              nil))
    (:equal (t3-agent-tests--visits nil) '(nil nil))))

(defun t3-agent-tests--auto-visit (setup &optional server)
  "Open a thread on SERVER and visit it again without opening it.
Call SETUP with the directory before.  Return the visits, their tokens, the t3 calls and the messages."
  (t3-agent-tests--with-fake dir
    (let ((t3-agent-auto-visit t)
          (t3-agent-servers (list (or server '(:name "local"))))
          (messages nil))
      (funcall setup dir)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest arguments) (push (apply #'format format arguments) messages))))
        (with-current-buffer (t3-agent-thread-open "local" "thread-input")
          (t3-agent-tests--wait (lambda () (eq t3-agent-thread--state 'live)))
          (when (t3-agent--saved-operate-token (t3-agent--server "local"))
            (t3-agent-tests--wait (lambda () (t3-agent-tests--stdin dir "thread.visit"))))
          (ignore-errors
            (vow-wait (t3-agent--visit (t3-agent--server "local") "thread-input" nil nil t) 10))
          (accept-process-output nil 0.3)))
      (list (mapcar (lambda (payload) (alist-get 'opened payload))
                    (t3-agent-tests--stdin dir "thread.visit"))
            (seq-filter (lambda (line) (string-prefix-p "thread.visit" line))
                        (t3-agent-tests--lines dir "tokens"))
            (t3-agent-tests--lines dir "t3-calls")
            messages))))

(defun t3-agent-tests--save-operate-token (_)
  "Save an operate token for the local server."
  (write-region "token-0" nil (t3-agent--token-path '(:name "local") 'operate) nil 'silent))

(cort-deftest t3-agent/auto-visit-never-issues-a-token
  '((:equal (t3-agent-tests--auto-visit #'ignore) '(nil nil nil nil))
    (:equal (t3-agent-tests--auto-visit
             (lambda (_)
               (write-region " \n" nil (t3-agent--token-path '(:name "local") 'operate) nil 'silent)))
            '(nil nil nil nil))
    (:equal (t3-agent-tests--auto-visit
             #'ignore '(:name "local" :operate-token-file "/no/such/file"))
            '(nil nil nil nil))
    (:equal (t3-agent-tests--auto-visit #'t3-agent-tests--save-operate-token)
            '((t nil) ("thread.visit token-0" "thread.visit token-0") nil nil))
    ;; An expired token is not renewed, and that is no error.
    (:equal (t3-agent-tests--auto-visit
             (lambda (dir)
               (t3-agent-tests--save-operate-token dir)
               (write-region "token-0\n" nil (concat dir "rejected-tokens") nil 'silent)))
            '((t nil) ("thread.visit token-0" "thread.visit token-0") nil nil))))

(defun t3-agent-tests--respond (request answers)
  "Answer REQUEST in the thread with ANSWERS; return the call and its input."
  (t3-agent-tests--with-thread dir
    (goto-char (point-min))
    (search-forward (if (equal request "request-question") "Input needed" "Approval needed"))
    (t3-agent-tests--answering answers
      (t3-agent-thread-respond))
    (list (replace-regexp-in-string
           " --token .*" ""
           (t3-agent-tests--wait
            (lambda () (seq-find (lambda (line) (string-prefix-p "request" line))
                                 (t3-agent-tests--lines dir "calls")))))
          (t3-agent-tests--wait
           (lambda () (seq-find (lambda (line) (string-prefix-p "request" line))
                                (t3-agent-tests--lines dir "tokens"))))
          (if (string-search "/dev/stdin" (car (last (t3-agent-tests--lines dir "calls"))))
              (car (t3-agent-tests--wait
                    (lambda () (t3-agent-tests--lines dir "stdin-request-respond-request"))))
            ""))))

(cort-deftest t3-agent/respond-approval
  '((:equal (t3-agent-tests--respond "request-command" '("accept-for-session"))
            '("request respond-request --thread-id thread-input --request-id request-command --decision accept-for-session"
              "request-respond-request token-1" ""))
    (:equal (t3-agent-tests--respond "request-command" '("decline" "Keep the cache, 理由"))
            '("request respond-request --thread-id thread-input --request-id request-command --decision decline --feedback file:///dev/stdin"
              "request-respond-request token-1" "Keep the cache, 理由"))
    (:equal (car (t3-agent-tests--respond "request-command" '("decline" "")))
            "request respond-request --thread-id thread-input --request-id request-command --decision decline")))

(cort-deftest t3-agent/respond-questions
  '((:equal (cddr (t3-agent-tests--respond "request-question" '(("Web" "CLI") "One day")))
            '("{\"Scope_Choice\":[\"web\",\"CLI\"],\"ttlHours\":\"24h\"}"))
    ;; Too few choices are asked again, and another answer is sent as typed.
    (:equal (cddr (t3-agent-tests--respond "request-question"
                                           '(("Web") ("Web" "Mobile") "until noon")))
            '("{\"Scope_Choice\":[\"web\",\"mobile\"],\"ttlHours\":\"until noon\"}"))
    ;; Choosing nothing is an answer too.
    (:equal (cddr (t3-agent-tests--respond "request-question" '(nil "One hour")))
            '("{\"Scope_Choice\":[],\"ttlHours\":\"1h\"}"))))

(defun t3-agent-tests--no-questions ()
  "Answer a request for input whose questions are missing."
  (t3-agent-tests--with-thread dir
    (cl-letf (((symbol-function 't3-agent-timeline-request-item) #'ignore))
      (list (t3-agent-tests--refused
             (lambda ()
               (t3-agent-thread--respond (t3-agent-thread--request "request-question"))))
            (seq-filter (lambda (line) (string-prefix-p "request" line))
                        (t3-agent-tests--lines dir "calls"))))))

(cort-deftest t3-agent/respond-without-questions
  '((:equal (t3-agent-tests--no-questions) '("This request has no questions to answer" nil))))

(defun t3-agent-tests--message-request ()
  "Reply to and dismiss a question that is answered with a message."
  (t3-agent-tests--with-thread dir
    (t3-agent-tests--thread-event
     dir "runtime-request.updated"
     '((id . "request-question") (kind . "user_input") (status . "pending")
       (responseCapability . ((type . "message"))) (createdAt . "2026-12-28T09:20:00.000Z")))
    (t3-agent-tests--wait (lambda () (string-search "[d] Dismiss" (buffer-string))))
    (goto-char (point-min))
    (search-forward "Input needed")
    (t3-agent-tests--answering '("Web only")
      (t3-agent-thread-respond))
    (t3-agent-thread-dismiss-request)
    (let ((payload (car (t3-agent-tests--wait
                         (lambda () (t3-agent-tests--stdin dir "message.dispatch"))))))
      (list (alist-get 'text payload) (alist-get 'dispatchMode payload)
            (replace-regexp-in-string
             " --token .*" ""
             (t3-agent-tests--wait
              (lambda () (seq-find (lambda (line) (string-prefix-p "request dismiss" line))
                                   (t3-agent-tests--lines dir "calls")))))))))

(cort-deftest t3-agent/respond-with-message
  '((:equal (t3-agent-tests--message-request)
            '("Web only" ((type . "queue_after_active"))
              "request dismiss-request --thread-id thread-input --request-id request-question"))))

(defun t3-agent-tests--stop ()
  "Stop the run of the thread and return the payload."
  (t3-agent-tests--with-thread dir
    (t3-agent-thread-stop)
    (t3-agent-tests--wait (lambda () (t3-agent-tests--stdin dir "thread.stop")))))

(cort-deftest t3-agent/thread-stop
  '((:equal (t3-agent-tests--stop) '(((threadId . "thread-input"))))))

(defun t3-agent-tests--navigation ()
  "Return the sections and the messages of the thread."
  (t3-agent-tests--with-thread dir
    (goto-char (point-min))
    (list (cl-loop repeat 3
                   do (t3-agent-thread-next-section)
                   collect (car (split-string (buffer-substring-no-properties (pos-bol) (pos-eol)))))
          (progn (t3-agent-thread-previous-section)
                 (car (split-string (buffer-substring-no-properties (pos-bol) (pos-eol)))))
          (mapcar #'car (t3-agent-thread--imenu)))))

(cort-deftest t3-agent/thread-navigation
  '((:equal (t3-agent-tests--navigation)
            '((">" "Assistant" ">") "Assistant"
              ("User: Fix the session expiry, please."
               "Assistant: セッションの期限を直しました。See src/session.rs:41 for t..."
               "Agent (MCP): Ask the user about the scope."
               "Input needed: 1. Scope: Which sessions should expire? (choose 2 or more)"
               "Approval needed: Run `rm -rf target`")))))


(defun t3-agent-tests--imenu (&rest items)
  "Return the imenu entries of a timeline of ITEMS."
  (t3-agent-tests--with-timeline timeline
      (t3-agent-tests--timeline (cons "visibleTurnItems" items))
    (mapcar #'car (t3-agent-thread--imenu))))

(cort-deftest t3-agent/thread-imenu-previews
  '((:equal (t3-agent-tests--imenu
             (t3-agent-tests--message "a" 1 "\n \n## 見出し\ntext")
             (t3-agent-tests--message "b" 2 "" 'streaming t)
             (t3-agent-tests--item "c" "command_execution" 'ordinal 3 'input "ls")
             (t3-agent-tests--message "d" 4 "" 'streaming t)
             (t3-agent-tests--message "e" 5 "Last"))
            '("Assistant: 見出し" "Assistant: (work)" "Assistant: (empty)" "Assistant: Last"))))

(defun t3-agent-tests--card-button ()
  "Press a button of an approval card and return the call."
  (t3-agent-tests--with-thread dir
    (goto-char (point-min))
    (search-forward "[Accept for session")
    (push-button)
    (replace-regexp-in-string
     " --token .*" ""
     (t3-agent-tests--wait
      (lambda () (seq-find (lambda (line) (string-prefix-p "request" line))
                           (t3-agent-tests--lines dir "calls")))))))

(cort-deftest t3-agent/card-button
  '((:equal (t3-agent-tests--card-button)
            "request respond-request --thread-id thread-input --request-id request-command --decision accept-for-session")))

(defun t3-agent-tests--neighbors ()
  "Open the next and the previous thread from a thread of the list."
  (t3-agent-tests--with-list dir
    (t3-agent-tests--goto "approval")
    (t3-agent-list-open)
    (cl-flet ((id () (buffer-local-value 't3-agent-thread--id (window-buffer (selected-window)))))
      (list (id)
            (progn (t3-agent-thread-next-thread) (id))
            (with-current-buffer (window-buffer (selected-window))
              (t3-agent-thread-previous-thread) (id))))))

(cort-deftest t3-agent/thread-neighbors
  '((:equal (t3-agent-tests--neighbors) '("thread-approval" "thread-running" "thread-approval"))))

(defun t3-agent-tests--bookmarks ()
  "Jump to the bookmarks of the list and of a thread after closing them."
  (t3-agent-tests--with-fake dir
    (let ((list-record (with-current-buffer (t3-agent-list-buffer)
                         (setq t3-agent-list--filter "beta")
                         (funcall bookmark-make-record-function)))
          (thread-record (with-current-buffer (t3-agent-thread-open "local" "thread-input" "Title")
                           (funcall bookmark-make-record-function))))
      (t3-agent-tests--reset)
      (list (progn (t3-agent-list-bookmark-jump list-record) t3-agent-list--filter)
            (progn (t3-agent-thread-bookmark-jump thread-record) t3-agent-thread--id)))))

(cort-deftest t3-agent/bookmarks
  '((:equal (t3-agent-tests--bookmarks) '("beta" "thread-input"))))


;;; Composer

(defun t3-agent-tests--launch (&optional setup)
  "Start a thread from the composer after calling SETUP with the directory.
Return the payload without its ids, the state of the composer, the thread
in the selected window and the number of tries."
  (t3-agent-tests--with-fake dir
    (when setup (funcall setup dir))
    (with-current-buffer (t3-agent-compose-new-buffer nil "/home/dev/ghq/github.com/example/alpha/")
      (t3-agent-tests--wait (lambda () t3-agent-compose--project-id))
      (insert "\n  Write a test for 日本語  \nwith details\n")
      (t3-agent-compose-send)
      (let ((buffer (current-buffer)))
        (t3-agent-tests--wait (lambda () (or (not (buffer-live-p buffer))
                                             (with-current-buffer buffer
                                               (not t3-agent-compose--sending)))))
        (list (replace-regexp-in-string
               "\"messageId\":\"[-0-9a-f]\\{36\\}\"" "\"messageId\":\"ID\""
               (car (last (t3-agent-tests--lines dir "stdin-thread-launch-thread"))))
              (and (buffer-live-p buffer)
                   (with-current-buffer buffer (list (t3-agent-compose--text) buffer-read-only)))
              (buffer-local-value 't3-agent-thread--id (window-buffer (selected-window)))
              (let ((ids (seq-keep (lambda (line)
                                     (and (string-match "launch-thread --command-id \\([^ ]+\\)" line)
                                          (match-string 1 line)))
                                   (t3-agent-tests--lines dir "calls"))))
                (list (length ids) (length (delete-dups ids)))))))))

(defconst t3-agent-tests--launch-payload
  (concat "{\"projectId\":\"project-alpha\",\"title\":\"Write a test for 日本語\",\"generateTitle\":true,"
          "\"creationSource\":\"web\","
          "\"modelSelection\":{\"instanceId\":\"claude\",\"model\":\"claude-opus-5-6\"},"
          "\"runtimeMode\":\"full-access\",\"interactionMode\":\"default\","
          "\"workspaceStrategy\":{\"type\":\"root\"},"
          "\"initialMessage\":{\"messageId\":\"ID\",\"text\":\"Write a test for 日本語  \\nwith details\","
          "\"attachments\":[]}}")
  "Payload that `t3-agent-tests--launch' sends.")

(cort-deftest t3-agent/compose-launch
  '((:equal (t3-agent-tests--launch)
            (list t3-agent-tests--launch-payload nil "thread-new" '(1 1)))
    ;; A renewed token repeats the same command.
    (:equal (t3-agent-tests--launch
             (lambda (dir) (write-region "token-1\n" nil (concat dir "rejected-tokens") nil 'silent)))
            (list t3-agent-tests--launch-payload nil "thread-new" '(2 1)))
    ;; A failure keeps the text.
    (:equal (cdr (t3-agent-tests--launch
                  (lambda (dir)
                    (t3-agent-tests--write dir "fail-thread-launch-thread"
                                           '((Type . "error") (Code . "rpc_error")
                                             (Message . "No such project"))))))
            '(("Write a test for 日本語  \nwith details" nil) nil (1 1)))))

(defun t3-agent-tests--runtime-mode (config)
  "Return the runtime mode of a new thread when the server sends CONFIG.
CONFIG is JSON text, or nil when the server does not answer."
  (let ((payload (car (t3-agent-tests--launch
                       (lambda (dir)
                         (if config
                             (write-region config nil (concat dir "server-config.json") nil 'silent)
                           (t3-agent-tests--write dir "fail-server-get-config"
                                                  '((Type . "error") (Code . "rpc_error")
                                                    (Message . "Busy")))))))))
    (alist-get 'runtimeMode (t3-agent--parse-json payload))))

(cort-deftest t3-agent/compose-runtime-mode
  '((:equal (mapcar #'t3-agent-tests--runtime-mode
                    '("{\"Result\":{\"settings\":{\"defaultRuntimeMode\":\"approval-required\"}}}"
                      "{\"Result\":{\"settings\":{}}}" nil))
            '("approval-required" "full-access" "full-access"))))

(defun t3-agent-tests--new-thread-header (width mode)
  "Return the header for a new thread in a window of WIDTH columns.
MODE is the runtime mode in the settings of the server."
  (t3-agent-tests--with-fake dir
    (write-region (format "{\"Result\":{\"settings\":{\"defaultRuntimeMode\":\"%s\"}}}" mode)
                  nil (concat dir "server-config.json") nil 'silent)
    (with-current-buffer (t3-agent-compose-new-buffer nil "/home/dev/ghq/github.com/example/alpha/")
      (t3-agent-tests--wait (lambda () t3-agent-compose--project-id))
      (t3-agent-tests--wait (lambda () (t3-agent--config-peek '(:name "local"))))
      (t3-agent-tests--at-width width
        (let ((header (substring-no-properties (t3-agent-compose--header))))
          (list (<= (string-width header) width) header))))))

(cort-deftest t3-agent/compose-header-new-thread
  '((:equal (t3-agent-tests--new-thread-header 98 "full-access")
            (list t (concat " alpha | claude-opus-5-6 | in project (full-access)"
                            " | C-c C-c:send C-c C-k:cancel C-c C-m:model")))
    (:equal (t3-agent-tests--new-thread-header 98 "approval-required")
            (list t (concat " alpha | claude-opus-5-6 | in project (approval-required)"
                            " | C-c C-c:send C-c C-k:cancel")))
    (:equal (t3-agent-tests--new-thread-header 160 "approval-required")
            (list t (concat " New thread | alpha | claude-opus-5-6 | in project (approval-required)"
                            " | C-c C-c send C-c C-k cancel C-c C-m model C-c C-q mode")))))

;; Without a project, the key that chooses one is in its place.
(cort-deftest t3-agent/compose-header-without-project
  '((:equal (t3-agent-tests--with-fake dir
              (with-current-buffer (t3-agent-compose-new-buffer)
                (t3-agent-tests--at-width 98
                  (substring-no-properties (t3-agent-compose--header)))))
            (concat " C-c C-o:project | default | in project (full-access)"
                    " | C-c C-c:send C-c C-k:cancel C-c C-m:model"))))

(defun t3-agent-tests--composer-states ()
  "Return the states of a new thread in which a header of 98 columns overflows or hides send/cancel.
Try every combination of servers, project, runtime mode and workspace."
  (t3-agent-tests--with-fake dir
    (with-current-buffer (t3-agent-compose-new-buffer nil "/home/dev/ghq/github.com/example/alpha/")
      (t3-agent-tests--wait (lambda () t3-agent-compose--project-id))
      (cl-loop
       for servers in '(((:name "local")) ((:name "local") (:name "build-box")))
       append
       (cl-loop
        for project in '(nil "project-alpha")
        append
        (cl-loop
         for mode in '("full-access" "approval-required")
         append
         (cl-loop
          for workspace in '(root worktree)
          for header = (let ((t3-agent-servers servers))
                         (setq t3-agent-compose--project-id project
                               t3-agent-compose--workspace workspace)
                         (puthash "local" `((settings . ((defaultRuntimeMode . ,mode))))
                                  t3-agent--configs)
                         (t3-agent-tests--at-width 98
                           (substring-no-properties (t3-agent-compose--header))))
          unless (and (<= (string-width header) 98)
                      (string-search " | C-c C-c:send C-c C-k:cancel" header)
                      (not (string-match-p "\\(?:\\`\\|[^c] \\)C-[kmq]:" header))
                      (string-search (format "(%s)" mode) header)
                      (or project (string-search "C-c C-o:project" header)))
          collect (list servers project mode workspace header))))))))

(cort-deftest t3-agent/compose-header-keeps-hints
  '((:equal (t3-agent-tests--composer-states) nil)
    (:equal (with-temp-buffer
              (setq t3-agent-compose--server "build-box")
              (mapcar (lambda (servers)
                        (let ((t3-agent-servers servers)) (t3-agent-compose--mode-line)))
                      '(((:name "build-box")) ((:name "local") (:name "build-box")))))
            '("" ":build-box"))))

(defun t3-agent-tests--compose-header (width)
  "Return the header for a message to a thread with a long title at WIDTH."
  (t3-agent-tests--with-fake dir
    (with-current-buffer (t3-agent-compose-open "local" "thread-ready"
                                                "とても長い日本語のタイトルと 100% English のタイトル")
      (setq t3-agent-compose--selection '((model . "claude-opus-5-6")))
      (t3-agent-tests--at-width width
        (let ((header (substring-no-properties (t3-agent-compose--header))))
          (list (<= (string-width (string-replace "%%" "%" header)) width) header))))))

(cort-deftest t3-agent/compose-header-fits
  '((:equal (t3-agent-tests--compose-header 98)
            (list t (concat " とても長い日本語のタイト... | claude-opus-5-6 | auto"
                            " | C-c C-c:send C-c C-k:cancel C-c C-m:model")))
    (:equal (car (t3-agent-tests--compose-header 60)) t)))

(cort-deftest t3-agent/compose-title
  '((:equal (t3-agent-compose--thread-title "\n\n") "New thread")
    (:eq (length (t3-agent-compose--thread-title (make-string 200 ?a))) 80)
    (:eq (<= (length (t3-agent-compose--thread-title (make-string 200 ?あ))) 80) t)))

(defun t3-agent-tests--dispatch-modes (delivery run-id)
  "Return the fields that DELIVERY adds to a message for the run RUN-ID."
  (nthcdr 6 (t3-agent-compose--message-payload "t" "Hi" "m" nil delivery run-id)))

(cort-deftest t3-agent/compose-dispatch-modes
  '((:equal (seq-take (t3-agent-compose--message-payload "t" "Hi" "m" nil 'auto nil) 6)
            '((createdBy . "user") (creationSource . "web") (threadId . "t") (messageId . "m")
              (text . "Hi") (attachments . [])))
    (:equal (t3-agent-tests--dispatch-modes 'steer nil)
            '((dispatchMode . ((type . "start_immediately")))))
    (:equal (t3-agent-tests--dispatch-modes 'auto "r")
            '((dispatchMode . ((type . "queue_after_active")))))
    (:equal (t3-agent-tests--dispatch-modes 'queue "r")
            '((dispatchMode . ((type . "queue_after_active"))) (explicitQueue . t)))
    (:equal (t3-agent-tests--dispatch-modes 'steer "r")
            '((dispatchMode . ((type . "steer_active") (targetRunId . "r")))
              (deliveryIntent . "steer")))
    (:equal (alist-get 'modelSelection
                       (t3-agent-compose--message-payload
                        "t" "Hi" "m" '((instanceId . "i") (model . "x")
                                       (options ((id . "fast") (value . nil))))
                        'auto nil))
            '((instanceId . "i") (model . "x") (options . [((id . "fast") (value . :false))])))))

(defun t3-agent-tests--follow-up (delivery &optional setup)
  "Send a message to the running thread with DELIVERY after calling SETUP.
Return the dispatch modes that were tried, whether the composer closed,
and how many different command ids were used."
  (t3-agent-tests--with-thread dir
    (when setup (funcall setup dir))
    (t3-agent-thread-compose)
    (with-current-buffer "*t3 compose: Align OAuth session expiry*"
      (while (not (eq t3-agent-compose--delivery delivery))
        (t3-agent-compose-cycle-delivery))
      (insert "Also the docs")
      (let ((buffer (current-buffer)))
        (t3-agent-compose-send)
        (t3-agent-tests--wait (lambda () (or (not (buffer-live-p buffer))
                                             (not (buffer-local-value 't3-agent-compose--sending
                                                                      buffer)))))
        (list (mapcar (lambda (payload) (alist-get 'dispatchMode payload))
                      (t3-agent-tests--stdin dir "message.dispatch"))
              (if (buffer-live-p buffer) (with-current-buffer buffer (buffer-string)) 'closed)
              (buffer-local-value 't3-agent-thread--id (window-buffer (selected-window))))))))

(cort-deftest t3-agent/compose-follow-up
  '((:equal (t3-agent-tests--follow-up 'auto)
            '((((type . "queue_after_active"))) closed "thread-input"))
    (:equal (t3-agent-tests--follow-up 'steer)
            '((((type . "steer_active") (targetRunId . "run-3"))) closed "thread-input"))
    ;; The run ended before the message arrived: start a new one.
    (:equal (t3-agent-tests--follow-up
             'steer (lambda (dir)
                      (t3-agent-tests--write dir "fail-message.dispatch"
                                             '((Type . "error") (Code . "rpc_error")
                                               (Message . "Run run-3 is no longer active")))))
            '((((type . "steer_active") (targetRunId . "run-3")) ((type . "start_immediately")))
              closed "thread-input"))
    (:equal (t3-agent-tests--follow-up
             'queue (lambda (dir)
                      (t3-agent-tests--write dir "fail-message.dispatch"
                                             '((Type . "error") (Code . "rpc_error")
                                               (Message . "Refused")))))
            '((((type . "queue_after_active"))) "Also the docs" nil))))

(defun t3-agent-tests--sent-message ()
  "Send a message to an idle thread and return the JSON that arrived."
  (t3-agent-tests--with-fake dir
    (with-current-buffer (t3-agent-compose-open "local" "thread-ready" "Ready")
      (insert "Hello, 日本 \"50%\"\n")
      (t3-agent-compose-send)
      (replace-regexp-in-string
       "\"messageId\":\"[-0-9a-f]\\{36\\}\"" "\"messageId\":\"ID\""
       (car (t3-agent-tests--wait
             (lambda () (t3-agent-tests--lines dir "stdin-message.dispatch"))))))))

(cort-deftest t3-agent/compose-sent-message
  '((:equal (t3-agent-tests--sent-message)
            "{\"createdBy\":\"user\",\"creationSource\":\"web\",\"threadId\":\"thread-ready\",\"messageId\":\"ID\",\"text\":\"Hello, 日本 \\\"50%\\\"\",\"attachments\":[],\"dispatchMode\":{\"type\":\"start_immediately\"}}")))

(defun t3-agent-tests--retry-ids (code)
  "Send a message that fails with CODE twice; tell whether its ids are reused."
  (t3-agent-tests--with-fake dir
    (t3-agent-tests--write dir "fail-message.dispatch"
                           `((Type . "error") (Code . ,code) (Message . "Failed")))
    (with-current-buffer (t3-agent-compose-open "local" "thread-ready" "Ready")
      (insert "Hello")
      (t3-agent-compose-send)
      (t3-agent-tests--wait (lambda () (not t3-agent-compose--sending)))
      (t3-agent-compose-send)
      (t3-agent-tests--wait (lambda () (= 2 (length (t3-agent-tests--stdin dir "message.dispatch")))))
      (apply #'equal (mapcar (lambda (payload) (alist-get 'messageId payload))
                             (t3-agent-tests--stdin dir "message.dispatch"))))))

(cort-deftest t3-agent/compose-retry-ids
  '((:eq (t3-agent-tests--retry-ids "target_error") t)
    (:eq (t3-agent-tests--retry-ids "rpc_error") nil)))

(defun t3-agent-tests--choices ()
  "Choose a model, an option and a project; return the resulting settings."
  (t3-agent-tests--with-fake dir
    (with-current-buffer (t3-agent-compose-new-buffer "local")
      (t3-agent-tests--answering '("beta" "codex: gpt-6.3-astra" "reasoningEffort" "low"
                                   "fastMode" "off")
        (t3-agent-compose-select-project)
        (t3-agent-compose-select-model)
        (t3-agent-compose-select-options)
        (t3-agent-compose-select-options))
      (t3-agent-compose-cycle-delivery)
      (list t3-agent-compose--project-id
            (t3-agent--encode-json (t3-agent--wire-selection t3-agent-compose--selection))
            t3-agent-compose--workspace
            (and (string-match-p
                  "New thread | beta | gpt-6\\.3-astra low no fastMode | in worktree (full-access)"
                  (t3-agent-tests--at-width 160 (t3-agent-compose--header)))
                 t)
            (mapcar #'car (t3-agent--model-choices (t3-agent--config-peek '(:name "local"))))))))

(cort-deftest t3-agent/compose-choices
  '((:equal (t3-agent-tests--choices)
            '("project-beta"
              "{\"instanceId\":\"codex\",\"model\":\"gpt-6.3-astra\",\"options\":[{\"id\":\"reasoningEffort\",\"value\":\"low\"},{\"id\":\"fastMode\",\"value\":false}]}"
              worktree t
              ("claude: claude-sonnet-5-6" "claude: claude-opus-5-6" "codex: gpt-6.3-astra")))))

(defun t3-agent-tests--refused (function)
  "Return the message of the `user-error' that FUNCTION signals."
  (condition-case err
      (progn (funcall function) nil)
    (user-error (error-message-string err))))

(cort-deftest t3-agent/compose-checks
  '((:equal (t3-agent-tests--with-fake dir
              (with-current-buffer (t3-agent-compose-new-buffer)
                (t3-agent-tests--refused #'t3-agent-compose-send)))
            "The message is empty")
    (:string-match-p "\\`Choose a project first"
                     (t3-agent-tests--with-fake dir
                       (with-current-buffer (t3-agent-compose-new-buffer)
                         (insert "Hi")
                         (t3-agent-tests--refused #'t3-agent-compose-send))))))

(defun t3-agent-tests--context (first last &optional snippet)
  "Insert the lines FIRST to LAST of a file and return the composer's text.
SNIPPET adds the text itself."
  (t3-agent-tests--with-fake dir
    (let* ((root (expand-file-name "alpha/" dir))
           (file (expand-file-name "src/main.el" root))
           (transient-mark-mode t))
      (make-directory (file-name-directory file) t)
      (write-region "one\ntwo\nthree\nfour\n" nil file nil 'silent)
      (with-current-buffer (t3-agent-compose-new-buffer "local" root)
        (insert "See"))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (forward-line (1- first))
        (when last
          (push-mark (point) t t)
          (forward-line (- (1+ last) first)))
        (t3-agent-insert-context snippet)
        (kill-buffer))
      (with-current-buffer t3-agent-compose-new-buffer-name (buffer-string)))))

(cort-deftest t3-agent/insert-context
  '((:equal (t3-agent-tests--context 2 3) "See src/main.el:2-3 ")
    (:equal (t3-agent-tests--context 2 2) "See src/main.el:2 ")
    (:equal (t3-agent-tests--context 4 nil) "See src/main.el:4 ")
    (:equal (t3-agent-tests--context 2 3 t)
            "See\nsrc/main.el:2-3\n```emacs-lisp\ntwo\nthree\n```\n")))

(defun t3-agent-tests--fence (text)
  "Return the fence around TEXT, which is code itself."
  (with-temp-buffer
    (setq t3-agent-compose--server "local")
    (let ((t3-agent-servers '((:name "local"))))
      (nth 1 (split-string (t3-agent-compose--format-context
                            (list :file "/x/a.md" :lines '(1 . 3) :language "markdown" :text text))
                           "\n")))))

(cort-deftest t3-agent/context-fence
  '((:equal (t3-agent-tests--fence "```\ncode\n```") "````markdown")
    (:equal (t3-agent-tests--fence "code") "```markdown")))


;;; Keys

(defun t3-agent-tests--reserved-keys (map)
  "Return the keys of MAP that belong to the user."
  (let (found)
    (map-keymap (lambda (event binding)
                  (when (or (and (eq event ?\C-c) (keymapp binding)
                                 (let (letters)
                                   (map-keymap (lambda (key _)
                                                 (when (and (integerp key) (<= ?A key ?z))
                                                   (push key letters)))
                                               binding)
                                   letters))
                            (memq event '(f5 f6 f7 f8 f9)))
                    (push event found)))
                (let ((own (copy-keymap map))) (set-keymap-parent own nil) own))
    found))

(cort-deftest t3-agent/reserved-keys
  '((:equal (mapcar #'t3-agent-tests--reserved-keys
                    (list t3-agent-list-mode-map t3-agent-thread-mode-map
                          t3-agent-compose-mode-map))
            '(nil nil nil))
    (:eq (keymap-lookup t3-agent-compose-mode-map "C-c C-m") 't3-agent-compose-select-model)
    (:eq (keymap-lookup t3-agent-thread-mode-map "<backtab>") 't3-agent-thread-toggle-all-sections)))

;;; t3-agent-tests.el ends here
