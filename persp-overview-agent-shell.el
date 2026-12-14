;;; persp-overview-agent-shell.el --- Agent-shell source for persp-overview. -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Stephen Bradley

;; Author: Stephen Bradley

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Registers `agent-shell' sessions as a `persp-overview' source, and
;; refreshes a visible overview as sessions change state.
;;
;; Loading this file does not load `agent-shell', so the kind, its jump
;; key and the recent sessions below are there as soon as the overview is,
;; before any shell has been started.  Shells need `agent-shell', and
;; there are none until it is loaded.
;;
;; The most recent OpenCode sessions of the perspective's project that
;; have no shell are listed as placeholders, and RET resumes one.  They
;; are found with `opencode session list', which asks the background
;; service and starts no agent.

;;; Code:

(require 'json)
(require 'map)
(require 'persp-overview)
(require 'seq)
(require 'subr-x)

(defvar agent-shell--state)

(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-initialized-p "agent-shell")
(declare-function agent-shell-opencode-make-agent-config "agent-shell-opencode")
(declare-function agent-shell-project-buffers "agent-shell")
(declare-function agent-shell-session-id "agent-shell")
(declare-function agent-shell-start "agent-shell")
(declare-function agent-shell-status "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-viewport--buffer "agent-shell-viewport")
(declare-function shell-maker-set-buffer-name "shell-maker")

(defvar agent-shell-viewport--suffix)

(defconst persp-overview-agent-shell--recent-count 5
  "How many recent sessions without a shell the overview lists.")

(defvar persp-overview-agent-shell--recent-cache nil
  "List of the directory asked about, the time, and the sessions found, or nil.")

(defconst persp-overview-agent-shell--refresh-events
  '(init-finished input-submitted permission-request permission-response
                  turn-complete session-title-changed clean-up)
  "Events after which a session's row may have changed.")

(defun persp-overview-agent-shell--buffers ()
  "Return all agent-shell buffers, most recently used first.

There are none until `agent-shell' is loaded."
  (when (featurep 'agent-shell)
    (agent-shell-buffers)))

(defun persp-overview-agent-shell--status (buffer)
  "Return a status string for the agent-shell BUFFER.

Example:

  (persp-overview-agent-shell--status buffer)
  => \"Working\""
  (cond
   ((not (process-live-p (get-buffer-process buffer)))
    (propertize "Exited" 'face 'shadow))
   ((not (agent-shell-initialized-p :shell-buffer buffer))
    (propertize "Starting" 'face 'shadow))
   (t
    (pcase (agent-shell-status :shell-buffer buffer)
      ('ready (propertize "Ready" 'face 'success))
      ('busy (propertize "Working" 'face 'warning))
      ('blocked (propertize "Waiting" 'face 'error))))))

(defun persp-overview-agent-shell--description (buffer)
  "Return the session title of BUFFER, or its directory when it has none.

Example:

  (persp-overview-agent-shell--description buffer)
  => \"Fix flaky login spec\""
  (let ((title (string-trim
                (car (split-string
                      (or (map-nested-elt (buffer-local-value 'agent-shell--state buffer)
                                          '(:session :title))
                          "")
                      "\n")))))
    (if (string-empty-p title)
        (abbreviate-file-name (buffer-local-value 'default-directory buffer))
      title)))

(defun persp-overview-agent-shell--rename (buffer name)
  "Rename the agent-shell BUFFER to NAME, along with its viewport buffer.

Plain `rename-buffer' would detach the shell from its process, which
shell-maker finds by name, and strand the viewport, which agent-shell
finds by suffixing the shell's name."
  (let ((viewport (agent-shell-viewport--buffer :shell-buffer buffer
                                                :existing-only t)))
    (shell-maker-set-buffer-name buffer name)
    (when viewport
      (with-current-buffer viewport
        (rename-buffer (concat (buffer-name buffer) agent-shell-viewport--suffix)
                       t)))))

(defun persp-overview-agent-shell--active-p (buffer)
  "Return non-nil when BUFFER is the shell its project's commands go to first.

That is the most recently used shell of the project, which agent-shell
picks for `agent-shell', sending a region, and so on."
  (eq buffer (car (with-current-buffer buffer
                    (agent-shell-project-buffers)))))

(defun persp-overview-agent-shell--set-active (buffer)
  "Make BUFFER the most recently used shell of its project, without showing it.

Emacs can only move a buffer to the end of its buffer list, so the
project's other shells, and their viewports, are moved there instead."
  (dolist (peer (remq buffer (with-current-buffer buffer
                               (agent-shell-project-buffers))))
    (when-let* ((viewport (agent-shell-viewport--buffer :shell-buffer peer
                                                        :existing-only t)))
      (bury-buffer viewport))
    (bury-buffer peer)))

(defun persp-overview-agent-shell--peers (buffer)
  "Return the shells of BUFFER's project, which cycling steps through."
  (with-current-buffer buffer
    (agent-shell-project-buffers)))

(defun persp-overview-agent-shell--parse-sessions (output)
  "Return the sessions in OUTPUT, the JSON of `opencode session list'.

The answer is a list of sessions, or an object holding one as `sessions'.

Example:

  (persp-overview-agent-shell--parse-sessions
   \"[{\\\"id\\\": \\\"ses_1\\\"}]\")
  => (((id . \"ses_1\")))"
  (when output
    (let ((data (ignore-errors
                  (json-parse-string output :object-type 'alist :array-type 'list
                                              :null-object nil :false-object nil))))
      (cond ((null data) nil)
            ((consp (caar data)) data)
            (t (alist-get 'sessions data))))))

(defun persp-overview-agent-shell--list-sessions ()
  "Return OpenCode's recent sessions of the current directory's project."
  (when-let* ((program (executable-find "opencode")))
    (with-temp-buffer
      (when (eq 0 (call-process program nil (list (current-buffer) nil) nil
                                "session" "list" "--format" "json"
                                "--max-count"
                                (number-to-string
                                 (* 3 persp-overview-agent-shell--recent-count))))
        (persp-overview-agent-shell--parse-sessions (buffer-string))))))

(defun persp-overview-agent-shell--sessions ()
  "Return the project's recent sessions, asking at most every two seconds.

Redrawing the overview happens often and each question starts a process."
  (let ((directory (expand-file-name default-directory)))
    (if (and persp-overview-agent-shell--recent-cache
             (equal (car persp-overview-agent-shell--recent-cache) directory)
             (< (float-time (time-since (cadr persp-overview-agent-shell--recent-cache)))
                2))
        (nth 2 persp-overview-agent-shell--recent-cache)
      (let ((sessions (persp-overview-agent-shell--list-sessions)))
        (setq persp-overview-agent-shell--recent-cache
              (list directory (current-time) sessions))
        sessions))))

(defun persp-overview-agent-shell--forget-sessions ()
  "Make the next question about recent sessions ask OpenCode."
  (setq persp-overview-agent-shell--recent-cache nil))

(defun persp-overview-agent-shell--age (milliseconds &optional now)
  "Return how long ago MILLISECONDS since the epoch was, as of NOW.

Example:

  (persp-overview-agent-shell--age (- (* 1000 (float-time)) (* 3 3600 1000)))
  => \"3 hours ago\""
  (let* ((seconds (max 0 (- (float-time (or now (current-time)))
                            (/ milliseconds 1000.0))))
         (minutes (floor (/ seconds 60)))
         (hours (floor (/ minutes 60)))
         (days (floor (/ hours 24))))
    (cond ((< minutes 1) "just now")
          ((< minutes 60) (format "%d min ago" minutes))
          ((< hours 24) (format "%d hour%s ago" hours (if (= hours 1) "" "s")))
          ((= days 1) "yesterday")
          ((< days 14) (format "%d days ago" days))
          (t (format-time-string "%b %d, %Y" (seconds-to-time (/ milliseconds 1000.0)))))))

(defun persp-overview-agent-shell--open-session-ids ()
  "Return the IDs of the sessions that have a shell."
  (seq-keep (lambda (buffer)
              (agent-shell-session-id :shell-buffer buffer))
            (persp-overview-agent-shell--buffers)))

(defun persp-overview-agent-shell--placeholders (_persp-name)
  "Return a placeholder for each recent session of the project with no shell.

Example:

  (((:id . \"ses_1\") (:name . \"Fix login\")
    (:description . \"2 hours ago\") (:directory . \"/src/app\")))"
  (let ((open (persp-overview-agent-shell--open-session-ids)))
    (seq-take
     (seq-keep
      (lambda (session)
        (unless (member (alist-get 'id session) open)
          (list (cons :id (alist-get 'id session))
                (cons :name (let ((title (string-trim (or (alist-get 'title session) ""))))
                              (if (string-empty-p title) "Untitled" title)))
                (cons :description (persp-overview-agent-shell--age
                                    (or (alist-get 'updated session) 0)))
                (cons :directory (alist-get 'directory session)))))
      (persp-overview-agent-shell--sessions))
     persp-overview-agent-shell--recent-count)))

(defun persp-overview-agent-shell--resume (placeholder)
  "Start a shell that resumes the session of PLACEHOLDER."
  (require 'agent-shell)
  (require 'agent-shell-opencode)
  (let ((default-directory (or (map-elt placeholder :directory) default-directory)))
    (persp-overview-agent-shell--forget-sessions)
    (agent-shell-start :config (agent-shell-opencode-make-agent-config)
                       :session-id (map-elt placeholder :id))))

(defun persp-overview-agent-shell--on-event (event)
  "Refresh the overview when EVENT is one that changes a session's row.

EVENT is an alist as `agent-shell-subscribe-to' documents, for example:

  \\='((:event . turn-complete))"
  (when (memq (map-elt event :event) persp-overview-agent-shell--refresh-events)
    (persp-overview-refresh)))

(defun persp-overview-agent-shell--subscribe ()
  "Refresh the overview on events from the current agent-shell buffer."
  (agent-shell-subscribe-to
   :shell-buffer (current-buffer)
   :on-event #'persp-overview-agent-shell--on-event))

(add-hook 'agent-shell-mode-hook #'persp-overview-agent-shell--subscribe)

(dolist (buffer (persp-overview-agent-shell--buffers))
  (with-current-buffer buffer
    (persp-overview-agent-shell--subscribe)))

(persp-overview-register-source
 :source '((:name . "Agent")
           (:key . "a")
           (:buffers . persp-overview-agent-shell--buffers)
           (:status . persp-overview-agent-shell--status)
           (:description . persp-overview-agent-shell--description)
           (:rename . persp-overview-agent-shell--rename)
           (:active-p . persp-overview-agent-shell--active-p)
           (:set-active . persp-overview-agent-shell--set-active)
           (:peers . persp-overview-agent-shell--peers)
           (:placeholders . persp-overview-agent-shell--placeholders)
           (:placeholder-status . "Recent")
           (:open-placeholder . persp-overview-agent-shell--resume)
           (:create . agent-shell-new-shell)))

(provide 'persp-overview-agent-shell)

;;; persp-overview-agent-shell.el ends here
