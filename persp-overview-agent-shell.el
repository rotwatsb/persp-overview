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

;;; Code:

(require 'agent-shell)
(require 'map)
(require 'persp-overview)
(require 'subr-x)

(defvar agent-shell--state)

(defconst persp-overview-agent-shell--refresh-events
  '(init-finished input-submitted permission-request permission-response
                  turn-complete session-title-changed clean-up)
  "Events after which a session's row may have changed.")

(defun persp-overview-agent-shell--buffers ()
  "Return all agent-shell buffers, most recently used first."
  (agent-shell-buffers))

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

(dolist (buffer (agent-shell-buffers))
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
           (:create . agent-shell-new-shell)))

(provide 'persp-overview-agent-shell)

;;; persp-overview-agent-shell.el ends here
