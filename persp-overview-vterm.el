;;; persp-overview-vterm.el --- Vterm source for persp-overview. -*- lexical-binding: t; -*-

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
;; Registers vterm buffers as a `persp-overview' source.

;;; Code:

(require 'persp-overview)
(require 'vterm)

(defvar-local persp-overview-vterm--command nil
  "Command this vterm was created to run, shown as its description.")

(defun persp-overview-vterm--buffers ()
  "Return all vterm buffers, most recently used first."
  (seq-filter (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'vterm-mode))
              (buffer-list)))

(defun persp-overview-vterm--persp-buffers ()
  "Return the buffers of the current perspective."
  (persp-current-buffers))

(defun persp-overview-vterm--members ()
  "Return the vterm buffers of the current perspective, most recently used first."
  (let ((members (persp-overview-vterm--persp-buffers)))
    (seq-filter (lambda (buffer) (memq buffer members))
                (persp-overview-vterm--buffers))))

(defun persp-overview-vterm-active-buffer ()
  "Return the vterm buffer of the current perspective to go to first, or nil.

That is the most recently used one."
  (car (persp-overview-vterm--members)))

(defun persp-overview-vterm--active-p (buffer)
  "Return non-nil when BUFFER is the vterm to go to first."
  (eq buffer (persp-overview-vterm-active-buffer)))

(defun persp-overview-vterm--set-active (buffer)
  "Make BUFFER the most recently used vterm of the perspective, without showing it.

Emacs can only move a buffer to the end of its buffer list, so the
perspective's other vterms are moved there instead."
  (mapc #'bury-buffer (remq buffer (persp-overview-vterm--members))))

(defun persp-overview-vterm--read-command ()
  "Ask for a command to run in a new vterm, returning nil for a plain shell."
  (let ((command (string-trim
                  (read-shell-command "Run in new vterm (empty for a shell): "))))
    (unless (string-empty-p command)
      command)))

(defun persp-overview-vterm--create (command)
  "Create a vterm and return it, typing COMMAND into its shell when non-nil.

The shell stays alive after COMMAND finishes, and COMMAND is remembered
as the vterm's description.  A prefix argument makes `vterm' start a new
session rather than reuse one."
  (let ((buffer (vterm '(4))))
    (when command
      (with-current-buffer buffer
        (setq persp-overview-vterm--command command)
        (vterm-send-string command)
        (vterm-send-return)))
    buffer))

;;;###autoload
(defun persp-overview-vterm-new (&optional command)
  "Create a new vterm, running COMMAND in it when given.

With a prefix argument, ask for the command.  The overview shows it as
the vterm's description.

Example:

  (persp-overview-vterm-new \"npm run dev\")"
  (interactive (list (when current-prefix-arg
                       (persp-overview-vterm--read-command))))
  (persp-overview-vterm--create command))

;;;###autoload
(defun persp-overview-vterm-toggle (&optional new)
  "Show the active vterm of the perspective, or hide the one you are in.

From another buffer, switch to the active vterm, creating one if there
is none.  From a vterm, hide its window, as `agent-shell-toggle' does for
a shell.

With a prefix argument NEW, create a new vterm even when there is one,
asking for a command to run in it.  An empty answer starts a plain
shell.  From Lisp, a string NEW is the command to run.

Example:

  \\[persp-overview-vterm-toggle]                      show, or hide
  \\[universal-argument] \\[persp-overview-vterm-toggle]  start another one"
  (interactive "P")
  (cond (new
         (persp-overview-vterm--create
          (if (stringp new)
              new
            (persp-overview-vterm--read-command))))
        ((derived-mode-p 'vterm-mode)
         (quit-restore-window (selected-window) 'bury))
        ((persp-overview-vterm-active-buffer)
         (switch-to-buffer (persp-overview-vterm-active-buffer)))
        (t
         (persp-overview-vterm--create nil))))

(defun persp-overview-vterm--status (buffer)
  "Return \"Running\" or \"Exited\" for the vterm BUFFER."
  (if (process-live-p (get-buffer-process buffer))
      (propertize "Running" 'face 'success)
    (propertize "Exited" 'face 'shadow)))

(defun persp-overview-vterm--description (buffer)
  "Return the command BUFFER was started to run, else the directory it is in.

Example:

  \"npm run dev\"
  \"~/lib/emacs.d/\""
  (or (buffer-local-value 'persp-overview-vterm--command buffer)
      (abbreviate-file-name (buffer-local-value 'default-directory buffer))))

(persp-overview-register-source
 :source '((:name . "Terminal")
           (:key . "v")
           (:buffers . persp-overview-vterm--buffers)
           (:status . persp-overview-vterm--status)
           (:description . persp-overview-vterm--description)
           (:active-p . persp-overview-vterm--active-p)
           (:set-active . persp-overview-vterm--set-active)
           (:create . persp-overview-vterm-new)))

(provide 'persp-overview-vterm)

;;; persp-overview-vterm.el ends here
