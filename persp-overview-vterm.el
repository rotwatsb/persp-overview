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

;;;###autoload
(defun persp-overview-vterm-toggle (&optional new)
  "Switch to the active vterm of the perspective, or create one if there is none.

With a prefix argument NEW, create a new vterm even when there is one.

Example:

  \\[persp-overview-vterm-toggle]                      go to the active vterm
  \\[universal-argument] \\[persp-overview-vterm-toggle]  start another one"
  (interactive "P")
  (if-let* (((not new))
            (active (persp-overview-vterm-active-buffer)))
      (switch-to-buffer active)
    (vterm)))

(defun persp-overview-vterm--status (buffer)
  "Return \"Running\" or \"Exited\" for the vterm BUFFER."
  (if (process-live-p (get-buffer-process buffer))
      (propertize "Running" 'face 'success)
    (propertize "Exited" 'face 'shadow)))

(defun persp-overview-vterm--description (buffer)
  "Return the directory BUFFER is in, for example \"~/lib/emacs.d/\"."
  (abbreviate-file-name (buffer-local-value 'default-directory buffer)))

(persp-overview-register-source
 :source '((:name . "Terminal")
           (:key . "v")
           (:buffers . persp-overview-vterm--buffers)
           (:status . persp-overview-vterm--status)
           (:description . persp-overview-vterm--description)
           (:active-p . persp-overview-vterm--active-p)
           (:set-active . persp-overview-vterm--set-active)
           (:create . vterm)))

(provide 'persp-overview-vterm)

;;; persp-overview-vterm.el ends here
