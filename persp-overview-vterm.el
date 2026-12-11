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
  "Return all vterm buffers."
  (seq-filter (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'vterm-mode))
              (buffer-list)))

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
           (:create . vterm)))

(provide 'persp-overview-vterm)

;;; persp-overview-vterm.el ends here
