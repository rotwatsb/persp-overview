;;; persp-overview.el --- Overview of a perspective's shell-like buffers. -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Stephen Bradley

;; Author: Stephen Bradley
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (perspective "2.0"))
;; Keywords: convenience, tools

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
;; `persp-overview' opens a table of the buffers in the current
;; `perspective' that belong to a registered source (agent-shell
;; sessions, vterm terminals, and so on), with a status and a short
;; description for each.  From the table, visit, kill or create buffers.
;;
;; Sources live in their own files, so this file depends on nothing but
;; `perspective'.  Load `persp-overview-agent-shell' and
;; `persp-overview-vterm' to register theirs.
;;
;; A source is an alist:
;;
;;   ((:name . "Terminal")
;;    (:buffers . my-terminal-buffers)
;;    (:status . my-terminal-status)
;;    (:description . my-terminal-description)
;;    (:create . my-terminal-new))
;;
;; :name is required.  :buffers is a function of no arguments returning
;; candidate buffers (it need not know about perspectives).  :status and
;; :description are functions of a buffer returning a string or nil.
;; :create is an interactive command that makes a new buffer.

;;; Code:

(require 'map)
(require 'perspective)
(require 'seq)
(require 'tabulated-list)

(defvar persp-overview--sources nil
  "Registered sources, in display order.  See `persp-overview-register-source'.")

(defvar persp-overview--refresh-timer nil
  "Timer coalescing calls to `persp-overview-refresh'.")

(defvar-local persp-overview--persp-name nil
  "Name of the perspective the current overview buffer shows.")

(cl-defun persp-overview-register-source (&key source)
  "Register SOURCE, replacing any registered source with the same :name.

See the Commentary of `persp-overview' for the shape of SOURCE.

Example:

  (persp-overview-register-source
   :source \\='((:name . \"Terminal\")
              (:buffers . my-terminal-buffers)))"
  (unless (map-elt source :name)
    (error "Source is missing :name"))
  (setq persp-overview--sources
        (append (seq-remove (lambda (registered)
                              (equal (map-elt registered :name)
                                     (map-elt source :name)))
                            persp-overview--sources)
                (list source))))

(defun persp-overview--persp-buffers (name)
  "Return the live buffers belonging to the perspective called NAME."
  (when-let* ((persp (gethash name (perspectives-hash))))
    (seq-filter #'buffer-live-p (persp-buffers persp))))

(defun persp-overview--field (source key buffer)
  "Return SOURCE's KEY function applied to BUFFER, or \"\" when absent.

Example:

  (persp-overview--field \\='((:status . (lambda (_) \"Ready\"))) :status buffer)
  => \"Ready\""
  (or (when-let* ((function (map-elt source key)))
        (funcall function buffer))
      ""))

(cl-defun persp-overview--entry (&key source buffer)
  "Return the `tabulated-list-entries' item for BUFFER, owned by SOURCE.

The id is (BUFFER . SOURCE-NAME), for example:

  (#<buffer *vterm-emacs.d*> . \"Terminal\")"
  (list (cons buffer (map-elt source :name))
        (vector (map-elt source :name)
                (buffer-name buffer)
                (persp-overview--field source :status buffer)
                (persp-overview--field source :description buffer))))

(defun persp-overview--entries ()
  "Return `tabulated-list-entries' for the perspective this buffer shows.

Rows are grouped by source, in registration order."
  (let ((members (persp-overview--persp-buffers persp-overview--persp-name)))
    (seq-mapcat
     (lambda (source)
       (seq-map (lambda (buffer)
                  (persp-overview--entry :source source :buffer buffer))
                (seq-filter (lambda (buffer)
                              (and (buffer-live-p buffer)
                                   (memq buffer members)))
                            (funcall (map-elt source :buffers)))))
     persp-overview--sources)))

(defun persp-overview--refresh-now ()
  "Revert every overview buffer currently shown in a window."
  (setq persp-overview--refresh-timer nil)
  (dolist (buffer (buffer-list))
    (when (and (eq (buffer-local-value 'major-mode buffer) 'persp-overview-mode)
               (get-buffer-window buffer t))
      (with-current-buffer buffer
        (revert-buffer nil t)))))

(defun persp-overview-refresh ()
  "Refresh visible overview buffers soon, coalescing bursts of calls.

Sources call this when a buffer's status changes."
  (unless persp-overview--refresh-timer
    (setq persp-overview--refresh-timer
          (run-with-timer 0.2 nil #'persp-overview--refresh-now))))

(defun persp-overview--buffer-at-point ()
  "Return the buffer on the current line, or signal a `user-error'."
  (or (car (tabulated-list-get-id))
      (user-error "No buffer on this line")))

(defun persp-overview-visit ()
  "Visit the buffer on the current line in this window."
  (interactive)
  (pop-to-buffer-same-window (persp-overview--buffer-at-point)))

(defun persp-overview-visit-other-window ()
  "Visit the buffer on the current line in another window."
  (interactive)
  (pop-to-buffer (persp-overview--buffer-at-point)))

(defun persp-overview-kill ()
  "Kill the buffer on the current line."
  (interactive)
  (kill-buffer (persp-overview--buffer-at-point))
  (revert-buffer nil t))

(defun persp-overview--source-named (name)
  "Return the registered source called NAME."
  (seq-find (lambda (source)
              (equal (map-elt source :name) name))
            persp-overview--sources))

(defun persp-overview-create ()
  "Create a new buffer from a source, asking which when there are several."
  (interactive)
  (let* ((names (seq-map (lambda (source) (map-elt source :name))
                         (seq-filter (lambda (source) (map-elt source :create))
                                     persp-overview--sources)))
         (name (cond ((null names)
                      (user-error "No source can create buffers"))
                     ((null (cdr names))
                      (car names))
                     (t
                      (completing-read "Create: " names nil t)))))
    (call-interactively (map-elt (persp-overview--source-named name) :create))
    (persp-overview-refresh)))

(defvar-keymap persp-overview-mode-map
  :doc "Keymap for `persp-overview-mode'."
  "RET" #'persp-overview-visit
  "o" #'persp-overview-visit-other-window
  "k" #'persp-overview-kill
  "c" #'persp-overview-create
  "n" #'next-line
  "p" #'previous-line)

(define-derived-mode persp-overview-mode tabulated-list-mode "Persp-Overview"
  "Major mode listing the buffers of one perspective.

\\{persp-overview-mode-map}"
  (setq tabulated-list-format [("Kind" 12 t)
                               ("Buffer" 48 t)
                               ("Status" 10 t)
                               ("Description" 0 nil)])
  (setq tabulated-list-entries #'persp-overview--entries)
  (tabulated-list-init-header)
  (add-hook 'persp-switch-hook #'persp-overview-refresh)
  (add-hook 'persp-activated-hook #'persp-overview-refresh))

;;;###autoload
(defun persp-overview ()
  "Show the buffers of the current perspective, grouped by kind.

The overview opens in the selected window.  New buffers it creates start
in the directory of the buffer it was opened from."
  (interactive)
  (unless (bound-and-true-p persp-mode)
    (user-error "Enable `persp-mode' first"))
  (let ((name (persp-current-name))
        (directory default-directory))
    (with-current-buffer (get-buffer-create (format "*persp-overview: %s*" name))
      (unless (derived-mode-p 'persp-overview-mode)
        (persp-overview-mode))
      (setq persp-overview--persp-name name)
      (setq default-directory directory)
      (revert-buffer nil t)
      (pop-to-buffer-same-window (current-buffer)))))

(provide 'persp-overview)

;;; persp-overview.el ends here
