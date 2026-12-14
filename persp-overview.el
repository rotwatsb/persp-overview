;;; persp-overview.el --- Sectioned overview of a perspective's buffers. -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Stephen Bradley

;; Author: Stephen Bradley
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit-section "4.0") (perspective "2.0"))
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
;; `persp-overview' opens a buffer for the current `perspective' with
;; one collapsible section per kind of buffer (agent-shell sessions,
;; vterm terminals, and so on), each listing its buffers with a status
;; and a short description.  From there, visit, kill or create buffers.
;;
;; Sources live in their own files, so this file depends on nothing but
;; `perspective' and `magit-section'.  Load `persp-overview-agent-shell'
;; and `persp-overview-vterm' to register theirs.
;;
;; A source is an alist:
;;
;;   ((:name . "Terminal")
;;    (:buffers . my-terminal-buffers)
;;    (:status . my-terminal-status)
;;    (:description . my-terminal-description)
;;    (:create . my-terminal-new))
;;
;; :name titles the section.  :buffers is a function of no arguments
;; returning candidate buffers (it need not know about perspectives).
;; Both are required.  :status and :description are functions of a buffer
;; returning a string or nil.  :create is an interactive command that
;; makes a new buffer.  :key is an optional single-character string that
;; jumps to the source's section, for example "v".  :rename is an
;; optional function of a buffer and a new name that renames the buffer,
;; for kinds that need more than `rename-buffer'.  :active-p is an
;; optional function of a buffer that is non-nil for the buffer the kind's
;; commands go to first, and :set-active an optional function of a buffer
;; that makes it so.  :peers is an optional function of a buffer returning
;; the buffers `persp-overview-cycle-next' steps through from it; it
;; defaults to the source's buffers in the current perspective.
;;
;; A kind can also list things that are not buffers yet, such as a session
;; that is running elsewhere and has nothing attached in Emacs.
;; :placeholders is a function of a perspective name returning alists with
;; :name and optionally :description.  :placeholder-status is the word
;; shown for them, "Detached" by default.  :open-placeholder and
;; :kill-placeholder are functions of such an alist that open or kill it.
;; :detach is an optional function of a buffer that detaches it from what
;; keeps it alive, without ending that.  :save-description is an optional
;; function of a buffer and the description the user gave it, or nil once
;; they cleared it, so that a kind can keep it somewhere that outlives the
;; buffer.

;;; Code:

(require 'map)
(require 'magit-section)
(require 'perspective)
(require 'seq)
(require 'subr-x)

(defvar persp-overview--sources nil
  "Registered sources, in display order.  See `persp-overview-register-source'.")

(defvar persp-overview--refresh-timer nil
  "Timer coalescing calls to `persp-overview-refresh'.")

(defvar-local persp-overview--persp-name nil
  "Name of the perspective the current overview buffer shows.")

(defvar-local persp-overview--description nil
  "Description the user gave this buffer, overriding its source's.")

(defvar-local persp-overview--origin nil
  "Buffer that was current when the current overview buffer was opened.")

(defvar persp-overview-mode-map)

(cl-defun persp-overview-register-source (&key source)
  "Register SOURCE, replacing any registered source with the same :name.

When SOURCE has a :key, bind it in `persp-overview-mode-map' to jump to
the source's section.  Signal an error if the key is already taken.

See the Commentary of `persp-overview' for the shape of SOURCE.

Example:

  (persp-overview-register-source
   :source \\='((:name . \"Terminal\")
              (:buffers . my-terminal-buffers)
              (:key . \"t\")))"
  (unless (map-elt source :name)
    (error "Source is missing :name"))
  (unless (map-elt source :buffers)
    (error "Source %s is missing :buffers" (map-elt source :name)))
  (when-let* ((key (map-elt source :key)))
    (unless (and (memq (keymap-lookup persp-overview-mode-map key nil t)
                       '(nil undefined persp-overview-jump))
                 (not (seq-find (lambda (other)
                                  (and (equal (map-elt other :key) key)
                                       (not (equal (map-elt other :name)
                                                   (map-elt source :name)))))
                                persp-overview--sources)))
      (error "Key %s of source %s is already bound" key (map-elt source :name)))
    (keymap-set persp-overview-mode-map key #'persp-overview-jump))
  (setq persp-overview--sources
        (append (seq-remove (lambda (registered)
                              (equal (map-elt registered :name)
                                     (map-elt source :name)))
                            persp-overview--sources)
                (list source))))

(defun persp-overview--source-named (name)
  "Return the registered source called NAME."
  (seq-find (lambda (source)
              (equal (map-elt source :name) name))
            persp-overview--sources))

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

(defun persp-overview--groups ()
  "Return the non-empty groups of the perspective this buffer shows.

There is one group per source, in registration order, for example:

  (((:source . ((:name . \"Terminal\") ...))
    (:buffers . (#<buffer *vterm-emacs.d*>))
    (:placeholders . nil)))"
  (let ((members (persp-overview--persp-buffers persp-overview--persp-name)))
    (seq-keep
     (lambda (source)
       (let ((buffers (seq-filter
                       (lambda (buffer)
                         (and (buffer-live-p buffer)
                              (memq buffer members)))
                       (funcall (map-elt source :buffers))))
             (placeholders (when-let* ((function (map-elt source :placeholders)))
                             (funcall function persp-overview--persp-name))))
         (when (or buffers placeholders)
           (list (cons :source source)
                 (cons :buffers buffers)
                 (cons :placeholders placeholders)))))
     persp-overview--sources)))

(cl-defun persp-overview--description (&key source buffer)
  "Return the description of BUFFER, owned by SOURCE.

The description the user set wins over the source's."
  (or (buffer-local-value 'persp-overview--description buffer)
      (persp-overview--field source :description buffer)))

(defun persp-overview--active-p (source buffer)
  "Return non-nil when SOURCE says BUFFER is the one its commands go to first."
  (when-let* ((function (map-elt source :active-p)))
    (funcall function buffer)))

(cl-defun persp-overview--row (&key source buffer)
  "Return the text of BUFFER's row, owned by SOURCE.

The active buffer is marked, and the others are indented to match, for
example:

  \"▶ *vterm-emacs.d*    Running     ~/lib/emacs.d/\""
  (concat (if (persp-overview--active-p source buffer)
              (propertize "▶ " 'face 'success)
            "  ")
          (truncate-string-to-width (buffer-name buffer) 48 nil ?\s "…")
          "  "
          (truncate-string-to-width
           (persp-overview--field source :status buffer) 10 nil ?\s)
          "  "
          (persp-overview--description :source source :buffer buffer)))

(defun persp-overview--placeholder-status (source)
  "Return the word SOURCE's placeholders carry, \"Detached\" by default."
  (or (map-elt source :placeholder-status) "Detached"))

(defun persp-overview--placeholder-row (source placeholder)
  "Return the text of PLACEHOLDER's row, owned by SOURCE, for example:

  \"  work                                             Detached    On the server\""
  (concat "  "
          (truncate-string-to-width (map-elt placeholder :name) 48 nil ?\s "…")
          "  "
          (truncate-string-to-width
           (propertize (persp-overview--placeholder-status source) 'face 'shadow)
           10 nil ?\s)
          "  "
          (or (map-elt placeholder :description) "")))

(defun persp-overview--heading (source buffers placeholders)
  "Return the heading of SOURCE's section, counting BUFFERS and PLACEHOLDERS.

Example:

  \"Rex (2, 1 detached)\""
  (propertize (if placeholders
                  (format "%s (%d, %d %s)" (map-elt source :name)
                          (length buffers) (length placeholders)
                          (downcase (persp-overview--placeholder-status source)))
                (format "%s (%d)" (map-elt source :name) (length buffers)))
              'font-lock-face 'magit-section-heading))

(defun persp-overview--insert-group (group)
  "Insert the section for GROUP, an element of `persp-overview--groups'."
  (let ((source (map-elt group :source))
        (buffers (map-elt group :buffers))
        (placeholders (map-elt group :placeholders)))
    (magit-insert-section (persp-overview-kind (map-elt source :name))
      (magit-insert-heading
        (persp-overview--heading source buffers placeholders))
      (dolist (buffer buffers)
        (magit-insert-section (persp-overview-buffer buffer)
          (insert (persp-overview--row :source source :buffer buffer) "\n")))
      (dolist (placeholder placeholders)
        (magit-insert-section (persp-overview-placeholder placeholder)
          (insert (persp-overview--placeholder-row source placeholder) "\n")))
      (insert "\n"))))

(defun persp-overview--render ()
  "Insert the sections of the overview at point."
  (magit-insert-section (persp-overview-root)
    (if-let* ((groups (persp-overview--groups)))
        (mapc #'persp-overview--insert-group groups)
      (insert "No buffers in this perspective.  Press c to create one.\n"))))

(defun persp-overview--revert (&rest _)
  "Redraw the overview, keeping point on the same section when it survives."
  (let* ((inhibit-read-only t)
         (section (and magit-root-section (magit-current-section)))
         (position (and section (magit-section-get-relative-position section))))
    (erase-buffer)
    (persp-overview--render)
    (if section
        (magit-section-goto-successor section (car position) (cadr position))
      (goto-char (point-min)))))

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
  (or (magit-section-value-if 'persp-overview-buffer)
      (if (magit-section-value-if 'persp-overview-placeholder)
          (user-error "Nothing is attached here; RET opens it, k kills it")
        (user-error "No buffer on this line"))))

(defun persp-overview--placeholder-at-point ()
  "Return the placeholder on the current line, or nil."
  (magit-section-value-if 'persp-overview-placeholder))

(defun persp-overview--kind-section ()
  "Return the section for the kind that point is in, or nil."
  (when-let* ((section (and magit-root-section (magit-current-section))))
    (while (and section (not (eq (oref section type) 'persp-overview-kind)))
      (setq section (oref section parent)))
    section))

(defun persp-overview--source-at-point ()
  "Return the source of the section that point is in, or nil."
  (when-let* ((section (persp-overview--kind-section)))
    (persp-overview--source-named (oref section value))))

(defun persp-overview-visit ()
  "Visit the buffer on the current line, or toggle the section at a heading.

On a placeholder, open it as its source says, for example by attaching a
session."
  (interactive)
  (cond ((magit-section-value-if 'persp-overview-buffer)
         (pop-to-buffer-same-window (persp-overview--buffer-at-point)))
        ((persp-overview--placeholder-at-point)
         (if-let* ((open (map-elt (persp-overview--source-at-point)
                                  :open-placeholder)))
             (funcall open (persp-overview--placeholder-at-point))
           (user-error "This cannot be opened")))
        (t
         (magit-section-toggle (magit-current-section)))))

(defun persp-overview-visit-other-window ()
  "Visit the buffer on the current line in another window."
  (interactive)
  (pop-to-buffer (persp-overview--buffer-at-point)))

(defun persp-overview--kill-prompt (source buffer)
  "Return the question that asks whether to kill BUFFER, owned by SOURCE.

Example:

  \"Kill Terminal *vterm-emacs.d* (Running)? \""
  (let ((status (substring-no-properties
                 (persp-overview--field source :status buffer))))
    (format "Kill %s %s%s? "
            (map-elt source :name)
            (buffer-name buffer)
            (if (string-empty-p status)
                ""
              (format " (%s)" status)))))

(defun persp-overview--kill-placeholder (source placeholder)
  "Kill PLACEHOLDER, owned by SOURCE, after asking."
  (let ((kill (or (map-elt source :kill-placeholder)
                  (user-error "This cannot be killed")))
        (name (map-elt placeholder :name)))
    (when (y-or-n-p (format "Kill %s %s (%s)? " (map-elt source :name) name
                            (persp-overview--placeholder-status source)))
      (funcall kill placeholder)
      (message "Killed %s" name)
      (revert-buffer nil t))))

(defun persp-overview-kill ()
  "Kill the buffer on the current line, after asking.

Killing an agent-shell ends its session, and killing a terminal ends its
process.  The confirmation here replaces Emacs's own question about a
running process, so there is only one.  On a placeholder, such as a
detached session, kill the thing itself."
  (interactive)
  (if-let* ((placeholder (persp-overview--placeholder-at-point)))
      (persp-overview--kill-placeholder (persp-overview--source-at-point)
                                        placeholder)
    (let* ((buffer (persp-overview--buffer-at-point))
           (name (buffer-name buffer)))
      (when (y-or-n-p (persp-overview--kill-prompt
                       (persp-overview--source-at-point) buffer))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (if (kill-buffer buffer)
            (message "Killed %s" name)
          (message "%s was not killed" name))
        (revert-buffer nil t)))))

(defun persp-overview-detach ()
  "Detach the buffer on the current line from what keeps it alive.

This drops the buffer but leaves whatever it showed running, such as a
Rex session, which then appears as a placeholder to attach again."
  (interactive)
  (let* ((buffer (persp-overview--buffer-at-point))
         (name (buffer-name buffer))
         (detach (or (map-elt (persp-overview--source-at-point) :detach)
                     (user-error "This kind of buffer cannot be detached"))))
    (funcall detach buffer)
    (message "Detached %s" name)
    (persp-overview-refresh)))

(defun persp-overview-create ()
  "Create a buffer from the source at point, else ask which source to use."
  (interactive)
  (let* ((at-point (persp-overview--source-at-point))
         (names (seq-map (lambda (source) (map-elt source :name))
                         (seq-filter (lambda (source) (map-elt source :create))
                                     persp-overview--sources)))
         (name (cond ((and at-point (map-elt at-point :create))
                      (map-elt at-point :name))
                     ((null names)
                      (user-error "No source can create buffers"))
                     ((null (cdr names))
                      (car names))
                     (t
                      (completing-read "Create: " names nil t)))))
    (call-interactively (map-elt (persp-overview--source-named name) :create))
    (persp-overview-refresh)))

(defun persp-overview--rename-buffer (buffer name)
  "Rename BUFFER to NAME, making it unique when NAME is taken."
  (with-current-buffer buffer
    (rename-buffer name t)))

(defun persp-overview-rename ()
  "Rename the buffer on the current line.

A source can supply its own :rename for kinds that `rename-buffer' would
break."
  (interactive)
  (let* ((buffer (persp-overview--buffer-at-point))
         (name (string-trim (read-string "Rename buffer: " (buffer-name buffer)))))
    (when (string-empty-p name)
      (user-error "Name shouldn't be empty"))
    (funcall (or (map-elt (persp-overview--source-at-point) :rename)
                 #'persp-overview--rename-buffer)
             buffer name)
    (revert-buffer nil t)))

(defun persp-overview-edit-description ()
  "Edit the description of the buffer on the current line.

An empty description, or one equal to the source's own, restores the
source's description from then on.  A source that keeps descriptions
beyond the buffer is told, through its :save-description."
  (interactive)
  (let* ((buffer (persp-overview--buffer-at-point))
         (source (persp-overview--source-at-point))
         (own (persp-overview--field source :description buffer))
         (description (string-trim
                       (read-string "Description: "
                                    (persp-overview--description
                                     :source source :buffer buffer)))))
    (with-current-buffer buffer
      (setq persp-overview--description
            (unless (member description (list "" own))
              description)))
    (when-let* ((save (map-elt source :save-description)))
      (funcall save buffer (buffer-local-value 'persp-overview--description buffer)))
    (revert-buffer nil t)))

(defun persp-overview-set-active ()
  "Make the buffer on the current line the one its kind's commands go to first.

This does not display the buffer."
  (interactive)
  (let ((buffer (persp-overview--buffer-at-point))
        (set-active (map-elt (persp-overview--source-at-point) :set-active)))
    (unless set-active
      (user-error "This kind of buffer has no active buffer"))
    (funcall set-active buffer)
    (revert-buffer nil t)
    (message "%s is now active" (buffer-name buffer))))

(defun persp-overview--move-within-section (direction)
  "Move to the next or previous buffer, DIRECTION being `next' or `prev'.

Movement stops at the first and last buffer of the section.  From a
heading, `next' moves to the section's first buffer."
  (let* ((section (and magit-root-section (magit-current-section)))
         (target (pcase (and section (oref section type))
                   ((or 'persp-overview-buffer 'persp-overview-placeholder)
                    (car (magit-section-siblings section direction)))
                   ('persp-overview-kind
                    (when (eq direction 'next)
                      (magit-section-show section)
                      (car (oref section children)))))))
    (unless target
      (user-error "No %s buffer in this section"
                  (if (eq direction 'next) "next" "previous")))
    (magit-section-goto target)))

(defun persp-overview-next-buffer ()
  "Move to the next buffer in this section."
  (interactive)
  (persp-overview--move-within-section 'next))

(defun persp-overview-previous-buffer ()
  "Move to the previous buffer in this section."
  (interactive)
  (persp-overview--move-within-section 'prev))

(defun persp-overview-next-section ()
  "Move to the heading of the next section."
  (interactive)
  (let ((kind (persp-overview--kind-section)))
    (magit-section-goto
     (or (if kind
             (car (magit-section-siblings kind 'next))
           (and magit-root-section (car (oref magit-root-section children))))
         (user-error "No next section")))))

(defun persp-overview-previous-section ()
  "Move to the heading of the previous section."
  (interactive)
  (magit-section-goto
   (or (when-let* ((kind (persp-overview--kind-section)))
         (car (magit-section-siblings kind 'prev)))
       (user-error "No previous section"))))

(defun persp-overview--goto-source (name)
  "Move to the first buffer of the section called NAME.

Land on the section's heading instead when it is collapsed."
  (let ((section (and magit-root-section
                      (seq-find (lambda (child)
                                  (equal (oref child value) name))
                                (oref magit-root-section children)))))
    (unless section
      (user-error "No %s buffers in this perspective" name))
    (magit-section-goto (or (and (not (oref section hidden))
                                 (car (oref section children)))
                            section))))

(defun persp-overview-jump ()
  "Move to the section of the source bound to the key just typed."
  (interactive)
  (let ((source (seq-find (lambda (source)
                            (equal (map-elt source :key)
                                   (string last-command-event)))
                          persp-overview--sources)))
    (unless source
      (user-error "No source is bound to %c" last-command-event))
    (persp-overview--goto-source (map-elt source :name))))

(defun persp-overview-return ()
  "Return to the buffer that was current when the overview was opened.

Quit the overview instead when that buffer has been killed."
  (interactive)
  (if (buffer-live-p persp-overview--origin)
      (switch-to-buffer persp-overview--origin)
    (quit-window)))

(defun persp-overview--source-of (buffer)
  "Return the registered source that BUFFER belongs to, or nil."
  (seq-find (lambda (source)
              (memq buffer (funcall (map-elt source :buffers))))
            persp-overview--sources))

(defun persp-overview--peers (source buffer)
  "Return the buffers of SOURCE that BUFFER cycles through, sorted by name.

Without a :peers function, those are SOURCE's buffers in the current
perspective.

Example:

  (persp-overview--peers source (current-buffer))
  => (#<buffer *vterm-a*> #<buffer *vterm-b*>)"
  (sort (seq-filter
         #'buffer-live-p
         (if-let* ((function (map-elt source :peers)))
             (funcall function buffer)
           (let ((members (persp-overview--persp-buffers (persp-current-name))))
             (seq-filter (lambda (candidate) (memq candidate members))
                         (funcall (map-elt source :buffers))))))
        (lambda (a b)
          (string< (buffer-name a) (buffer-name b)))))

(defun persp-overview--cycle (direction)
  "Switch DIRECTION (1 or -1) places along the current buffer's peers.

The order is by buffer name, so it does not change as buffers are used."
  (let* ((source (or (persp-overview--source-of (current-buffer))
                     (user-error "Not in a buffer of a registered kind")))
         (peers (persp-overview--peers source (current-buffer)))
         (index (seq-position peers (current-buffer))))
    (unless peers
      (user-error "No %s buffers to cycle through" (map-elt source :name)))
    (switch-to-buffer
     (nth (cond (index (mod (+ index direction) (length peers)))
                ((> direction 0) 0)
                (t (1- (length peers))))
          peers))))

;;;###autoload
(defun persp-overview-cycle-next ()
  "Switch to the next buffer of the current buffer's kind.

Peers are the kind's buffers in the current perspective, in name order."
  (interactive)
  (persp-overview--cycle 1))

;;;###autoload
(defun persp-overview-cycle-prev ()
  "Switch to the previous buffer of the current buffer's kind.

Peers are the kind's buffers in the current perspective, in name order."
  (interactive)
  (persp-overview--cycle -1))

(defvar-keymap persp-overview-mode-map
  :doc "Keymap for `persp-overview-mode'."
  "RET" #'persp-overview-visit
  "o" #'persp-overview-return
  "C-o" #'persp-overview-visit-other-window
  "k" #'persp-overview-kill
  "R" #'persp-overview-rename
  "d" #'persp-overview-detach
  "e" #'persp-overview-edit-description
  "c" #'persp-overview-create
  "m" #'persp-overview-set-active
  "g" #'revert-buffer
  "q" #'quit-window
  "n" #'persp-overview-next-buffer
  "p" #'persp-overview-previous-buffer
  "M-n" #'persp-overview-next-section
  "M-p" #'persp-overview-previous-section)

(define-derived-mode persp-overview-mode magit-section-mode "Persp-Overview"
  "Major mode listing the buffers of one perspective, a section per kind.

\\{persp-overview-mode-map}"
  (setq-local revert-buffer-function #'persp-overview--revert)
  (add-hook 'persp-switch-hook #'persp-overview-refresh)
  (add-hook 'persp-activated-hook #'persp-overview-refresh))

;;;###autoload
(defun persp-overview ()
  "Show the buffers of the current perspective, a section per kind.

The overview opens in the selected window.  \\<persp-overview-mode-map>\\[persp-overview-return] there
returns to the buffer it was opened from.  New buffers it creates start in
that buffer's directory."
  (interactive)
  (unless (bound-and-true-p persp-mode)
    (user-error "Enable `persp-mode' first"))
  (let* ((name (persp-current-name))
         (directory default-directory)
         (overview (get-buffer-create (format "*persp-overview: %s*" name)))
         (origin (if (eq overview (current-buffer))
                     (buffer-local-value 'persp-overview--origin overview)
                   (current-buffer))))
    (with-current-buffer overview
      (unless (derived-mode-p 'persp-overview-mode)
        (persp-overview-mode))
      (setq persp-overview--persp-name name)
      (setq persp-overview--origin origin)
      (setq default-directory directory)
      (revert-buffer nil t)
      (pop-to-buffer-same-window (current-buffer)))))

(provide 'persp-overview)

;;; persp-overview.el ends here
