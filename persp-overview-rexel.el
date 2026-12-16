;;; persp-overview-rexel.el --- Rex source for persp-overview. -*- lexical-binding: t; -*-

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
;; Registers the terminals of `rexel' (the Rex multiplexer client for
;; Emacs) as a `persp-overview' source.
;;
;; One Rex session belongs to each perspective, labelled with the
;; perspective's name (see `persp-overview-rexel-session-label').  Its
;; terminals are the rows of the kind.  A session that is running on the
;; Rex server with nothing attached in Emacs, such as after a restart,
;; is listed as a detached placeholder, and RET attaches it.
;;
;; Loading this file loads neither rexel nor Ghostel's native module, so
;; the overview can list detached sessions before anything is attached.
;; Sessions are found with the `rex' command.

;;; Code:

(require 'json)
(require 'map)
(require 'persp-overview)
(require 'seq)
(require 'subr-x)

(defvar ghostel-title)
(defvar rexel-default-session-function)
(defvar rexel-program)

(declare-function ghostel-command-running-p "ghostel")
(declare-function ghostel-status-buffer-state "ghostel-status")
(declare-function projectile-project-root "projectile")
(declare-function rexel "rexel")
(declare-function rexel-block-buffer "rexel")
(declare-function rexel-block-buffers "rexel")
(declare-function rexel-block-id "rexel")
(declare-function rexel-block-live-p "rexel")
(declare-function rexel-block-p "rexel")
(declare-function rexel-detach "rexel")
(declare-function rexel-session-id "rexel")
(declare-function rexel-session-label "rexel")

(defconst persp-overview-rexel--app-program
  "/Applications/Rex.app/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex"
  "Where the Rex app keeps the `rex' command on macOS.")

(defconst persp-overview-rexel--run-script
  "eval \"$1\"; exec \"${SHELL:-/bin/sh}\" -i"
  "Shell script that runs its first argument and then keeps a shell open.")

(defvar-local persp-overview-rexel--command nil
  "Command this Rex terminal was created to run, shown as its description.")

(defconst persp-overview-rexel--default-label "shell"
  "The label Rex gives a terminal nobody has named.")

(defconst persp-overview-rexel--shell-names
  '("zsh" "bash" "fish" "sh" "dash" "ksh" "tcsh" "nu" "login" "rex")
  "Names of foreground processes that mean a terminal is at its prompt.")

(defvar persp-overview-rexel--sessions-cache nil
  "Cons of the time the sessions were listed and the sessions, or nil.")

(defvar persp-overview-rexel--labels-cache nil
  "Alist of session ID to a cons of the time and an alist of block ID to label.")

(defvar persp-overview-rexel--programs-cache nil
  "Alist of block ID to a cons of the time it was asked and its program name.")

(defvar persp-overview-rexel--titles-cache nil
  "Alist of block ID to a cons of the time it was asked and its title.")

(defun persp-overview-rexel--program ()
  "Return the `rex' command to run, or nil when there is none."
  (or (executable-find (if (boundp 'rexel-program) rexel-program "rex"))
      (and (file-executable-p persp-overview-rexel--app-program)
           persp-overview-rexel--app-program)))

(defun persp-overview-rexel--call (&rest arguments)
  "Run `rex' with ARGUMENTS and return its output, or nil when it fails.

A missing server is not started, and a slow one is given up on, so the
overview never waits long or starts anything by being opened."
  (when-let* ((program (persp-overview-rexel--program)))
    (with-temp-buffer
      (when (eq 0 (apply #'call-process program nil (list (current-buffer) nil) nil
                         "--autostart=false" "--timeout" "3s" arguments))
        (buffer-string)))))

(defun persp-overview-rexel--parse-sessions (output)
  "Return the sessions in OUTPUT, the JSON of `rex ls --json'.

Example:

  (persp-overview-rexel--parse-sessions
   \"{\\\"sessions\\\": [{\\\"session_id\\\": \\\"session:1\\\", \\\"label\\\": \\\"work\\\"}]}\")
  => (((session_id . \"session:1\") (label . \"work\")))"
  (when output
    (alist-get 'sessions
               (ignore-errors
                 (json-parse-string output :object-type 'alist :array-type 'list
                                              :null-object nil :false-object nil)))))

(defun persp-overview-rexel--list-sessions ()
  "Return the sessions on the Rex server, asking it."
  (persp-overview-rexel--parse-sessions
   (persp-overview-rexel--call "ls" "--json")))

(defun persp-overview-rexel--sessions ()
  "Return the sessions on the Rex server, asking at most every two seconds.

Redrawing the overview happens often and each question starts a process."
  (if (and persp-overview-rexel--sessions-cache
           (< (float-time (time-since (car persp-overview-rexel--sessions-cache)))
              2))
      (cdr persp-overview-rexel--sessions-cache)
    (let ((sessions (persp-overview-rexel--list-sessions)))
      (setq persp-overview-rexel--sessions-cache (cons (current-time) sessions))
      sessions)))

(defun persp-overview-rexel--forget-sessions ()
  "Make the next question about sessions, labels and programs ask the server."
  (setq persp-overview-rexel--sessions-cache nil
        persp-overview-rexel--labels-cache nil
        persp-overview-rexel--programs-cache nil
        persp-overview-rexel--titles-cache nil))

(defun persp-overview-rexel--parse-labels (output)
  "Return an alist of block ID to label from OUTPUT, the JSON of `rex block ls'.

Example:

  (persp-overview-rexel--parse-labels
   \"[{\\\"block_id\\\": \\\"block:1\\\", \\\"label\\\": \\\"make watch\\\"}]\")
  => ((\"block:1\" . \"make watch\"))"
  (when-let* ((data (and output
                         (ignore-errors
                           (json-parse-string output :object-type 'alist
                                              :array-type 'list
                                              :null-object nil :false-object nil)))))
    (seq-keep (lambda (block)
                (when-let* ((id (alist-get 'block_id block)))
                  (cons id (alist-get 'label block))))
              (if (consp (caar data)) data (alist-get 'blocks data)))))

(defun persp-overview-rexel--session-labels (session-id)
  "Return the labels of the blocks of SESSION-ID, an alist of block ID to label.

The server is asked at most every two seconds.  It lists the blocks of
one session at a time."
  (let ((cached (assoc session-id persp-overview-rexel--labels-cache)))
    (if (and cached (< (float-time (time-since (cadr cached))) 2))
        (cddr cached)
      (let ((labels (persp-overview-rexel--parse-labels
                     (persp-overview-rexel--call "block" "ls" "-s" session-id "--json"))))
        (setf (alist-get session-id persp-overview-rexel--labels-cache nil nil #'equal)
              (cons (current-time) labels))
        labels))))

(defun persp-overview-rexel--block-id (buffer)
  "Return the ID of the Rex block BUFFER shows, or nil."
  (and (featurep 'rexel)
       (rexel-block-id buffer)))

(defun persp-overview-rexel--session-id (buffer)
  "Return the ID of the Rex session BUFFER's block belongs to, or nil."
  (and (featurep 'rexel)
       (rexel-session-id buffer)))

(defun persp-overview-rexel--label (buffer)
  "Return the label of BUFFER's block on the server, unless nobody named it.

A label outlives Emacs, so it is where a description is kept: a terminal
started with a command carries it, and an edited description is saved to it.

Example:

  \"make watch\""
  (when-let* ((id (persp-overview-rexel--block-id buffer))
              (session (persp-overview-rexel--session-id buffer))
              (label (cdr (assoc id (persp-overview-rexel--session-labels session))))
              ((not (member label (list "" persp-overview-rexel--default-label)))))
    label))

(defun persp-overview-rexel--parse-program (output)
  "Return the program running in the terminal that OUTPUT describes, or nil.

OUTPUT is the JSON of the block's `process' method.  A shell at its prompt
is not a program.  The program is named by its script, else its name.

Example:

  (persp-overview-rexel--parse-program
   \"{\\\"foreground\\\": {\\\"name\\\": \\\"node\\\", \\\"script\\\": \\\"/app/vite.js\\\"}}\")
  => \"vite.js\""
  (when-let* ((data (and output
                         (ignore-errors
                           (json-parse-string output :object-type 'alist
                                              :array-type 'list
                                              :null-object nil :false-object nil))))
              (foreground (alist-get 'foreground (or (alist-get 'result data) data)))
              (name (alist-get 'name foreground))
              ((not (member name persp-overview-rexel--shell-names))))
    (if-let* ((script (alist-get 'script foreground)))
        (file-name-nondirectory script)
      name)))

(defun persp-overview-rexel--running-program (buffer)
  "Return the program running in BUFFER's terminal, if it is not a shell.

The server is asked at most every three seconds."
  (when-let* ((id (persp-overview-rexel--block-id buffer)))
    (let ((cached (assoc id persp-overview-rexel--programs-cache)))
      (if (and cached (< (float-time (time-since (cadr cached))) 3))
          (cddr cached)
        (let ((program (persp-overview-rexel--parse-program
                        (persp-overview-rexel--call "block" "call" "-b" id "process"))))
          (setf (alist-get id persp-overview-rexel--programs-cache nil nil #'equal)
                (cons (current-time) program))
          program)))))

(defun persp-overview-rexel--buffers ()
  "Return the Rex terminal buffers, most recently used first."
  (when (featurep 'rexel)
    (rexel-block-buffers)))

(defun persp-overview-rexel--in-block-p ()
  "Return non-nil when the current buffer is a Rex terminal."
  (and (featurep 'rexel)
       (rexel-block-p)))

(defun persp-overview-rexel--block-buffer (block-id)
  "Return the buffer of the Rex block BLOCK-ID, or nil while there is none."
  (and (featurep 'rexel)
       (rexel-block-buffer block-id)))

(defun persp-overview-rexel--attached-sessions ()
  "Return the IDs of the sessions that have a terminal buffer."
  (when (featurep 'rexel)
    (delete-dups (mapcar #'rexel-session-id (rexel-block-buffers)))))

(defun persp-overview-rexel--placeholders (persp-name)
  "Return a placeholder for each session of PERSP-NAME with nothing attached.

The session of a perspective is the one labelled with its name.

Example:

  (((:id . \"session:1\") (:name . \"work\")
    (:description . \"Running on the Rex server\")))"
  (let ((attached (persp-overview-rexel--attached-sessions)))
    (seq-keep
     (lambda (session)
       (when (and (equal (alist-get 'label session) persp-name)
                  (not (member (alist-get 'session_id session) attached)))
         (list (cons :id (alist-get 'session_id session))
               (cons :name (alist-get 'label session))
               (cons :description "Running on the Rex server"))))
     (persp-overview-rexel--sessions))))

(defun persp-overview-rexel--status (buffer)
  "Return a status string for the Rex terminal BUFFER.

Example:

  (persp-overview-rexel--status buffer)
  => \"Ready\""
  (let ((state (when (fboundp 'ghostel-status-buffer-state)
                 (ghostel-status-buffer-state buffer '(blocked error done working)))))
    (cond
     ((not (rexel-block-live-p buffer)) (propertize "Offline" 'face 'shadow))
     ((eq state 'blocked) (propertize "Waiting" 'face 'error))
     ((eq state 'error) (propertize "Failed" 'face 'error))
     ((eq state 'working) (propertize "Working" 'face 'warning))
     ((eq state 'done) (propertize "Done" 'face 'success))
     ((with-current-buffer buffer (ghostel-command-running-p))
      (propertize "Running" 'face 'warning))
     (t (propertize "Ready" 'face 'success)))))

(defun persp-overview-rexel--title (buffer)
  "Return the title a program set in BUFFER's terminal, or nil.

A shell that sets the title to the command it is running, and clears it
at the prompt, makes this the command line, such as \"mix phx.server\"."
  (with-current-buffer buffer
    (when (and (boundp 'ghostel-title) (stringp ghostel-title))
      (let ((title (string-trim ghostel-title)))
        (unless (string-empty-p title)
          title)))))

(defun persp-overview-rexel--parse-title (output)
  "Return the title in OUTPUT, the JSON of a block's `title' method, or nil.

Example:

  (persp-overview-rexel--parse-title \"{\\\"title\\\": \\\"mix phx.server\\\"}\")
  => \"mix phx.server\""
  (when-let* ((data (and output
                         (ignore-errors
                           (json-parse-string output :object-type 'alist
                                              :array-type 'list
                                              :null-object nil :false-object nil))))
              (title (alist-get 'title (or (alist-get 'result data) data)))
              ((stringp title))
              (title (string-trim title))
              ((not (string-empty-p title))))
    title))

(defun persp-overview-rexel--server-title (buffer)
  "Return the title the server holds for BUFFER's terminal, or nil.

The server keeps the title across a detach, though a reattached buffer
does not learn it until the program sets it again.  It is only worth
asking while a command runs, since a shell clears the title at its prompt.
The server is asked at most every three seconds."
  (when-let* ((id (persp-overview-rexel--block-id buffer))
              ((with-current-buffer buffer (ghostel-command-running-p))))
    (let ((cached (assoc id persp-overview-rexel--titles-cache)))
      (if (and cached (< (float-time (time-since (cadr cached))) 3))
          (cddr cached)
        (let ((title (persp-overview-rexel--parse-title
                      (persp-overview-rexel--call "block" "call" "-b" id "title"))))
          (setf (alist-get id persp-overview-rexel--titles-cache nil nil #'equal)
                (cons (current-time) title))
          title)))))

(defun persp-overview-rexel--description (buffer)
  "Return what describes BUFFER's terminal.

That is its label on the server, which survives a restart of Emacs, else
the title a program set, which a shell can make the command it is
running, else that title as the server holds it, else the program running
in it now, else the directory it is in.

Example:

  \"npm run dev\"
  \"mix phx.server\"
  \"vite.js\"
  \"~/lib/emacs.d/\""
  (or (persp-overview-rexel--label buffer)
      (buffer-local-value 'persp-overview-rexel--command buffer)
      (persp-overview-rexel--title buffer)
      (persp-overview-rexel--server-title buffer)
      (persp-overview-rexel--running-program buffer)
      (abbreviate-file-name (buffer-local-value 'default-directory buffer))))

(defun persp-overview-rexel--save-description (buffer description)
  "Keep DESCRIPTION, or nothing when it is nil, as the label of BUFFER's block.

The server holds labels, so the description is there after Emacs is."
  (when-let* ((id (persp-overview-rexel--block-id buffer)))
    (persp-overview-rexel--call "block" "rename" id
                                (or description persp-overview-rexel--default-label))
    (persp-overview-rexel--forget-sessions)))

(defun persp-overview-rexel--persp-buffers ()
  "Return the buffers of the current perspective."
  (persp-current-buffers))

(defun persp-overview-rexel--members ()
  "Return the Rex terminals of the current perspective, most recently used first."
  (let ((members (persp-overview-rexel--persp-buffers)))
    (seq-filter (lambda (buffer) (memq buffer members))
                (persp-overview-rexel--buffers))))

(defun persp-overview-rexel-active-buffer ()
  "Return the Rex terminal of the current perspective to go to first, or nil.

That is the most recently used one."
  (car (persp-overview-rexel--members)))

(defun persp-overview-rexel--active-p (buffer)
  "Return non-nil when BUFFER is the Rex terminal to go to first."
  (eq buffer (persp-overview-rexel-active-buffer)))

(defun persp-overview-rexel--set-active (buffer)
  "Make BUFFER the most recently used Rex terminal, without showing it.

Emacs can only move a buffer to the end of its buffer list, so the
perspective's other Rex terminals are moved there instead."
  (mapc #'bury-buffer (remq buffer (persp-overview-rexel--members))))

(defun persp-overview-rexel--persp-add (name buffer)
  "Add BUFFER to the perspective called NAME, and return non-nil if there is one."
  (when-let* ((persp (gethash name (perspectives-hash))))
    (unless (memq buffer (persp-buffers persp))
      (setf (persp-buffers persp) (cons buffer (persp-buffers persp))))
    t))

(defun persp-overview-rexel--join-perspective (buffer &optional tries)
  "Add the Rex terminal BUFFER to the perspective named like its session.

A perspective holds the buffers displayed in it, and rexel makes a buffer
for every terminal of an attached session though it shows only one, so
the rest would never appear in the overview.  The session's label is
only known once attaching has got that far, so look again a few times;
TRIES counts the looks so far."
  (when (buffer-live-p buffer)
    (let ((label (with-current-buffer buffer (rexel-session-label)))
          (tries (or tries 0)))
      (cond ((and label (persp-overview-rexel--persp-add label buffer))
             (persp-overview-refresh))
            ((< tries 25)
             (run-with-timer 0.2 nil #'persp-overview-rexel--join-perspective
                             buffer (1+ tries)))))))

(defun persp-overview-rexel--block-created ()
  "Make the new Rex terminal of the current buffer join its perspective."
  (run-with-timer 0 nil #'persp-overview-rexel--join-perspective (current-buffer)))

(with-eval-after-load 'rexel
  (add-hook 'rexel-block-mode-hook #'persp-overview-rexel--block-created))

(defun persp-overview-rexel--detach (buffer)
  "Detach from the Rex session of BUFFER, leaving its programs running."
  (with-current-buffer buffer
    (rexel-detach))
  (persp-overview-rexel--forget-sessions))

(defun persp-overview-rexel-session-label ()
  "Return the label of the Rex session of the current perspective.

As `rexel-default-session-function' it gives each perspective a session
of its own, named after the perspective.  Outside perspectives it
returns nil, which means rexel's default session."
  (and (bound-and-true-p persp-mode)
       (persp-current-name)))

(defun persp-overview-rexel--directory ()
  "Return the directory new Rex terminals start in, the project's root."
  (or (and (fboundp 'projectile-project-root)
           (ignore-errors (projectile-project-root)))
      default-directory))

(defun persp-overview-rexel--show (&optional arg)
  "Show the current perspective's Rex session, creating it when needed.

ARG is as for `rexel'; \\='(4) opens a new tab.  New shells start in the
project's root."
  (require 'rexel)
  (let ((default-directory (persp-overview-rexel--directory))
        (rexel-default-session-function #'persp-overview-rexel-session-label))
    (persp-overview-rexel--forget-sessions)
    (rexel arg)))

(defun persp-overview-rexel--open (_placeholder)
  "Attach to the session of a detached placeholder and show it."
  (persp-overview-rexel--show))

(defun persp-overview-rexel--kill-session (placeholder)
  "End the session of PLACEHOLDER and everything running in it."
  (persp-overview-rexel--call "session" "kill" (map-elt placeholder :id))
  (persp-overview-rexel--forget-sessions))

(defun persp-overview-rexel--read-command ()
  "Ask for a command to run in a new terminal, returning nil for a shell."
  (let ((command (string-trim
                  (read-shell-command "Run in new Rex terminal (empty for a shell): "))))
    (unless (string-empty-p command)
      command)))

(cl-defun persp-overview-rexel--run-arguments (&key label directory command session-exists)
  "Return the `rex' arguments that run COMMAND in a terminal of session LABEL.

The terminal starts in DIRECTORY and keeps a shell open once COMMAND
ends.  COMMAND is passed as an argument of the script, not spliced into
it.  A session that does not exist yet is created with the terminal.

Example:

  (persp-overview-rexel--run-arguments
   :label \"work\" :directory \"/src/\" :command \"make\" :session-exists t)
  => (\"run\" \"-s\" \"work\" ...)"
  (append (if session-exists
              (list "run" "-s" label "--label" command)
            (list "new" label))
          (list "-c" directory "--interactive" "--json" "--"
                "sh" "-c" persp-overview-rexel--run-script "sh" command)))

(defun persp-overview-rexel--created-block (output session-exists)
  "Return the ID of the terminal that `rex' created, found in OUTPUT.

SESSION-EXISTS says which command made it, since `rex run' and `rex new'
answer differently."
  (when-let* ((data (and output
                         (ignore-errors
                           (json-parse-string output :object-type 'alist
                                              :array-type 'list
                                              :null-object nil :false-object nil)))))
    (if session-exists
        (car (alist-get 'block_ids data))
      (car (alist-get 'block_ids
                      (car (alist-get 'initial_windows data)))))))

(defun persp-overview-rexel--adopt (block-id command &optional tries)
  "Show the buffer of block BLOCK-ID once it exists, remembering COMMAND.

Attaching is asynchronous, so look for the buffer again after a moment,
up to 50 times; TRIES counts the looks so far."
  (let ((buffer (persp-overview-rexel--block-buffer block-id))
        (tries (or tries 0)))
    (cond (buffer
           (with-current-buffer buffer
             (setq persp-overview-rexel--command command))
           (pop-to-buffer-same-window buffer)
           (persp-overview-refresh))
          ((< tries 50)
           (run-with-timer 0.2 nil #'persp-overview-rexel--adopt
                           block-id command (1+ tries)))
          (t
           (message "Rex terminal for %s did not appear" command)))))

(defun persp-overview-rexel--run (command)
  "Open a new Rex terminal in the current perspective's session running COMMAND."
  (let* ((label (or (persp-overview-rexel-session-label)
                    (user-error "Enable `persp-mode' first")))
         (exists (and (seq-find (lambda (session)
                                  (equal (alist-get 'label session) label))
                                (progn (persp-overview-rexel--forget-sessions)
                                       (persp-overview-rexel--sessions)))
                      t))
         (output (apply #'persp-overview-rexel--call
                        (persp-overview-rexel--run-arguments
                         :label label
                         :directory (expand-file-name
                                     (persp-overview-rexel--directory))
                         :command command
                         :session-exists exists)))
         (block-id (persp-overview-rexel--created-block output exists)))
    (unless block-id
      (user-error "Rex did not start %s" command))
    (persp-overview-rexel--show)
    (persp-overview-rexel--adopt block-id command)))

(defun persp-overview-rexel--create (command)
  "Open a new Rex terminal, running COMMAND in it unless that is nil."
  (if command
      (persp-overview-rexel--run command)
    (persp-overview-rexel--show '(4))))

;;;###autoload
(defun persp-overview-rexel-new (&optional command)
  "Open a new Rex terminal, running COMMAND in it when given.

With a prefix argument, ask for the command.  The overview shows it as
the terminal's description.

Example:

  (persp-overview-rexel-new \"npm run dev\")"
  (interactive (list (when current-prefix-arg
                       (persp-overview-rexel--read-command))))
  (persp-overview-rexel--create command))

;;;###autoload
(defun persp-overview-rexel-toggle (&optional new)
  "Show the active Rex terminal of the perspective, or hide the one you are in.

From another buffer, switch to the active terminal, creating the
perspective's Rex session when there is none.  From a Rex terminal, hide
its window.

With a prefix argument NEW, open a new terminal, asking for a command to
run in it.  An empty answer starts a plain shell.  From Lisp, a string
NEW is the command to run.

Example:

  \\[persp-overview-rexel-toggle]                      show, or hide
  \\[universal-argument] \\[persp-overview-rexel-toggle]  open another one"
  (interactive "P")
  (cond (new
         (persp-overview-rexel--create
          (if (stringp new)
              new
            (persp-overview-rexel--read-command))))
        ((persp-overview-rexel--in-block-p)
         (quit-restore-window (selected-window) 'bury))
        ((persp-overview-rexel-active-buffer)
         (switch-to-buffer (persp-overview-rexel-active-buffer)))
        (t
         (persp-overview-rexel--show))))

(persp-overview-register-source
 :source '((:name . "Rex")
           (:key . "x")
           (:buffers . persp-overview-rexel--buffers)
           (:status . persp-overview-rexel--status)
           (:description . persp-overview-rexel--description)
           (:active-p . persp-overview-rexel--active-p)
           (:set-active . persp-overview-rexel--set-active)
           (:detach . persp-overview-rexel--detach)
           (:save-description . persp-overview-rexel--save-description)
           (:placeholders . persp-overview-rexel--placeholders)
           (:open-placeholder . persp-overview-rexel--open)
           (:kill-placeholder . persp-overview-rexel--kill-session)
           (:create . persp-overview-rexel-new)))

(provide 'persp-overview-rexel)

;;; persp-overview-rexel.el ends here
