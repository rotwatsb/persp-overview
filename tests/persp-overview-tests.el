;;; persp-overview-tests.el --- Tests for persp-overview -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'map)
(require 'agent-shell)
(require 'persp-overview)
(require 'persp-overview-agent-shell)
(require 'persp-overview-rexel)
(require 'persp-overview-vterm)

;;; Code:

(defmacro persp-overview-tests--with-sources (sources &rest body)
  "Run BODY with SOURCES registered and no other sources."
  (declare (indent 1))
  `(let ((persp-overview--sources nil)
         (persp-overview-mode-map (copy-keymap persp-overview-mode-map)))
     (dolist (source ,sources)
       (persp-overview-register-source :source source))
     ,@body))

(defun persp-overview-tests--source (name buffers)
  "Return a source called NAME offering BUFFERS."
  `((:name . ,name)
    (:buffers . ,(lambda () buffers))
    (:status . ,(lambda (_buffer) "ok"))))

(ert-deftest persp-overview-register-source-replaces-same-name-test ()
  "Registering a source twice keeps one, in the latest form."
  (persp-overview-tests--with-sources nil
    (persp-overview-register-source
     :source '((:name . "A") (:buffers . ignore) (:description . first)))
    (persp-overview-register-source :source '((:name . "B") (:buffers . ignore)))
    (persp-overview-register-source
     :source '((:name . "A") (:buffers . ignore) (:description . second)))
    (should (equal (mapcar (lambda (source) (map-elt source :name))
                           persp-overview--sources)
                   '("B" "A")))
    (should (eq (map-elt (persp-overview--source-named "A") :description)
                'second))))

(ert-deftest persp-overview-register-source-requires-name-test ()
  "A source without :name is rejected."
  (persp-overview-tests--with-sources nil
    (should-error (persp-overview-register-source :source '((:buffers . ignore))))
    (should-error (persp-overview-register-source :source '((:name . "A"))))))

(defmacro persp-overview-tests--with-overview (members &rest body)
  "Run BODY in a rendered overview whose perspective holds MEMBERS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'persp-overview--persp-buffers)
              (lambda (_name) ,members)))
     (with-temp-buffer
       (persp-overview-mode)
       (revert-buffer nil t)
       ,@body)))

(defun persp-overview-tests--goto (text)
  "Move point to the first line containing TEXT."
  (goto-char (point-min))
  (search-forward text)
  (beginning-of-line))

(defun persp-overview-tests--line ()
  "Return the current line, without properties."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest persp-overview--groups-scopes-to-perspective-test ()
  "Only buffers in the perspective are listed, one group per source."
  (let ((in-a (generate-new-buffer "in-a"))
        (in-b (generate-new-buffer "in-b"))
        (elsewhere (generate-new-buffer "elsewhere")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list in-a elsewhere))
                  (persp-overview-tests--source "B" (list in-b))
                  (persp-overview-tests--source "Empty" (list elsewhere)))
          (cl-letf (((symbol-function 'persp-overview--persp-buffers)
                     (lambda (_name) (list in-a in-b))))
            (should (equal (mapcar (lambda (group)
                                     (cons (map-nested-elt group '(:source :name))
                                           (map-elt group :buffers)))
                                   (persp-overview--groups))
                           (list (list "A" in-a) (list "B" in-b))))))
      (mapc #'kill-buffer (list in-a in-b elsewhere)))))

(ert-deftest persp-overview--groups-skips-killed-buffers-test ()
  "A source returning a killed buffer does not break the listing."
  (let ((dead (generate-new-buffer "dead")))
    (kill-buffer dead)
    (persp-overview-tests--with-sources
        (list (persp-overview-tests--source "A" (list dead)))
      (cl-letf (((symbol-function 'persp-overview--persp-buffers)
                 (lambda (_name) (list dead))))
        (should-not (persp-overview--groups))))))

(ert-deftest persp-overview--groups-unknown-perspective-test ()
  "A perspective that no longer exists lists nothing."
  (let ((buffer (generate-new-buffer "orphan")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list buffer)))
          (cl-letf (((symbol-function 'persp-overview--persp-buffers) #'ignore))
            (should-not (persp-overview--groups))))
      (kill-buffer buffer))))

(ert-deftest persp-overview--render-sections-test ()
  "Each kind gets a heading with its count, followed by its rows."
  (let ((a1 (generate-new-buffer "a1"))
        (a2 (generate-new-buffer "a2"))
        (b1 (generate-new-buffer "b1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1 a2))
                  (persp-overview-tests--source "B" (list b1)))
          (persp-overview-tests--with-overview (list a1 a2 b1)
            (should (equal (split-string (buffer-substring-no-properties
                                          (point-min) (point-max))
                                         "\n" t "[ ]+$")
                           (list "A (2)"
                                 (format "  %-48s  ok" "a1")
                                 (format "  %-48s  ok" "a2")
                                 "B (1)"
                                 (format "  %-48s  ok" "b1"))))))
      (mapc #'kill-buffer (list a1 a2 b1)))))

(ert-deftest persp-overview--render-empty-test ()
  "With nothing to list, the overview says how to create something."
  (persp-overview-tests--with-sources nil
    (persp-overview-tests--with-overview nil
      (should (string-match-p "No buffers" (buffer-string))))))

(ert-deftest persp-overview-next-and-previous-buffer-stay-in-section-test ()
  "n and p move between rows and stop at the edges of a section."
  (let ((a1 (generate-new-buffer "a1"))
        (a2 (generate-new-buffer "a2"))
        (b1 (generate-new-buffer "b1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1 a2))
                  (persp-overview-tests--source "B" (list b1)))
          (persp-overview-tests--with-overview (list a1 a2 b1)
            (persp-overview-tests--goto "A (2)")
            (persp-overview-next-buffer)
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))
            (persp-overview-next-buffer)
            (should (string-prefix-p "  a2" (persp-overview-tests--line)))
            (should-error (persp-overview-next-buffer) :type 'user-error)
            (should (string-prefix-p "  a2" (persp-overview-tests--line)))
            (persp-overview-previous-buffer)
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))
            (should-error (persp-overview-previous-buffer) :type 'user-error)))
      (mapc #'kill-buffer (list a1 a2 b1)))))

(ert-deftest persp-overview-next-and-previous-section-test ()
  "M-n and M-p move between section headings, from anywhere in a section."
  (let ((a1 (generate-new-buffer "a1"))
        (b1 (generate-new-buffer "b1"))
        (c1 (generate-new-buffer "c1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1))
                  (persp-overview-tests--source "B" (list b1))
                  (persp-overview-tests--source "C" (list c1)))
          (persp-overview-tests--with-overview (list a1 b1 c1)
            (persp-overview-tests--goto "a1")
            (persp-overview-next-section)
            (should (equal (persp-overview-tests--line) "B (1)"))
            (persp-overview-next-section)
            (should (equal (persp-overview-tests--line) "C (1)"))
            (should-error (persp-overview-next-section) :type 'user-error)
            (persp-overview-tests--goto "c1")
            (persp-overview-previous-section)
            (should (equal (persp-overview-tests--line) "B (1)"))
            (persp-overview-previous-section)
            (should (equal (persp-overview-tests--line) "A (1)"))
            (should-error (persp-overview-previous-section) :type 'user-error)))
      (mapc #'kill-buffer (list a1 b1 c1)))))

(ert-deftest persp-overview-revert-keeps-point-and-collapsed-sections-test ()
  "Refreshing leaves point on the same buffer and sections collapsed."
  (let ((a1 (generate-new-buffer "a1"))
        (a2 (generate-new-buffer "a2"))
        (b1 (generate-new-buffer "b1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1 a2))
                  (persp-overview-tests--source "B" (list b1)))
          (persp-overview-tests--with-overview (list a1 a2 b1)
            (persp-overview-tests--goto "B (1)")
            (magit-section-hide (magit-current-section))
            (persp-overview-tests--goto "a2")
            (revert-buffer nil t)
            (should (string-prefix-p "  a2" (persp-overview-tests--line)))
            (persp-overview-tests--goto "B (1)")
            (should (oref (magit-current-section) hidden))))
      (mapc #'kill-buffer (list a1 a2 b1)))))

(ert-deftest persp-overview-visit-other-window-needs-a-buffer-test ()
  "Visiting from a heading is an error rather than visiting nothing."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1)))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "A (1)")
            (should-error (persp-overview-visit-other-window) :type 'user-error)))
      (kill-buffer a1))))

(ert-deftest persp-overview-register-source-binds-key-test ()
  "A source's :key jumps to its section."
  (persp-overview-tests--with-sources
      (list '((:name . "Term") (:buffers . ignore) (:key . "t")))
    (should (eq (keymap-lookup persp-overview-mode-map "t") 'persp-overview-jump))
    (persp-overview-register-source
     :source '((:name . "Term") (:buffers . ignore) (:key . "t")))))

(ert-deftest persp-overview-register-source-rejects-taken-key-test ()
  "A :key that is already bound is an error."
  (persp-overview-tests--with-sources nil
    (should-error (persp-overview-register-source
                   :source '((:name . "A") (:buffers . ignore) (:key . "n"))))
    (should-error (persp-overview-register-source
                   :source '((:name . "A") (:buffers . ignore) (:key . "o"))))
    (persp-overview-register-source
     :source '((:name . "B") (:buffers . ignore) (:key . "b")))
    (should-error (persp-overview-register-source
                   :source '((:name . "C") (:buffers . ignore) (:key . "b"))))))

(ert-deftest persp-overview-jump-test ()
  "Typing a source's key moves to the first buffer of its section."
  (let ((a1 (generate-new-buffer "a1"))
        (b1 (generate-new-buffer "b1"))
        (b2 (generate-new-buffer "b2")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1)) '((:key . "a")))
                  (append (persp-overview-tests--source "B" (list b1 b2)) '((:key . "b")))
                  (append (persp-overview-tests--source "C" nil) '((:key . "x"))))
          (persp-overview-tests--with-overview (list a1 b1 b2)
            (let ((last-command-event ?b))
              (persp-overview-jump))
            (should (string-prefix-p "  b1" (persp-overview-tests--line)))
            (let ((last-command-event ?a))
              (persp-overview-jump))
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))
            (let ((last-command-event ?x))
              (should-error (persp-overview-jump) :type 'user-error))
            (persp-overview-tests--goto "B (2)")
            (magit-section-hide (magit-current-section))
            (persp-overview-tests--goto "a1")
            (let ((last-command-event ?b))
              (persp-overview-jump))
            (should (equal (persp-overview-tests--line) "B (2)"))))
      (mapc #'kill-buffer (list a1 b1 b2)))))

(ert-deftest persp-overview-return-test ()
  "Returning goes to the origin buffer, or quits when it is gone."
  (let ((origin (generate-new-buffer "origin"))
        (visited nil)
        (quit nil))
    (cl-letf (((symbol-function 'switch-to-buffer)
               (lambda (buffer &rest _) (setq visited buffer)))
              ((symbol-function 'quit-window)
               (lambda (&rest _) (setq quit t))))
      (with-temp-buffer
        (setq persp-overview--origin origin)
        (persp-overview-return)
        (should (eq visited origin))
        (should-not quit)
        (kill-buffer origin)
        (persp-overview-return)
        (should quit)))))

(ert-deftest persp-overview-remembers-origin-test ()
  "The overview remembers where it was opened from, even when reopened."
  (let ((origin (generate-new-buffer "origin"))
        (persp-mode t))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-current-name) (lambda () "test"))
                  ((symbol-function 'persp-overview--persp-buffers) #'ignore))
          (persp-overview-tests--with-sources nil
            (with-current-buffer origin
              (persp-overview))
            (let ((overview (get-buffer "*persp-overview: test*")))
              (should (eq (buffer-local-value 'persp-overview--origin overview)
                          origin))
              (with-current-buffer overview
                (persp-overview))
              (should (eq (buffer-local-value 'persp-overview--origin overview)
                          origin)))))
      (mapc #'kill-buffer (list origin "*persp-overview: test*")))))

(ert-deftest persp-overview-rename-test ()
  "Renaming from a row renames the buffer and redraws the row."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1)))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "  renamed  ")))
              (persp-overview-rename))
            (should (equal (buffer-name a1) "renamed"))
            (should (string-prefix-p "  renamed" (persp-overview-tests--line)))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " ")))
              (should-error (persp-overview-rename) :type 'user-error))
            (should (equal (buffer-name a1) "renamed"))))
      (kill-buffer a1))))

(ert-deftest persp-overview-rename-uses-source-rename-test ()
  "A source's :rename replaces `rename-buffer'."
  (let ((a1 (generate-new-buffer "a1"))
        (renamed nil))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1))
                          `((:rename . ,(lambda (buffer name)
                                          (setq renamed (cons buffer name)))))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "new")))
              (persp-overview-rename))
            (should (equal renamed (cons a1 "new")))
            (should (equal (buffer-name a1) "a1"))))
      (kill-buffer a1))))

(ert-deftest persp-overview-edit-description-test ()
  "An edited description wins until it is cleared or matches the source's."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1))
                          `((:description . ,(lambda (_) "from source")))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (should (string-suffix-p "from source" (persp-overview-tests--line)))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "mine")))
              (persp-overview-edit-description))
            (should (string-suffix-p "mine" (persp-overview-tests--line)))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
              (persp-overview-edit-description))
            (should (string-suffix-p "from source" (persp-overview-tests--line)))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "mine")))
              (persp-overview-edit-description))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "from source")))
              (persp-overview-edit-description))
            (should-not (buffer-local-value 'persp-overview--description a1))))
      (kill-buffer a1))))

(ert-deftest persp-overview-agent-shell--rename-test ()
  "Renaming a shell goes through shell-maker and renames its viewport."
  (let ((shell (generate-new-buffer "Claude Agent @ one"))
        (viewport (generate-new-buffer "Claude Agent @ one [viewport]"))
        (set-name nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-viewport--buffer)
                   (lambda (&rest _) viewport))
                  ((symbol-function 'shell-maker-set-buffer-name)
                   (lambda (buffer name)
                     (setq set-name name)
                     (with-current-buffer buffer
                       (rename-buffer name t)))))
          (persp-overview-agent-shell--rename shell "refactor")
          (should (equal set-name "refactor"))
          (should (equal (buffer-name shell) "refactor"))
          (should (equal (buffer-name viewport) "refactor [viewport]")))
      (mapc #'kill-buffer (list shell viewport)))))

(ert-deftest persp-overview-agent-shell--rename-without-viewport-test ()
  "A shell that never opened a viewport renames cleanly."
  (let ((shell (generate-new-buffer "Claude Agent @ one")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-viewport--buffer) #'ignore)
                  ((symbol-function 'shell-maker-set-buffer-name)
                   (lambda (buffer name)
                     (with-current-buffer buffer
                       (rename-buffer name t)))))
          (persp-overview-agent-shell--rename shell "refactor")
          (should (equal (buffer-name shell) "refactor")))
      (kill-buffer shell))))

(ert-deftest persp-overview--row-marks-active-buffer-test ()
  "Only the active buffer's row carries the marker, and rows stay aligned."
  (let ((a1 (generate-new-buffer "a1"))
        (a2 (generate-new-buffer "a2")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1 a2))
                          `((:active-p . ,(lambda (buffer) (eq buffer a2))))))
          (persp-overview-tests--with-overview (list a1 a2)
            (persp-overview-tests--goto "a1")
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))
            (persp-overview-tests--goto "a2")
            (should (string-prefix-p "▶ a2" (persp-overview-tests--line)))))
      (mapc #'kill-buffer (list a1 a2)))))

(ert-deftest persp-overview-set-active-test ()
  "Setting active calls the source with the buffer and redraws the marker."
  (let ((a1 (generate-new-buffer "a1"))
        (a2 (generate-new-buffer "a2"))
        (active nil))
    (setq active a1)
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1 a2))
                          `((:active-p . ,(lambda (buffer) (eq buffer active)))
                            (:set-active . ,(lambda (buffer) (setq active buffer))))))
          (persp-overview-tests--with-overview (list a1 a2)
            (persp-overview-tests--goto "a2")
            (persp-overview-set-active)
            (should (eq active a2))
            (should (string-prefix-p "▶ a2" (persp-overview-tests--line)))
            (persp-overview-tests--goto "a1")
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))))
      (mapc #'kill-buffer (list a1 a2)))))

(ert-deftest persp-overview-set-active-without-source-support-test ()
  "A kind with no notion of an active buffer says so, and a heading has none."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1)))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (should-error (persp-overview-set-active) :type 'user-error)
            (persp-overview-tests--goto "A (1)")
            (should-error (persp-overview-set-active) :type 'user-error)))
      (kill-buffer a1))))

(ert-deftest persp-overview-agent-shell--active-p-test ()
  "The first shell of the project is active."
  (let ((s1 (generate-new-buffer "s1"))
        (s2 (generate-new-buffer "s2")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-project-buffers)
                   (lambda (&optional _cwd) (list s1 s2))))
          (should (persp-overview-agent-shell--active-p s1))
          (should-not (persp-overview-agent-shell--active-p s2)))
      (mapc #'kill-buffer (list s1 s2)))))

(ert-deftest persp-overview-agent-shell--set-active-test ()
  "Setting a shell active moves its peers and their viewports behind it."
  (let ((s1 (generate-new-buffer "s1"))
        (s2 (generate-new-buffer "s2"))
        (s3 (generate-new-buffer "s3"))
        (v1 (generate-new-buffer "s1 [viewport]"))
        (other (generate-new-buffer "other")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-project-buffers)
                   (lambda (&optional _cwd) (list s1 s2 s3)))
                  ((symbol-function 'agent-shell-viewport--buffer)
                   (lambda (&rest args)
                     (when (eq (plist-get args :shell-buffer) s1) v1))))
          (persp-overview-agent-shell--set-active s2)
          (let ((order (buffer-list)))
            (dolist (peer (list s1 s3 v1))
              (should (< (seq-position order s2) (seq-position order peer))))
            (should (< (seq-position order other) (seq-position order s1)))
            (should (< (seq-position order other) (seq-position order v1)))))
      (mapc #'kill-buffer (list s1 s2 s3 v1 other)))))

(defmacro persp-overview-tests--with-vterms (members &rest body)
  "Run BODY with t1, t2 and t3 as vterm buffers, MEMBERS being in the perspective."
  (declare (indent 1))
  `(let ((t1 (generate-new-buffer "t1"))
         (t2 (generate-new-buffer "t2"))
         (t3 (generate-new-buffer "t3")))
     (unwind-protect
         (progn
           (dolist (buffer (list t1 t2 t3))
             (with-current-buffer buffer
               (setq major-mode 'vterm-mode)))
           (cl-letf (((symbol-function 'persp-overview-vterm--persp-buffers)
                      (lambda () ,members)))
             ,@body))
       (mapc #'kill-buffer (list t1 t2 t3)))))

(ert-deftest persp-overview-vterm-active-buffer-test ()
  "The most recently used vterm of the perspective is active, ignoring others."
  (persp-overview-tests--with-vterms (list t2 t3)
    (should (eq (persp-overview-vterm-active-buffer) t2))
    (should (persp-overview-vterm--active-p t2))
    (should-not (persp-overview-vterm--active-p t1))
    (should-not (persp-overview-vterm--active-p t3))))

(ert-deftest persp-overview-vterm-active-buffer-without-vterms-test ()
  "With no vterm in the perspective, nothing is active."
  (persp-overview-tests--with-vterms nil
    (should-not (persp-overview-vterm-active-buffer))))

(ert-deftest persp-overview-vterm--set-active-test ()
  "Setting a vterm active moves the perspective's other vterms behind it."
  (persp-overview-tests--with-vterms (list t1 t2 t3)
    (should (eq (persp-overview-vterm-active-buffer) t1))
    (persp-overview-vterm--set-active t3)
    (should (eq (persp-overview-vterm-active-buffer) t3))
    (should (persp-overview-vterm--active-p t3))
    (persp-overview-vterm--set-active t2)
    (should (eq (persp-overview-vterm-active-buffer) t2))))

(ert-deftest persp-overview-vterm--set-active-leaves-other-perspectives-test ()
  "Vterms outside the perspective are not moved."
  (persp-overview-tests--with-vterms (list t1 t2)
    (persp-overview-vterm--set-active t2)
    (let ((order (buffer-list)))
      (should (< (seq-position order t3) (seq-position order t1))))))

(defmacro persp-overview-tests--with-cycling (members &rest body)
  "Run BODY with the perspective holding MEMBERS and `switch-to-buffer' recorded.
BODY can read the buffer switched to from `switched'."
  (declare (indent 1))
  `(let ((switched nil))
     (cl-letf (((symbol-function 'persp-current-name) (lambda () "test"))
               ((symbol-function 'persp-overview--persp-buffers)
                (lambda (_name) ,members))
               ((symbol-function 'switch-to-buffer)
                (lambda (buffer &rest _) (setq switched buffer))))
       ,@body)))

(ert-deftest persp-overview-cycle-test ()
  "Cycling steps through the kind's buffers in name order and wraps."
  (let ((b (generate-new-buffer "b"))
        (a (generate-new-buffer "a"))
        (c (generate-new-buffer "c"))
        (other (generate-new-buffer "other")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "K" (list b a c))
                  (persp-overview-tests--source "Other" (list other)))
          (persp-overview-tests--with-cycling (list a b c other)
            (with-current-buffer a
              (persp-overview-cycle-next)
              (should (eq switched b))
              (persp-overview-cycle-prev)
              (should (eq switched c)))
            (with-current-buffer c
              (persp-overview-cycle-next)
              (should (eq switched a)))
            (with-current-buffer other
              (persp-overview-cycle-next)
              (should (eq switched other)))))
      (mapc #'kill-buffer (list a b c other)))))

(ert-deftest persp-overview-cycle-stays-in-perspective-test ()
  "Buffers of the kind outside the perspective are skipped."
  (let ((a (generate-new-buffer "a"))
        (b (generate-new-buffer "b"))
        (c (generate-new-buffer "c")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "K" (list a b c)))
          (persp-overview-tests--with-cycling (list a c)
            (with-current-buffer a
              (persp-overview-cycle-next)
              (should (eq switched c)))))
      (mapc #'kill-buffer (list a b c)))))

(ert-deftest persp-overview-cycle-uses-source-peers-test ()
  "A source's :peers decides what cycling steps through."
  (let ((a (generate-new-buffer "a"))
        (b (generate-new-buffer "b"))
        (c (generate-new-buffer "c")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "K" (list a b c))
                          `((:peers . ,(lambda (_buffer) (list a c))))))
          (persp-overview-tests--with-cycling nil
            (with-current-buffer a
              (persp-overview-cycle-next)
              (should (eq switched c)))))
      (mapc #'kill-buffer (list a b c)))))

(ert-deftest persp-overview-cycle-single-and-unknown-test ()
  "A lone buffer stays put, and a buffer of no kind is an error."
  (let ((a (generate-new-buffer "a"))
        (plain (generate-new-buffer "plain")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "K" (list a)))
          (persp-overview-tests--with-cycling (list a)
            (with-current-buffer a
              (persp-overview-cycle-next)
              (should (eq switched a)))
            (with-current-buffer plain
              (should-error (persp-overview-cycle-next) :type 'user-error))))
      (mapc #'kill-buffer (list a plain)))))

(ert-deftest persp-overview-cycle-outside-perspective-test ()
  "A buffer not in the perspective enters the cycle at either end."
  (let ((a (generate-new-buffer "a"))
        (b (generate-new-buffer "b"))
        (z (generate-new-buffer "z")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "K" (list a b z)))
          (persp-overview-tests--with-cycling (list a b)
            (with-current-buffer z
              (persp-overview-cycle-next)
              (should (eq switched a))
              (persp-overview-cycle-prev)
              (should (eq switched b)))))
      (mapc #'kill-buffer (list a b z)))))

(ert-deftest persp-overview-agent-shell--peers-test ()
  "Cycling steps through the shells of the project."
  (let ((s1 (generate-new-buffer "s1"))
        (s2 (generate-new-buffer "s2")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-project-buffers)
                   (lambda (&optional _cwd) (list s1 s2))))
          (should (equal (persp-overview-agent-shell--peers s1) (list s1 s2))))
      (mapc #'kill-buffer (list s1 s2)))))

;; Plays the part of every command the toggle can reach, recording what it did.
(defmacro persp-overview-tests--with-toggle-stubs (&rest body)
  "Run BODY with `visited', `created', `hidden', `sent' and `asked' recorded.
`created-buffer' is the buffer the stubbed `vterm' returned."
  (declare (indent 0))
  `(let ((visited nil)
         (created 0)
         (created-buffer nil)
         (hidden nil)
         (sent nil)
         (asked 0)
         (answer ""))
     (cl-letf (((symbol-function 'switch-to-buffer)
                (lambda (buffer &rest _) (setq visited buffer)))
               ((symbol-function 'vterm)
                (lambda (&optional _arg)
                  (cl-incf created)
                  (setq created-buffer (generate-new-buffer "new-vterm"))))
               ((symbol-function 'vterm-send-string)
                (lambda (string &rest _) (push string sent)))
               ((symbol-function 'vterm-send-return)
                (lambda () (push 'return sent)))
               ((symbol-function 'read-shell-command)
                (lambda (&rest _) (cl-incf asked) answer))
               ((symbol-function 'quit-restore-window)
                (lambda (&optional window how) (setq hidden (list window how)))))
       (unwind-protect
           (progn ,@body)
         (when (buffer-live-p created-buffer)
           (kill-buffer created-buffer))))))

(ert-deftest persp-overview-vterm-toggle-test ()
  "From another buffer, toggling goes to the active vterm."
  (persp-overview-tests--with-toggle-stubs
    (persp-overview-tests--with-vterms (list t2 t3)
      (with-temp-buffer
        (persp-overview-vterm-toggle)
        (should (eq visited t2))
        (should (= created 0))
        (should (= asked 0))
        (should-not hidden)))))

(ert-deftest persp-overview-vterm-toggle-creates-when-none-test ()
  "With no vterm in the perspective, toggling creates a plain one."
  (persp-overview-tests--with-toggle-stubs
    (persp-overview-tests--with-vterms nil
      (with-temp-buffer
        (persp-overview-vterm-toggle)
        (should (= created 1))
        (should (= asked 0))
        (should-not sent)
        (should-not visited)
        (should-not hidden)))))

(ert-deftest persp-overview-vterm-toggle-hides-from-a-vterm-test ()
  "From a vterm, toggling hides its window, as agent-shell does."
  (persp-overview-tests--with-toggle-stubs
    (persp-overview-tests--with-vterms (list t2 t3)
      (with-current-buffer t3
        (persp-overview-vterm-toggle)
        (should (equal hidden (list (selected-window) 'bury)))
        (should (= created 0))
        (should-not visited)))))

(ert-deftest persp-overview-vterm-toggle-with-prefix-asks-for-a-command-test ()
  "A prefix argument starts a new vterm running the command asked for."
  (persp-overview-tests--with-toggle-stubs
    (persp-overview-tests--with-vterms (list t2 t3)
      (setq answer "  npm run dev  ")
      (with-temp-buffer
        (persp-overview-vterm-toggle '(4)))
      (should (= created 1))
      (should (= asked 1))
      (should (equal (reverse sent) '("npm run dev" return)))
      (should (equal (buffer-local-value 'persp-overview-vterm--command created-buffer)
                     "npm run dev"))
      (should-not visited)
      (should-not hidden)
      (with-current-buffer t2
        (persp-overview-vterm-toggle '(4)))
      (should (= created 2))
      (should-not hidden))))

(ert-deftest persp-overview-vterm-toggle-with-prefix-and-no-command-test ()
  "An empty answer starts a plain shell."
  (persp-overview-tests--with-toggle-stubs
    (persp-overview-tests--with-vterms (list t2)
      (setq answer "   ")
      (with-temp-buffer
        (persp-overview-vterm-toggle '(4)))
      (should (= created 1))
      (should-not sent)
      (should-not (buffer-local-value 'persp-overview-vterm--command created-buffer)))))

(ert-deftest persp-overview-vterm-toggle-with-string-runs-it-test ()
  "From Lisp, a string argument is the command, without asking."
  (persp-overview-tests--with-toggle-stubs
    (persp-overview-tests--with-vterms (list t2)
      (with-temp-buffer
        (persp-overview-vterm-toggle "make watch"))
      (should (= asked 0))
      (should (equal (reverse sent) '("make watch" return))))))

(ert-deftest persp-overview-vterm-new-test ()
  "Only a prefix argument asks for a command."
  (persp-overview-tests--with-toggle-stubs
    (setq answer "tail -f log")
    (let ((current-prefix-arg nil))
      (call-interactively #'persp-overview-vterm-new))
    (should (= asked 0))
    (should-not sent)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'persp-overview-vterm-new))
    (should (= asked 1))
    (should (equal (reverse sent) '("tail -f log" return)))
    (should (= created 2))
    (should (equal (persp-overview-vterm-new "ls") created-buffer))
    (should (equal (buffer-local-value 'persp-overview-vterm--command created-buffer)
                   "ls"))))

(ert-deftest persp-overview-vterm--description-test ()
  "The description is the command the vterm runs, else its directory."
  (with-temp-buffer
    (setq default-directory "/tmp/")
    (should (equal (persp-overview-vterm--description (current-buffer)) "/tmp/"))
    (setq persp-overview-vterm--command "npm run dev")
    (should (equal (persp-overview-vterm--description (current-buffer))
                   "npm run dev"))))

(ert-deftest persp-overview-vterm-registers-new-as-create-test ()
  "The overview's create key uses the command-aware constructor."
  (should (eq (map-elt (seq-find (lambda (source)
                                   (equal (map-elt source :name) "Terminal"))
                                 persp-overview--sources)
                       :create)
              'persp-overview-vterm-new)))

(ert-deftest persp-overview-vterm-toggle-is-prefix-aware-test ()
  "The command takes a raw prefix argument."
  (should (equal (interactive-form 'persp-overview-vterm-toggle) '(interactive "P"))))

(ert-deftest persp-overview-kill-asks-first-test ()
  "Killing asks naming the kind, buffer and status, and declining keeps it."
  (let ((a1 (generate-new-buffer "a1"))
        (question nil)
        (answer nil))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list `((:name . "A")
                    (:buffers . ,(lambda () (list a1)))
                    (:status . ,(lambda (_) (propertize "Working" 'face 'warning)))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (prompt) (setq question prompt) answer)))
              (setq answer nil)
              (persp-overview-kill)
              (should (equal question "Kill A a1 (Working)? "))
              (should (buffer-live-p a1))
              (should-not (text-properties-at 0 question))
              (setq answer t)
              (persp-overview-kill)
              (should-not (buffer-live-p a1))
              (should-not (string-match-p "a1" (buffer-string))))))
      (when (buffer-live-p a1) (kill-buffer a1)))))

(ert-deftest persp-overview-kill-prompt-without-status-test ()
  "A kind with no status asks without empty parentheses."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (should (equal (persp-overview--kill-prompt '((:name . "A")) a1)
                       "Kill A a1? "))
      (kill-buffer a1))))

(ert-deftest persp-overview-kill-asks-once-for-a-live-process-test ()
  "A buffer with a running process is not asked about a second time."
  (let* ((a1 (generate-new-buffer "a1"))
         (process (make-process :name "persp-overview-test" :buffer a1
                                :command '("sleep" "30"))))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1)))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (&rest _) (error "Asked about the running process"))))
              (persp-overview-kill)
              (should-not (buffer-live-p a1))
              (let ((deadline (+ (float-time) 3)))
                (while (and (process-live-p process) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (should-not (process-live-p process)))))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p a1) (kill-buffer a1)))))

(ert-deftest persp-overview-kill-reports-a-refused-kill-test ()
  "When something else vetoes the kill, the buffer stays and we say so."
  (let ((a1 (generate-new-buffer "a1"))
        (messages nil))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1)))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (with-current-buffer a1
              (add-hook 'kill-buffer-query-functions #'ignore nil t))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                      ((symbol-function 'message)
                       (lambda (format &rest args)
                         (push (apply #'format-message format args) messages))))
              (persp-overview-kill)
              (should (buffer-live-p a1))
              (should (member "a1 was not killed" messages)))))
      (when (buffer-live-p a1)
        (with-current-buffer a1 (kill-local-variable 'kill-buffer-query-functions))
        (kill-buffer a1)))))

;;; Placeholders and detaching

(defun persp-overview-tests--placeholder-source (&rest extra)
  "Return a source with a buffer and a placeholder, plus EXTRA fields."
  (append '((:name . "K")
            (:buffers . ignore)
            (:placeholders . (lambda (_name)
                               (list '((:id . "p1") (:name . "work")
                                       (:description . "On the server"))))))
          extra))

(ert-deftest persp-overview--placeholders-render-test ()
  "A kind with only placeholders still gets a section, counting them apart."
  (persp-overview-tests--with-sources (list (persp-overview-tests--placeholder-source))
    (persp-overview-tests--with-overview nil
      (should (equal (split-string (buffer-substring-no-properties (point-min) (point-max))
                                   "\n" t "[ ]+$")
                     (list "K (0, 1 detached)"
                           (concat "  " (format "%-48s  %-10s  " "work" "Detached")
                                   "On the server")))))))

(ert-deftest persp-overview--placeholders-get-the-perspective-name-test ()
  "The source is asked for the perspective the overview shows."
  (let ((asked nil))
    (persp-overview-tests--with-sources
        (list `((:name . "K") (:buffers . ignore)
                (:placeholders . ,(lambda (name) (setq asked name) nil))))
      (cl-letf (((symbol-function 'persp-overview--persp-buffers) (lambda (_) nil)))
        (with-temp-buffer
          (persp-overview-mode)
          (setq persp-overview--persp-name "work")
          (revert-buffer nil t)
          (should (equal asked "work")))))))

(ert-deftest persp-overview-visit-opens-a-placeholder-test ()
  "RET on a placeholder calls the source with it."
  (let ((opened nil))
    (persp-overview-tests--with-sources
        (list (persp-overview-tests--placeholder-source
               `(:open-placeholder . ,(lambda (item) (setq opened item)))))
      (persp-overview-tests--with-overview nil
        (persp-overview-tests--goto "work")
        (persp-overview-visit)
        (should (equal (map-elt opened :id) "p1"))))))

(ert-deftest persp-overview-visit-a-placeholder-that-cannot-open-test ()
  "A placeholder without an opener says so."
  (persp-overview-tests--with-sources (list (persp-overview-tests--placeholder-source))
    (persp-overview-tests--with-overview nil
      (persp-overview-tests--goto "work")
      (should-error (persp-overview-visit) :type 'user-error))))

(ert-deftest persp-overview-kill-a-placeholder-test ()
  "Killing a placeholder asks, then calls the source; declining does nothing."
  (let ((killed nil) (question nil) (answer nil))
    (persp-overview-tests--with-sources
        (list (persp-overview-tests--placeholder-source
               `(:kill-placeholder . ,(lambda (item) (push (map-elt item :id) killed)))))
      (persp-overview-tests--with-overview nil
        (persp-overview-tests--goto "work")
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (setq question prompt) answer)))
          (setq answer nil)
          (persp-overview-kill)
          (should-not killed)
          (should (equal question "Kill K work (Detached)? "))
          (setq answer t)
          (persp-overview-kill)
          (should (equal killed '("p1"))))))))

(ert-deftest persp-overview-kill-a-placeholder-that-cannot-be-killed-test ()
  "A placeholder without a killer is an error, before asking anything."
  (persp-overview-tests--with-sources (list (persp-overview-tests--placeholder-source))
    (persp-overview-tests--with-overview nil
      (persp-overview-tests--goto "work")
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (_) (error "Should not ask"))))
        (should-error (persp-overview-kill) :type 'user-error)))))

(ert-deftest persp-overview-buffer-commands-refuse-placeholders-test ()
  "Commands that need a buffer say what a placeholder is instead."
  (persp-overview-tests--with-sources (list (persp-overview-tests--placeholder-source))
    (persp-overview-tests--with-overview nil
      (persp-overview-tests--goto "work")
      (dolist (command '(persp-overview-rename persp-overview-edit-description
                         persp-overview-set-active persp-overview-detach
                         persp-overview-visit-other-window))
        (let ((err (should-error (funcall command) :type 'user-error)))
          (should (string-match-p "Nothing is attached" (cadr err))))))))

(ert-deftest persp-overview-detach-test ()
  "Detaching calls the source with the buffer and leaves the buffer to it."
  (let ((a1 (generate-new-buffer "a1"))
        (detached nil))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1))
                          `((:detach . ,(lambda (buffer) (push buffer detached))))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (persp-overview-detach)
            (should (equal detached (list a1)))
            (should (buffer-live-p a1))))
      (kill-buffer a1))))

(ert-deftest persp-overview-detach-without-source-support-test ()
  "A kind that cannot be detached says so."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list a1)))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (should-error (persp-overview-detach) :type 'user-error)))
      (kill-buffer a1))))

(ert-deftest persp-overview-placeholders-take-part-in-movement-test ()
  "n and p move between buffers and placeholders of a section."
  (let ((a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list `((:name . "K")
                    (:buffers . ,(lambda () (list a1)))
                    (:placeholders . ,(lambda (_) (list '((:id . "p1") (:name . "work")))))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "K (1, 1 detached)")
            (persp-overview-next-buffer)
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))
            (persp-overview-next-buffer)
            (should (string-prefix-p "  work" (persp-overview-tests--line)))
            (should-error (persp-overview-next-buffer) :type 'user-error)
            (persp-overview-previous-buffer)
            (should (string-prefix-p "  a1" (persp-overview-tests--line)))))
      (kill-buffer a1))))

(ert-deftest persp-overview-keys-for-rename-and-detach-test ()
  "Rename is on R and detach on d, leaving letters for a source's jump key."
  (should (eq (keymap-lookup persp-overview-mode-map "R") 'persp-overview-rename))
  (should (eq (keymap-lookup persp-overview-mode-map "d") 'persp-overview-detach))
  (persp-overview-tests--with-sources
      (list '((:name . "X") (:buffers . ignore) (:key . "x")))
    (should (eq (keymap-lookup persp-overview-mode-map "x") 'persp-overview-jump)))
  (persp-overview-tests--with-sources nil
    (should-error (persp-overview-register-source
                   :source '((:name . "X") (:buffers . ignore) (:key . "d"))))))

;;; Rex source

(ert-deftest persp-overview-rexel--parse-sessions-test ()
  "Sessions come out of `rex ls --json'."
  (should (equal (persp-overview-rexel--parse-sessions
                  "{\"sessions\": [{\"session_id\": \"session:1\", \"label\": \"work\"}]}")
                 '(((session_id . "session:1") (label . "work")))))
  (should-not (persp-overview-rexel--parse-sessions "{\"sessions\": []}"))
  (should-not (persp-overview-rexel--parse-sessions "not json"))
  (should-not (persp-overview-rexel--parse-sessions nil)))

(ert-deftest persp-overview-rexel--placeholders-test ()
  "Only the perspective's own session, with nothing attached, is a placeholder."
  (cl-letf (((symbol-function 'persp-overview-rexel--sessions)
             (lambda () '(((session_id . "s1") (label . "work"))
                          ((session_id . "s2") (label . "other"))
                          ((session_id . "s3") (label . "work")))))
            ((symbol-function 'persp-overview-rexel--attached-sessions)
             (lambda () '("s3"))))
    (should (equal (mapcar (lambda (p) (map-elt p :id))
                           (persp-overview-rexel--placeholders "work"))
                   '("s1")))
    (should-not (persp-overview-rexel--placeholders "nothing"))))

(ert-deftest persp-overview-rexel--sessions-are-cached-briefly-test ()
  "The server is asked once for a burst of redraws, and again once forgotten."
  (let ((asked 0)
        (persp-overview-rexel--sessions-cache nil))
    (cl-letf (((symbol-function 'persp-overview-rexel--list-sessions)
               (lambda () (cl-incf asked) '(((label . "work"))))))
      (persp-overview-rexel--sessions)
      (persp-overview-rexel--sessions)
      (should (= asked 1))
      (persp-overview-rexel--forget-sessions)
      (persp-overview-rexel--sessions)
      (should (= asked 2))
      (setq persp-overview-rexel--sessions-cache
            (cons (time-subtract (current-time) 5) '(old)))
      (should (equal (persp-overview-rexel--sessions) '(((label . "work")))))
      (should (= asked 3)))))

(ert-deftest persp-overview-rexel--call-without-rex-test ()
  "Without a `rex' command nothing is run and nothing is found."
  (cl-letf (((symbol-function 'persp-overview-rexel--program) #'ignore))
    (should-not (persp-overview-rexel--call "ls"))
    (should-not (persp-overview-rexel--list-sessions))))

(ert-deftest persp-overview-rexel--call-arguments-test ()
  "The server is never started by asking, and a slow one is given up on."
  (let ((seen nil))
    (cl-letf (((symbol-function 'persp-overview-rexel--program) (lambda () "rex"))
              ((symbol-function 'call-process)
               (lambda (program _in _out _display &rest args)
                 (setq seen (cons program args))
                 0)))
      (persp-overview-rexel--call "ls" "--json"))
    (should (equal seen '("rex" "--autostart=false" "--timeout" "3s" "ls" "--json")))))

(ert-deftest persp-overview-rexel--status-test ()
  "A terminal's status comes from its program, else from its shell."
  (let ((live t) (state nil) (running nil))
    (cl-letf (((symbol-function 'rexel-block-live-p) (lambda (&optional _) live))
              ((symbol-function 'ghostel-status-buffer-state)
               (lambda (&rest _) state))
              ((symbol-function 'ghostel-command-running-p) (lambda () running)))
      (with-temp-buffer
        (let ((status (lambda ()
                        (substring-no-properties
                         (persp-overview-rexel--status (current-buffer))))))
          (should (equal (funcall status) "Ready"))
          (setq running t)
          (should (equal (funcall status) "Running"))
          (setq state 'working)
          (should (equal (funcall status) "Working"))
          (setq state 'blocked)
          (should (equal (funcall status) "Waiting"))
          (setq state 'error)
          (should (equal (funcall status) "Failed"))
          (setq state 'done)
          (should (equal (funcall status) "Done"))
          (setq live nil)
          (should (equal (funcall status) "Offline")))))))

(ert-deftest persp-overview-rexel--description-test ()
  "The description is the command the terminal runs, else its directory."
  (with-temp-buffer
    (setq default-directory "/tmp/")
    (should (equal (persp-overview-rexel--description (current-buffer)) "/tmp/"))
    (setq persp-overview-rexel--command "npm run dev")
    (should (equal (persp-overview-rexel--description (current-buffer))
                   "npm run dev"))))

(ert-deftest persp-overview-rexel--parse-labels-test ()
  "Labels come out of `rex block ls --json', as a list or under `blocks'."
  (should (equal (persp-overview-rexel--parse-labels
                  "[{\"block_id\": \"block:1\", \"label\": \"make watch\"}, {\"block_id\": \"block:2\", \"label\": \"shell\"}]")
                 '(("block:1" . "make watch") ("block:2" . "shell"))))
  (should (equal (persp-overview-rexel--parse-labels
                  "{\"blocks\": [{\"block_id\": \"block:3\", \"label\": \"x\"}]}")
                 '(("block:3" . "x"))))
  (should-not (persp-overview-rexel--parse-labels "[]"))
  (should-not (persp-overview-rexel--parse-labels "nope"))
  (should-not (persp-overview-rexel--parse-labels nil)))

(ert-deftest persp-overview-rexel--session-labels-are-cached-test ()
  "A session's labels come from one question, repeated only after a moment."
  (let ((asked nil)
        (persp-overview-rexel--labels-cache nil))
    (cl-letf (((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest args)
                 (push args asked)
                 "{\"blocks\": [{\"block_id\": \"block:1\", \"label\": \"a\"}]}")))
      (should (equal (persp-overview-rexel--session-labels "session:1") '(("block:1" . "a"))))
      (persp-overview-rexel--session-labels "session:1")
      (should (equal asked '(("block" "ls" "-s" "session:1" "--json"))))
      (persp-overview-rexel--session-labels "session:2")
      (should (= (length asked) 2))
      (persp-overview-rexel--forget-sessions)
      (persp-overview-rexel--session-labels "session:1")
      (should (= (length asked) 3))
      (setq persp-overview-rexel--labels-cache
            (list (cons "session:1" (cons (time-subtract (current-time) 5) '(old)))))
      (persp-overview-rexel--session-labels "session:1")
      (should (= (length asked) 4)))))

(ert-deftest persp-overview-rexel--label-test ()
  "A terminal's label is its description, unless nobody named it."
  (cl-letf (((symbol-function 'persp-overview-rexel--session-labels)
             (lambda (session)
               (and (equal session "session:1")
                    '(("block:1" . "make watch") ("block:2" . "shell")
                      ("block:3" . "") ("block:4" . "my notes")))))
            ((symbol-function 'persp-overview-rexel--session-id) (lambda (_) "session:1"))
            ((symbol-function 'persp-overview-rexel--block-id)
             (lambda (buffer) (buffer-local-value 'persp-overview-tests--block buffer))))
    (with-temp-buffer
      (setq-local persp-overview-tests--block "block:1")
      (should (equal (persp-overview-rexel--label (current-buffer)) "make watch"))
      (setq persp-overview-tests--block "block:2")
      (should-not (persp-overview-rexel--label (current-buffer)))
      (setq persp-overview-tests--block "block:3")
      (should-not (persp-overview-rexel--label (current-buffer)))
      (setq persp-overview-tests--block "block:9")
      (should-not (persp-overview-rexel--label (current-buffer)))
      (setq persp-overview-tests--block "block:4")
      (should (equal (persp-overview-rexel--label (current-buffer)) "my notes"))
      (setq persp-overview-tests--block nil)
      (should-not (persp-overview-rexel--label (current-buffer))))
    (cl-letf (((symbol-function 'persp-overview-rexel--session-id) #'ignore))
      (with-temp-buffer
        (setq-local persp-overview-tests--block "block:1")
        (should-not (persp-overview-rexel--label (current-buffer)))))))

(ert-deftest persp-overview-rexel--parse-program-test ()
  "A program is named by its script or name, and a shell at its prompt is none."
  (let ((answer (lambda (name &optional script)
                  (format "{\"foreground\": {\"name\": %S%s}, \"ancestors\": []}"
                          name (if script (format ", \"script\": %S" script) "")))))
    (should-not (persp-overview-rexel--parse-program (funcall answer "zsh")))
    (should-not (persp-overview-rexel--parse-program (funcall answer "login")))
    (should (equal (persp-overview-rexel--parse-program (funcall answer "node")) "node"))
    (should (equal (persp-overview-rexel--parse-program
                    (funcall answer "node" "/app/node_modules/.bin/vite.js"))
                   "vite.js"))
    (should (equal (persp-overview-rexel--parse-program
                    (format "{\"result\": %s}" (funcall answer "cargo")))
                   "cargo"))
    (should-not (persp-overview-rexel--parse-program "{\"foreground\": null}"))
    (should-not (persp-overview-rexel--parse-program "garbage"))
    (should-not (persp-overview-rexel--parse-program nil))))

(ert-deftest persp-overview-rexel--running-program-is-cached-test ()
  "Each terminal is asked about once in a moment."
  (let ((asked nil)
        (persp-overview-rexel--programs-cache nil))
    (cl-letf (((symbol-function 'persp-overview-rexel--block-id)
               (lambda (_buffer) "block:1"))
              ((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest args)
                 (push args asked)
                 "{\"foreground\": {\"name\": \"node\"}}")))
      (with-temp-buffer
        (should (equal (persp-overview-rexel--running-program (current-buffer)) "node"))
        (persp-overview-rexel--running-program (current-buffer))
        (should (equal asked '(("block" "call" "-b" "block:1" "process"))))
        (setq persp-overview-rexel--programs-cache
              (list (cons "block:1" (cons (time-subtract (current-time) 9) "old"))))
        (should (equal (persp-overview-rexel--running-program (current-buffer)) "node"))
        (should (= (length asked) 2))))))

(ert-deftest persp-overview-rexel--parse-title-test ()
  "The title comes out of the `title' method's answer, and blank ones are none."
  (should (equal (persp-overview-rexel--parse-title "{\"title\": \"mix phx.server\"}")
                 "mix phx.server"))
  (should (equal (persp-overview-rexel--parse-title "{\"result\": {\"title\": \" make \"}}") "make"))
  (should-not (persp-overview-rexel--parse-title "{\"title\": \"\"}"))
  (should-not (persp-overview-rexel--parse-title "{\"title\": \"   \"}"))
  (should-not (persp-overview-rexel--parse-title "{\"title\": null}"))
  (should-not (persp-overview-rexel--parse-title "{}"))
  (should-not (persp-overview-rexel--parse-title "garbage"))
  (should-not (persp-overview-rexel--parse-title nil)))

(ert-deftest persp-overview-rexel--server-title-test ()
  "The server is asked about a running terminal only, and once in a moment."
  (let ((asked nil) (running t)
        (persp-overview-rexel--titles-cache nil))
    (cl-letf (((symbol-function 'persp-overview-rexel--block-id) (lambda (_) "block:1"))
              ((symbol-function 'ghostel-command-running-p) (lambda () running))
              ((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest args) (push args asked) "{\"title\": \"mix phx.server\"}")))
      (with-temp-buffer
        (should (equal (persp-overview-rexel--server-title (current-buffer)) "mix phx.server"))
        (persp-overview-rexel--server-title (current-buffer))
        (should (equal asked '(("block" "call" "-b" "block:1" "title"))))
        (persp-overview-rexel--forget-sessions)
        (persp-overview-rexel--server-title (current-buffer))
        (should (= (length asked) 2))
        (setq running nil)
        (persp-overview-rexel--forget-sessions)
        (should-not (persp-overview-rexel--server-title (current-buffer)))
        (should (= (length asked) 2))))))

(ert-deftest persp-overview-rexel--description-uses-the-server-title-test ()
  "After a reattach the server's title describes the running command."
  (cl-letf (((symbol-function 'persp-overview-rexel--label) #'ignore)
            ((symbol-function 'persp-overview-rexel--server-title) (lambda (_) "mix phx.server"))
            ((symbol-function 'persp-overview-rexel--running-program)
             (lambda (_) (error "Should not ask"))))
    (with-temp-buffer
      (should (equal (persp-overview-rexel--description (current-buffer)) "mix phx.server")))))

(ert-deftest persp-overview-rexel--description-order-test ()
  "A label wins, then a command remembered, then the title, the program, the directory."
  (let ((label nil) (program nil))
    (cl-letf (((symbol-function 'persp-overview-rexel--label) (lambda (_) label))
              ((symbol-function 'persp-overview-rexel--server-title) #'ignore)
              ((symbol-function 'persp-overview-rexel--running-program) (lambda (_) program)))
      (with-temp-buffer
        (setq default-directory "/tmp/")
        (should (equal (persp-overview-rexel--description (current-buffer)) "/tmp/"))
        (setq program "beam.smp")
        (should (equal (persp-overview-rexel--description (current-buffer)) "beam.smp"))
        (setq-local ghostel-title "mix phx.server")
        (should (equal (persp-overview-rexel--description (current-buffer)) "mix phx.server"))
        (setq persp-overview-rexel--command "npm run dev")
        (should (equal (persp-overview-rexel--description (current-buffer)) "npm run dev"))
        (setq label "my notes")
        (should (equal (persp-overview-rexel--description (current-buffer)) "my notes"))))))

(ert-deftest persp-overview-rexel--title-test ()
  "A title counts when a program set one, and an empty or missing one does not."
  (with-temp-buffer
    (should-not (persp-overview-rexel--title (current-buffer)))
    (setq-local ghostel-title "")
    (should-not (persp-overview-rexel--title (current-buffer)))
    (setq-local ghostel-title "  \t ")
    (should-not (persp-overview-rexel--title (current-buffer)))
    (setq-local ghostel-title nil)
    (should-not (persp-overview-rexel--title (current-buffer)))
    (setq-local ghostel-title "  mix phx.server ")
    (should (equal (persp-overview-rexel--title (current-buffer)) "mix phx.server"))))

(ert-deftest persp-overview-rexel--title-skips-the-server-query-test ()
  "With a title there is no need to ask the server what is running."
  (cl-letf (((symbol-function 'persp-overview-rexel--label) #'ignore)
            ((symbol-function 'persp-overview-rexel--server-title)
             (lambda (_) (error "Should not ask")))
            ((symbol-function 'persp-overview-rexel--running-program)
             (lambda (_) (error "Should not ask"))))
    (with-temp-buffer
      (setq-local ghostel-title "mix test")
      (should (equal (persp-overview-rexel--description (current-buffer)) "mix test")))))

(ert-deftest persp-overview-rexel--save-description-test ()
  "An edited description becomes the block's label, and clearing it resets it."
  (let ((calls nil)
        (persp-overview-rexel--labels-cache (cons (current-time) '(old))))
    (cl-letf (((symbol-function 'persp-overview-rexel--block-id) (lambda (_) "block:1"))
              ((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest args) (push args calls) "")))
      (with-temp-buffer
        (persp-overview-rexel--save-description (current-buffer) "my notes")
        (should (equal (car calls) '("block" "rename" "block:1" "my notes")))
        (should-not persp-overview-rexel--labels-cache)
        (persp-overview-rexel--save-description (current-buffer) nil)
        (should (equal (car calls) '("block" "rename" "block:1" "shell")))))
    (cl-letf (((symbol-function 'persp-overview-rexel--block-id) #'ignore)
              ((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest _) (error "Should not call"))))
      (with-temp-buffer
        (persp-overview-rexel--save-description (current-buffer) "x")))))

(ert-deftest persp-overview-edit-description-tells-the-source-test ()
  "A source that keeps descriptions is told what the user set, or nil."
  (let ((a1 (generate-new-buffer "a1"))
        (saved nil))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (append (persp-overview-tests--source "A" (list a1))
                          `((:description . ,(lambda (_) "own"))
                            (:save-description
                             . ,(lambda (buffer description)
                                  (push (cons buffer description) saved))))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "mine")))
              (persp-overview-edit-description))
            (should (equal (car saved) (cons a1 "mine")))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
              (persp-overview-edit-description))
            (should (equal (car saved) (cons a1 nil)))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "own")))
              (persp-overview-edit-description))
            (should (equal (car saved) (cons a1 nil)))
            (should (= (length saved) 3))))
      (kill-buffer a1))))

(defmacro persp-overview-tests--with-rex-terminals (members &rest body)
  "Run BODY with r1, r2 and r3 as Rex terminals, MEMBERS being in the perspective."
  (declare (indent 1))
  `(let ((r1 (generate-new-buffer "r1"))
         (r2 (generate-new-buffer "r2"))
         (r3 (generate-new-buffer "r3")))
     (unwind-protect
         (cl-letf (((symbol-function 'persp-overview-rexel--buffers)
                    (lambda () (seq-filter #'buffer-live-p
                                           (seq-sort-by (lambda (b) (seq-position (buffer-list) b))
                                                        #'< (list r1 r2 r3)))))
                   ((symbol-function 'persp-overview-rexel--persp-buffers)
                    (lambda () ,members)))
           ,@body)
       (mapc #'kill-buffer (list r1 r2 r3)))))

(ert-deftest persp-overview-rexel-active-buffer-test ()
  "The most recently used Rex terminal of the perspective is active."
  (persp-overview-tests--with-rex-terminals (list r2 r3)
    (should (eq (persp-overview-rexel-active-buffer) r2))
    (should (persp-overview-rexel--active-p r2))
    (should-not (persp-overview-rexel--active-p r1))
    (should-not (persp-overview-rexel--active-p r3)))
  (persp-overview-tests--with-rex-terminals nil
    (should-not (persp-overview-rexel-active-buffer))))

(ert-deftest persp-overview-rexel--set-active-test ()
  "Setting a terminal active moves the perspective's others behind it."
  (persp-overview-tests--with-rex-terminals (list r1 r2 r3)
    (should (eq (persp-overview-rexel-active-buffer) r1))
    (persp-overview-rexel--set-active r3)
    (should (eq (persp-overview-rexel-active-buffer) r3))))

(ert-deftest persp-overview-rexel--detach-test ()
  "Detaching runs rexel's detach in the terminal and refreshes the sessions."
  (let ((in nil)
        (persp-overview-rexel--sessions-cache (cons (current-time) '(old))))
    (cl-letf (((symbol-function 'rexel-detach)
               (lambda () (setq in (buffer-name)))))
      (with-temp-buffer
        (rename-buffer "r-detach" t)
        (persp-overview-rexel--detach (current-buffer))
        (should (string-prefix-p "r-detach" in))
        (should-not persp-overview-rexel--sessions-cache)))))

(ert-deftest persp-overview-rexel-session-label-test ()
  "A perspective's session is labelled with its name."
  (let ((persp-mode t))
    (cl-letf (((symbol-function 'persp-current-name) (lambda () "work")))
      (should (equal (persp-overview-rexel-session-label) "work"))))
  (let ((persp-mode nil))
    (should-not (persp-overview-rexel-session-label))))

(ert-deftest persp-overview-rexel--run-arguments-test ()
  "A command goes to the script as an argument, never spliced into it."
  (let ((script persp-overview-rexel--run-script))
    (should (equal (persp-overview-rexel--run-arguments
                    :label "work" :directory "/src/" :command "make; echo $HOME"
                    :session-exists t)
                   (list "run" "-s" "work" "--label" "make; echo $HOME"
                         "-c" "/src/" "--interactive" "--json" "--"
                         "sh" "-c" script "sh" "make; echo $HOME")))
    (should (equal (persp-overview-rexel--run-arguments
                    :label "work" :directory "/src/" :command "make"
                    :session-exists nil)
                   (list "new" "work"
                         "-c" "/src/" "--interactive" "--json" "--"
                         "sh" "-c" script "sh" "make")))))

(ert-deftest persp-overview-rexel--created-block-test ()
  "The new terminal's block is found in either command's answer."
  (should (equal (persp-overview-rexel--created-block
                  "{\"block_ids\": [\"block:1\"], \"window_id\": \"w\"}" t)
                 "block:1"))
  (should (equal (persp-overview-rexel--created-block
                  "{\"session_id\": \"s\", \"initial_windows\": [{\"block_ids\": [\"block:2\"]}]}" nil)
                 "block:2"))
  (should-not (persp-overview-rexel--created-block "garbage" t))
  (should-not (persp-overview-rexel--created-block nil nil)))

(ert-deftest persp-overview-rexel--run-test ()
  "Running a command creates the session or a terminal in it, then adopts it."
  (let ((calls nil) (adopted nil) (shown 0) (exists nil))
    (cl-letf (((symbol-function 'persp-overview-rexel-session-label) (lambda () "work"))
              ((symbol-function 'persp-overview-rexel--directory) (lambda () "/src/"))
              ((symbol-function 'persp-overview-rexel--sessions)
               (lambda () (and exists '(((label . "work"))))))
              ((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest args)
                 (push args calls)
                 (if exists
                     "{\"block_ids\": [\"block:9\"]}"
                   "{\"initial_windows\": [{\"block_ids\": [\"block:9\"]}]}")))
              ((symbol-function 'persp-overview-rexel--show) (lambda (&rest _) (cl-incf shown)))
              ((symbol-function 'persp-overview-rexel--adopt)
               (lambda (id command &rest _) (setq adopted (list id command)))))
      (persp-overview-rexel--run "make")
      (should (equal (car (car calls)) "new"))
      (should (equal adopted '("block:9" "make")))
      (should (= shown 1))
      (setq exists t calls nil)
      (persp-overview-rexel--run "make")
      (should (equal (seq-take (car calls) 3) '("run" "-s" "work"))))))

(ert-deftest persp-overview-rexel--adopt-test ()
  "The terminal is shown once its buffer exists, remembering its command."
  (let ((buffer (generate-new-buffer "rex-new"))
        (shown nil) (refreshed 0) (timers 0))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-overview-rexel--block-buffer)
                   (lambda (_id) buffer))
                  ((symbol-function 'pop-to-buffer-same-window)
                   (lambda (b &rest _) (setq shown b)))
                  ((symbol-function 'persp-overview-refresh) (lambda () (cl-incf refreshed))))
          (persp-overview-rexel--adopt "block:1" "make")
          (should (eq shown buffer))
          (should (= refreshed 1))
          (should (equal (buffer-local-value 'persp-overview-rexel--command buffer) "make")))
      (kill-buffer buffer))
    (cl-letf (((symbol-function 'persp-overview-rexel--block-buffer) #'ignore)
              ((symbol-function 'run-with-timer) (lambda (&rest _) (cl-incf timers)))
              ((symbol-function 'message) #'ignore))
      (persp-overview-rexel--adopt "block:1" "make")
      (should (= timers 1))
      (persp-overview-rexel--adopt "block:1" "make" 50)
      (should (= timers 1)))))

(defmacro persp-overview-tests--with-rex-toggle-stubs (&rest body)
  "Run BODY with the toggle's commands recorded in `visited', `shown', `hidden'."
  (declare (indent 0))
  `(let ((visited nil) (shown nil) (hidden nil) (created nil) (asked 0) (answer "")
         (in-block nil) (active nil))
     (cl-letf (((symbol-function 'persp-overview-rexel--in-block-p) (lambda () in-block))
               ((symbol-function 'persp-overview-rexel-active-buffer) (lambda () active))
               ((symbol-function 'persp-overview-rexel--show)
                (lambda (&optional arg) (push (or arg 'plain) shown)))
               ((symbol-function 'persp-overview-rexel--run)
                (lambda (command) (push command created)))
               ((symbol-function 'read-shell-command)
                (lambda (&rest _) (cl-incf asked) answer))
               ((symbol-function 'switch-to-buffer)
                (lambda (buffer &rest _) (setq visited buffer)))
               ((symbol-function 'quit-restore-window)
                (lambda (&optional window how) (setq hidden (list window how)))))
       ,@body)))

(ert-deftest persp-overview-rexel-toggle-test ()
  "Toggling shows the active terminal, hides the one you are in, or creates."
  (persp-overview-tests--with-rex-toggle-stubs
    (setq active 'terminal)
    (persp-overview-rexel-toggle)
    (should (eq visited 'terminal))
    (should-not shown)
    (setq in-block t)
    (persp-overview-rexel-toggle)
    (should (equal hidden (list (selected-window) 'bury)))
    (setq in-block nil active nil)
    (persp-overview-rexel-toggle)
    (should (equal shown '(plain)))
    (should (= asked 0))))

(ert-deftest persp-overview-rexel-toggle-with-prefix-test ()
  "A prefix argument opens a terminal, running the command asked for."
  (persp-overview-tests--with-rex-toggle-stubs
    (setq in-block t active 'terminal answer "  npm run dev  ")
    (persp-overview-rexel-toggle '(4))
    (should (equal created '("npm run dev")))
    (should (= asked 1))
    (should-not hidden)
    (should-not visited)
    (setq answer "  " created nil)
    (persp-overview-rexel-toggle '(4))
    (should (equal shown '((4))))
    (should-not created)
    (persp-overview-rexel-toggle "make watch")
    (should (equal created '("make watch")))
    (should (= asked 2))))

(ert-deftest persp-overview-rexel-new-test ()
  "Only a prefix argument asks for a command."
  (persp-overview-tests--with-rex-toggle-stubs
    (setq answer "tail -f log")
    (let ((current-prefix-arg nil))
      (call-interactively #'persp-overview-rexel-new))
    (should (equal shown '((4))))
    (should (= asked 0))
    (let ((current-prefix-arg '(4)))
      (call-interactively #'persp-overview-rexel-new))
    (should (equal created '("tail -f log")))
    (should (= asked 1))))

(ert-deftest persp-overview-rexel--persp-add-test ()
  "A buffer is added once to the named perspective, and only to an existing one."
  (let ((buffer (generate-new-buffer "rex-join"))
        (persp (make-persp-internal :name "work" :buffers nil)))
    (unwind-protect
        (cl-letf (((symbol-function 'perspectives-hash)
                   (lambda () (let ((table (make-hash-table :test 'equal)))
                                (puthash "work" persp table)
                                table))))
          (should (persp-overview-rexel--persp-add "work" buffer))
          (should (equal (persp-buffers persp) (list buffer)))
          (should (persp-overview-rexel--persp-add "work" buffer))
          (should (equal (persp-buffers persp) (list buffer)))
          (should-not (persp-overview-rexel--persp-add "elsewhere" buffer)))
      (kill-buffer buffer))))

(ert-deftest persp-overview-rexel--join-perspective-test ()
  "A terminal joins the perspective named like its session and the overview redraws."
  (let ((buffer (generate-new-buffer "rex-join"))
        (added nil) (refreshed 0))
    (unwind-protect
        (cl-letf (((symbol-function 'rexel-session-label) (lambda (&optional _) "work"))
                  ((symbol-function 'persp-overview-rexel--persp-add)
                   (lambda (name buffer) (push (list name buffer) added) t))
                  ((symbol-function 'persp-overview-refresh) (lambda () (cl-incf refreshed))))
          (persp-overview-rexel--join-perspective buffer)
          (should (equal added (list (list "work" buffer))))
          (should (= refreshed 1)))
      (kill-buffer buffer))))

(ert-deftest persp-overview-rexel--join-perspective-waits-for-the-label-test ()
  "While the session's label is unknown, look again later, a limited number of times."
  (let ((buffer (generate-new-buffer "rex-join"))
        (timers nil))
    (unwind-protect
        (cl-letf (((symbol-function 'rexel-session-label) (lambda (&optional _) nil))
                  ((symbol-function 'persp-overview-rexel--persp-add) #'ignore)
                  ((symbol-function 'run-with-timer)
                   (lambda (_secs _repeat function &rest args) (push (cons function args) timers))))
          (persp-overview-rexel--join-perspective buffer)
          (should (= (length timers) 1))
          (should (equal (cdr (car timers)) (list buffer 1)))
          (persp-overview-rexel--join-perspective buffer 25)
          (should (= (length timers) 1)))
      (kill-buffer buffer))))

(ert-deftest persp-overview-rexel--kill-session-test ()
  "Killing a placeholder asks `rex' to end its session and forgets the cache."
  (let ((seen nil)
        (persp-overview-rexel--sessions-cache (cons (current-time) '(old))))
    (cl-letf (((symbol-function 'persp-overview-rexel--call)
               (lambda (&rest args) (setq seen args) "")))
      (persp-overview-rexel--kill-session '((:id . "session:1") (:name . "work")))
      (should (equal seen '("session" "kill" "session:1")))
      (should-not persp-overview-rexel--sessions-cache))))

(ert-deftest persp-overview-rexel-registers-its-kind-test ()
  "The Rex kind has the jump key and the hooks the overview needs."
  (let ((source (seq-find (lambda (s) (equal (map-elt s :name) "Rex"))
                          persp-overview--sources)))
    (should source)
    (should (equal (map-elt source :key) "x"))
    (should (eq (keymap-lookup persp-overview-mode-map "x") 'persp-overview-jump))
    (should-not (eq (keymap-lookup persp-overview-mode-map "r") 'persp-overview-jump))
    (dolist (key '(:buffers :status :description :active-p :set-active :detach
                   :placeholders :open-placeholder :kill-placeholder :create))
      (should (map-elt source key)))))

(ert-deftest persp-overview-create-uses-only-creating-source-test ()
  "With one creating source, `persp-overview-create' does not prompt."
  (let ((created nil))
    (persp-overview-tests--with-sources
        (list '((:name . "Read only") (:buffers . ignore))
              `((:name . "Maker")
                (:buffers . ignore)
                (:create . ,(lambda () (interactive) (setq created t)))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Should not prompt"))))
        (persp-overview-create))
      (should created))))

(ert-deftest persp-overview-create-uses-source-at-point-test ()
  "On a section, `persp-overview-create' makes a buffer of that kind."
  (let ((created nil)
        (a1 (generate-new-buffer "a1")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list `((:name . "A")
                    (:buffers . ,(lambda () (list a1)))
                    (:create . ,(lambda () (interactive) (push "A" created))))
                  `((:name . "B")
                    (:buffers . ignore)
                    (:create . ,(lambda () (interactive) (push "B" created)))))
          (persp-overview-tests--with-overview (list a1)
            (persp-overview-tests--goto "a1")
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) (error "Should not prompt"))))
              (persp-overview-create))
            (should (equal created '("A")))))
      (kill-buffer a1))))

(ert-deftest persp-overview-create-without-creating-source-test ()
  "With no creating source, `persp-overview-create' says so."
  (persp-overview-tests--with-sources (list '((:name . "Read only") (:buffers . ignore)))
    (should-error (persp-overview-create) :type 'user-error)))

(ert-deftest persp-overview-vterm--status-test ()
  "A vterm buffer without a live process is exited."
  (with-temp-buffer
    (should (equal (substring-no-properties (persp-overview-vterm--status (current-buffer)))
                   "Exited"))))

(ert-deftest persp-overview-vterm--buffers-test ()
  "Only buffers in `vterm-mode' are vterm buffers."
  (let ((plain (generate-new-buffer "plain"))
        (term (generate-new-buffer "term")))
    (unwind-protect
        (progn
          (with-current-buffer term
            (setq major-mode 'vterm-mode))
          (should (memq term (persp-overview-vterm--buffers)))
          (should-not (memq plain (persp-overview-vterm--buffers))))
      (mapc #'kill-buffer (list plain term)))))

(ert-deftest persp-overview-agent-shell--status-exited-test ()
  "A shell without a live process is exited, without asking agent-shell."
  (with-temp-buffer
    (should (equal (substring-no-properties
                    (persp-overview-agent-shell--status (current-buffer)))
                   "Exited"))))

(ert-deftest persp-overview-agent-shell--description-test ()
  "The description is the session title, else the directory."
  (with-temp-buffer
    (setq-local agent-shell--state '((:session . ((:title . "Fix login\nmore")))))
    (should (equal (persp-overview-agent-shell--description (current-buffer))
                   "Fix login")))
  (with-temp-buffer
    (setq-local agent-shell--state '((:session . ((:title . nil)))))
    (setq default-directory "/tmp/")
    (should (equal (persp-overview-agent-shell--description (current-buffer))
                   "/tmp/"))))

(ert-deftest persp-overview-agent-shell--parse-sessions-test ()
  "Sessions come out of either shape of `opencode session list' answer."
  (should (equal (persp-overview-agent-shell--parse-sessions
                  "[{\"id\": \"ses_1\", \"title\": \"Fix login\"}]")
                 '(((id . "ses_1") (title . "Fix login")))))
  (should (equal (persp-overview-agent-shell--parse-sessions
                  "{\"sessions\": [{\"id\": \"ses_2\"}]}")
                 '(((id . "ses_2")))))
  (should-not (persp-overview-agent-shell--parse-sessions "[]"))
  (should-not (persp-overview-agent-shell--parse-sessions "not json"))
  (should-not (persp-overview-agent-shell--parse-sessions nil)))

(ert-deftest persp-overview-agent-shell--age-test ()
  "Ages read as people say them."
  (let* ((now (current-time))
         (ms-ago (lambda (seconds) (* 1000 (- (float-time now) seconds)))))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago 5) now) "just now"))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago (* 5 60)) now) "5 min ago"))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago 3600) now) "1 hour ago"))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago (* 3 3600)) now) "3 hours ago"))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago (* 30 3600)) now) "yesterday"))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago (* 3 86400)) now) "3 days ago"))
    (should (string-match-p "^[A-Z][a-z][a-z] [0-9][0-9], [0-9]\\{4\\}$"
                            (persp-overview-agent-shell--age (funcall ms-ago (* 40 86400)) now)))
    (should (equal (persp-overview-agent-shell--age (funcall ms-ago -60) now) "just now"))))

(defun persp-overview-tests--recent-sessions (&rest ids)
  "Return sessions like OpenCode lists them, one per ID, newest first."
  (let ((now (* 1000 (float-time))))
    (seq-map-indexed (lambda (id index)
                       `((id . ,id) (title . ,(format "Title of %s" id))
                         (updated . ,(- now (* index 3600 1000)))
                         (directory . "/src/app")))
                     ids)))

(ert-deftest persp-overview-agent-shell--placeholders-test ()
  "Recent sessions without a shell are listed, newest first, and capped."
  (cl-letf (((symbol-function 'persp-overview-agent-shell--sessions)
             (lambda () (persp-overview-tests--recent-sessions
                         "a" "b" "c" "d" "e" "f" "g")))
            ((symbol-function 'persp-overview-agent-shell--open-session-ids)
             (lambda () '("b"))))
    (let ((placeholders (persp-overview-agent-shell--placeholders "any")))
      (should (equal (mapcar (lambda (p) (map-elt p :id)) placeholders)
                     '("a" "c" "d" "e" "f")))
      (should (equal (map-elt (car placeholders) :name) "Title of a"))
      (should (equal (map-elt (car placeholders) :directory) "/src/app"))
      (should (equal (map-elt (car placeholders) :description) "just now"))
      (should (equal (map-elt (cadr placeholders) :description) "2 hours ago")))))

(ert-deftest persp-overview-agent-shell--placeholders-untitled-test ()
  "A session without a title is shown as untitled."
  (cl-letf (((symbol-function 'persp-overview-agent-shell--sessions)
             (lambda () '(((id . "a") (title . "  ") (updated . 0))
                          ((id . "b") (updated . 0)))))
            ((symbol-function 'persp-overview-agent-shell--open-session-ids) #'ignore))
    (should (equal (mapcar (lambda (p) (map-elt p :name))
                           (persp-overview-agent-shell--placeholders "any"))
                   '("Untitled" "Untitled")))))

(ert-deftest persp-overview-agent-shell--placeholders-none-test ()
  "With no sessions, or OpenCode missing, there is nothing to list."
  (cl-letf (((symbol-function 'persp-overview-agent-shell--sessions) #'ignore)
            ((symbol-function 'persp-overview-agent-shell--open-session-ids) #'ignore))
    (should-not (persp-overview-agent-shell--placeholders "any"))))

(ert-deftest persp-overview-agent-shell--sessions-are-cached-per-directory-test ()
  "OpenCode is asked once per burst of redraws, again for another directory."
  (let ((asked 0)
        (persp-overview-agent-shell--recent-cache nil))
    (cl-letf (((symbol-function 'persp-overview-agent-shell--list-sessions)
               (lambda () (cl-incf asked) '(((id . "a"))))))
      (let ((default-directory "/tmp/one/"))
        (persp-overview-agent-shell--sessions)
        (persp-overview-agent-shell--sessions)
        (should (= asked 1)))
      (let ((default-directory "/tmp/two/"))
        (persp-overview-agent-shell--sessions)
        (should (= asked 2)))
      (persp-overview-agent-shell--forget-sessions)
      (let ((default-directory "/tmp/two/"))
        (persp-overview-agent-shell--sessions)
        (should (= asked 3)))
      (setq persp-overview-agent-shell--recent-cache
            (list "/tmp/two/" (time-subtract (current-time) 5) '(old)))
      (let ((default-directory "/tmp/two/"))
        (should (equal (persp-overview-agent-shell--sessions) '(((id . "a")))))
        (should (= asked 4))))))

(ert-deftest persp-overview-agent-shell--list-sessions-without-opencode-test ()
  "Without the `opencode' command nothing is listed."
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (should-not (persp-overview-agent-shell--list-sessions))))

(ert-deftest persp-overview-agent-shell--list-sessions-arguments-test ()
  "Asking for sessions fetches more than are shown, since some have shells."
  (let ((seen nil))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "opencode"))
              ((symbol-function 'call-process)
               (lambda (program _in _out _display &rest args)
                 (setq seen (cons program args))
                 0)))
      (persp-overview-agent-shell--list-sessions))
    (should (equal seen '("opencode" "session" "list" "--format" "json"
                          "--max-count" "15")))))

(ert-deftest persp-overview-agent-shell--resume-test ()
  "Resuming starts an OpenCode shell on the session, in its directory."
  (let ((started nil)
        (persp-overview-agent-shell--recent-cache (list "d" (current-time) '(old))))
    (cl-letf (((symbol-function 'require) (lambda (feature &rest _) feature))
              ((symbol-function 'agent-shell-opencode-make-agent-config)
               (lambda () 'opencode-config))
              ((symbol-function 'agent-shell-start)
               (lambda (&rest args)
                 (setq started (list default-directory
                                     (plist-get args :config)
                                     (plist-get args :session-id))))))
      (persp-overview-agent-shell--resume
       '((:id . "ses_1") (:name . "Fix login") (:directory . "/src/app/"))))
    (should (equal started '("/src/app/" opencode-config "ses_1")))
    (should-not persp-overview-agent-shell--recent-cache)))

(ert-deftest persp-overview-agent-shell-registers-recent-sessions-test ()
  "The Agent kind lists recent sessions, calls them Recent, and cannot kill them."
  (let ((source (seq-find (lambda (s) (equal (map-elt s :name) "Agent"))
                          persp-overview--sources)))
    (should (map-elt source :placeholders))
    (should (equal (map-elt source :placeholder-status) "Recent"))
    (should (map-elt source :open-placeholder))
    (should-not (map-elt source :kill-placeholder))))

(ert-deftest persp-overview--placeholder-status-is-the-sources-test ()
  "A source's placeholder word shows in the row and the heading."
  (persp-overview-tests--with-sources
      (list '((:name . "K") (:buffers . ignore) (:placeholder-status . "Recent")
              (:placeholders . (lambda (_) (list '((:id . "p") (:name . "old chat")
                                                   (:description . "2 days ago")))))))
    (persp-overview-tests--with-overview nil
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "^K (0, 1 recent)$" (car (split-string text "\n"))))
        (should (string-match-p (format "^  %-48s  Recent    " "old chat")
                                (cadr (split-string text "\n")))))
      (persp-overview-tests--goto "old chat")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (error "Should not ask"))))
        (should-error (persp-overview-kill) :type 'user-error)))))

(ert-deftest persp-overview-agent-shell-loads-without-agent-shell-test ()
  "The Agent kind is there before `agent-shell' is, with its recent sessions."
  (let* ((shell-dir (file-name-directory (locate-library "agent-shell")))
         (load-path-args (seq-mapcat
                          (lambda (dir) (list "-L" dir))
                          (seq-remove (lambda (dir) (file-equal-p dir shell-dir))
                                      (seq-filter #'stringp load-path))))
         (script "
(setq persp-suppress-no-prefix-key-warning t)
(require 'persp-overview)
(require 'persp-overview-agent-shell)
(let ((agent (seq-find (lambda (s) (equal (map-elt s :name) \"Agent\")) persp-overview--sources)))
  (princ (format \"%S %S %S %S\\n\"
                 (and agent t)
                 (featurep 'agent-shell)
                 (persp-overview-agent-shell--buffers)
                 (keymap-lookup persp-overview-mode-map \"a\")))
  (princ (format \"%S\\n\"
                 (cl-letf (((symbol-function 'persp-overview-agent-shell--sessions)
                            (lambda () '(((id . \"s1\") (title . \"Old chat\") (updated . 0))))))
                   (mapcar (lambda (p) (map-elt p :name))
                           (persp-overview-agent-shell--placeholders \"any\"))))))")
         (output (with-temp-buffer
                   (apply #'call-process (expand-file-name invocation-name invocation-directory)
                          nil t nil "-Q" "--batch" "-L" default-directory
                          (append load-path-args (list "--eval" (format "(progn %s)" script))))
                   (buffer-string))))
    (should (string-match-p "^t nil nil persp-overview-jump$" output))
    (should (string-match-p "^(\"Old chat\")$" output))))

(ert-deftest persp-overview-agent-shell--on-event-test ()
  "Only events that change a row trigger a refresh."
  (let ((refreshes 0))
    (cl-letf (((symbol-function 'persp-overview-refresh)
               (lambda () (cl-incf refreshes))))
      (persp-overview-agent-shell--on-event '((:event . agent-message-chunk)))
      (should (= refreshes 0))
      (persp-overview-agent-shell--on-event '((:event . turn-complete)))
      (should (= refreshes 1)))))

(provide 'persp-overview-tests)

;;; persp-overview-tests.el ends here
