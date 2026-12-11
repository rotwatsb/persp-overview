;;; persp-overview-tests.el --- Tests for persp-overview -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'map)
(require 'persp-overview)
(require 'persp-overview-agent-shell)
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
