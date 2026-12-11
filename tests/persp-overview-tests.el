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
  `(let ((persp-overview--sources nil))
     (dolist (source ,sources)
       (persp-overview-register-source :source source))
     ,@body))

(defun persp-overview-tests--source (name buffers)
  "Return a source called NAME offering BUFFERS."
  `((:name . ,name)
    (:buffers . ,(lambda () buffers))
    (:status . ,(lambda (buffer) (format "status of %s" (buffer-name buffer))))))

(ert-deftest persp-overview-register-source-replaces-same-name-test ()
  "Registering a source twice keeps one, in the latest form."
  (persp-overview-tests--with-sources nil
    (persp-overview-register-source :source '((:name . "A") (:description . first)))
    (persp-overview-register-source :source '((:name . "B")))
    (persp-overview-register-source :source '((:name . "A") (:description . second)))
    (should (equal (mapcar (lambda (source) (map-elt source :name))
                           persp-overview--sources)
                   '("B" "A")))
    (should (eq (map-elt (persp-overview--source-named "A") :description)
                'second))))

(ert-deftest persp-overview-register-source-requires-name-test ()
  "A source without :name is rejected."
  (persp-overview-tests--with-sources nil
    (should-error (persp-overview-register-source :source '((:buffers . ignore))))))

(ert-deftest persp-overview--entries-scopes-to-perspective-test ()
  "Only buffers in the perspective are listed, grouped by source."
  (let ((in-a (generate-new-buffer "in-a"))
        (in-b (generate-new-buffer "in-b"))
        (elsewhere (generate-new-buffer "elsewhere")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list in-a elsewhere))
                  (persp-overview-tests--source "B" (list in-b)))
          (cl-letf (((symbol-function 'persp-overview--persp-buffers)
                     (lambda (_name) (list in-a in-b))))
            (with-temp-buffer
              (let ((entries (persp-overview--entries)))
                (should (equal (mapcar #'car entries)
                               (list (cons in-a "A") (cons in-b "B"))))
                (should (equal (cadr (car entries))
                               ["A" "in-a" "status of in-a" ""]))))))
      (mapc #'kill-buffer (list in-a in-b elsewhere)))))

(ert-deftest persp-overview--entries-skips-killed-buffers-test ()
  "A source returning a killed buffer does not break the listing."
  (let ((dead (generate-new-buffer "dead")))
    (kill-buffer dead)
    (persp-overview-tests--with-sources
        (list (persp-overview-tests--source "A" (list dead)))
      (cl-letf (((symbol-function 'persp-overview--persp-buffers)
                 (lambda (_name) (list dead))))
        (with-temp-buffer
          (should-not (persp-overview--entries)))))))

(ert-deftest persp-overview--entries-unknown-perspective-test ()
  "A perspective that no longer exists lists nothing."
  (let ((buffer (generate-new-buffer "orphan")))
    (unwind-protect
        (persp-overview-tests--with-sources
            (list (persp-overview-tests--source "A" (list buffer)))
          (cl-letf (((symbol-function 'persp-overview--persp-buffers) #'ignore))
            (with-temp-buffer
              (should-not (persp-overview--entries)))))
      (kill-buffer buffer))))

(ert-deftest persp-overview-create-uses-only-creating-source-test ()
  "With one creating source, `persp-overview-create' does not prompt."
  (let ((created nil))
    (persp-overview-tests--with-sources
        (list '((:name . "Read only"))
              `((:name . "Maker")
                (:create . ,(lambda () (interactive) (setq created t)))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Should not prompt"))))
        (persp-overview-create))
      (should created))))

(ert-deftest persp-overview-create-without-creating-source-test ()
  "With no creating source, `persp-overview-create' says so."
  (persp-overview-tests--with-sources (list '((:name . "Read only")))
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
