;;; emacsvox-rpm-spec-tests.el --- rpm-spec advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'rpm-spec-mode)
(load (expand-file-name "../lisp/integrations/emacsvox-rpm-spec.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-rpm-spec-advice-is-current-and-direct ()
  "Current rpm-spec targets use native advice directly."
  (dolist (entry emacsvox-rpm-spec--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-rpm-spec-section-destinations ()
  "Read the new section once, with no false movement at its start."
  (with-temp-buffer
    (insert "Name: apple\n%description\nFruit\n%prep\n%setup\n")
    (goto-char 1)
    (overlay-put (make-overlay 14 25) 'secret t)
    (should-not (cadr (emacsvox-test--command-output 'rpm-backward-section)))
    (let ((out (emacsvox-test--command-output 'rpm-forward-section)))
      (should (= (point) 13))
      (emacsvox-test--check-live-only out "description")
      (should (string-search "/large-movement." (car out)))
      (should-not (string-match "^s$" (car out) (string-search "/large-movement." (car out)))))
    (should-not (cadr (emacsvox-test--command-output 'rpm-beginning-of-section)))))

(ert-deftest emacsvox-rpm-spec-acknowledges-only-started-builds ()
  "An option error and a missing process must leave the launch cue quiet."
  (let ((emacsvox-speak-messages t) (inhibit-message nil)
        (rpm-spec-build-command "test-build") (rpm-no-gpg nil)
        (compilation-start-hook nil)
        (job (make-pipe-process :name "test-rpm" :noquery t)))
    (unwind-protect
        (cl-letf (((symbol-function 'rpm-build)
                   (lambda (_)
                     (with-temp-buffer
                       (rpmbuild-mode)
                       (let ((emacsvox-speak-messages t))
                         (dolist (process (list nil job job))
                           (run-hook-with-args 'compilation-start-hook process)))))))
          (let ((rpm-spec-short-circuit t))
            (dolist (cmd '(rpm-build-prepare rpm-list-check rpm-build-binary
                           rpm-build-source rpm-build-all))
              (let ((wire (car (emacsvox-test--command-output cmd))))
                (should-not (string-search "Launched" wire))
                (should-not (string-search "/task-done." wire))
                (should-not (string-search "/progress." wire))
                (when (display-graphic-p) (should (string-search "Cannot run" wire))))))
          (let ((rpm-spec-short-circuit nil))
            (dolist (cmd emacsvox-rpm-spec-build-commands)
              (let ((wire (car (emacsvox-test--command-output cmd))))
                (should (= 2 (length (split-string wire "Launched build"))))
                (should (string-search "/progress." wire))
                (should-not (string-search "/task-done." wire))))))
      (delete-process job))))

(ert-deftest emacsvox-rpm-spec-tag-result ()
  "Keep the missing-tag message and distinguish replacements from insertions."
  (with-temp-buffer
    (insert "Name: apple\nVersion: 1\n")
    (goto-char 1)
    (let ((emacsvox-speak-messages t) (inhibit-message nil) (tag "Release"))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) tag))
                ((symbol-function 'read-from-minibuffer) (lambda (&rest _) "2")))
        (let ((wire (car (emacsvox-test--command-output 'rpm-insert-tag '(4)))))
          (should-not (string-search "Inserted" wire))
          (when (display-graphic-p) (should (string-search "Release tag not found" wire))))
        (setq tag "Version")
        (let ((wire (car (emacsvox-test--command-output 'rpm-insert-tag '(4)))))
          (should (string-search "Version: 2" (buffer-string)))
          (should-not (string-search "Inserted" wire))
          (when (display-graphic-p) (should (string-search "Changed tag entry" wire))))
        (should-not (cadr (emacsvox-test--command-output 'rpm-insert-tag '(4))))
        (setq tag "Release")
        (let ((wire (car (emacsvox-test--command-output 'rpm-insert-tag))))
          (should (string-search "Release: 2" (buffer-string)))
          (when (display-graphic-p) (should (string-search "Inserted tag entry" wire))))))))

(ert-deftest emacsvox-rpm-spec-graphical-tag-input-keeps-marks ()
  "Keep privacy and mute properties when accepting or editing a tag value."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (cmd '(rpm-insert-tag rpm-change-tag rpm-change-packager))
      (dolist (append-text '(nil t))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local voice-lock-mode t)
          (insert "Packager: Pears Mute")
          (overlay-put (make-overlay (- (point) 10) (- (point) 5)) 'secret t)
          (put-text-property (- (point) 4) (point) 'personality 'inaudible)
          (goto-char 1)
          (let ((minibuffer-history nil) (emacsvox-show-point nil)
                (unread-command-events (if append-text '(32 97 98 99 13) '(13))))
            (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Packager")))
              (emacsvox-test--command-output cmd (and (eq cmd 'rpm-insert-tag) '(4))))
            (should (equal (buffer-string)
                           (if append-text "Packager: Pears Mute abc" "Packager: Pears Mute")))
            (dolist (text (list (buffer-string) (car minibuffer-history)))
              (with-temp-buffer
                (setq-local voice-lock-mode t)
                (insert text)
                (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
                  (emacsvox-test--check-live-only out "Pears")
                  (should-not (string-search "Mute" (car out)))
                  (when append-text (should (string-search "abc" (car out)))))))))))))

(provide 'emacsvox-rpm-spec-tests)
;;; emacsvox-rpm-spec-tests.el ends here
