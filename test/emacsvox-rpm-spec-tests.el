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

(ert-deftest emacsvox-rpm-spec-toggle-and-option-cues ()
  "Play the new switch state and confirm only changed build options."
  (with-temp-buffer
    (let ((rpm-spec-quiet nil) (rpm-spec-nodeps nil)
          (rpm-spec-buildroot "old") (rpm-spec-timecheck "1") (rpm-spec-target "old")
          (emacsvox-speak-messages nil))
      (dolist (cmd '(rpm-toggle-quiet rpm-toggle-nodeps))
        (dolist (cue '("on" "off"))
          (let ((wire (car (emacsvox-test--command-output cmd))))
            (should (= 2 (length (split-string wire (concat "/" cue "\\."))))))))
      (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "2")))
        (dolist (cmd '(rpm-change-timecheck-option rpm-change-buildroot-option
                       rpm-change-target-option))
          (let ((wire (car (emacsvox-test--command-output cmd))))
            (should (= 2 (length (split-string wire "/modified-object\\.")))))
          (should-not (cadr (emacsvox-test--command-output cmd))))))))

(ert-deftest emacsvox-rpm-spec-interactive-tag-edits ()
  "Use one cue for replacements and nested group insertion."
  (dolist (case '((rpm-change-tag "Version") (rpm-change-packager "Packager")
                  (rpm-change-group "Group") (rpm-insert-tag "Group")
                  (rpm-insert-group "Group")))
    (with-temp-buffer
      (let* ((cmd (car case)) (tag (cadr case))
             (change (string-prefix-p "rpm-change" (symbol-name cmd)))
             (emacsvox-speak-messages nil))
        (when change (insert tag ": old\n"))
        (goto-char 1)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt &rest _) (if (equal prompt "Tag: ") tag "new")))
                  ((symbol-function 'read-from-minibuffer) (lambda (&rest _) "new")))
          (let ((wire (car (emacsvox-test--command-output cmd))))
            (should (equal (buffer-string) (concat tag ": new\n")))
            (should (= 2 (length (split-string wire "/modified-object\\.")))))
          (when change
            (should-not (cadr (emacsvox-test--command-output cmd)))
            (erase-buffer)
            (should-not (string-search "/modified-object."
                                       (car (emacsvox-test--command-output cmd))))))))))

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

(ert-deftest emacsvox-rpm-spec-group-completion-keeps-replacement-bounds ()
  "Completion may use its own match before the group is replaced."
  (with-temp-buffer
    (insert "Name: Fruit\nGroup: Apples\nVersion: 1\n")
    (goto-char 1)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (string-match "blue" "red blue")
                 "Oranges")))
      (emacsvox-test--command-output 'rpm-change-group))
    (should (equal (buffer-string) "Name: Fruit\nGroup: Oranges\nVersion: 1\n"))))

(ert-deftest emacsvox-rpm-spec-graphical-groups-and-options-keep-marks ()
  "Keep speech marks on a completed group and an edited build option."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (case '((rpm-change-group) (rpm-change-buildroot-option rpm-spec-buildroot)
                    (rpm-change-target-option rpm-spec-target)
                    (rpm-change-timecheck-option rpm-spec-timecheck)))
      (dolist (keys '("RET" "a b c RET"))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Group: Pears Mute")
          (overlay-put (make-overlay 8 13) 'secret t)
          (put-text-property 14 18 'personality 'inaudible)
          (goto-char 1)
          (let* ((initial (concat (propertize "Pears" 'secret t) " "
                                  (propertize "Mute" 'personality 'inaudible)))
                 (rpm-spec-buildroot initial) (rpm-spec-timecheck initial)
                 (rpm-spec-target initial)
                 (minibuffer-history nil) (emacsvox-show-point nil)
                 (voice-lock-mode t)
                 (unread-command-events (append (kbd keys) '(7 7))))
            (emacsvox-test--command-output (car case))
            (dolist (value (list (car minibuffer-history)
                                 (if (cadr case) (symbol-value (cadr case))
                                   (buffer-substring 8 (point-max)))))
              (should (equal value (if (equal keys "RET") "Pears Mute" "Pears Muteabc")))
              (with-temp-buffer
                (setq-local voice-lock-mode t)
                (insert value)
                (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
                  (emacsvox-test--check-live-only out "Pears")
                  (should-not (string-search "Mute" (car out)))
                  (unless (equal keys "RET") (should (string-search "abc" (car out)))))))))))))

(provide 'emacsvox-rpm-spec-tests)
;;; emacsvox-rpm-spec-tests.el ends here
