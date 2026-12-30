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

(provide 'emacsvox-rpm-spec-tests)
;;; emacsvox-rpm-spec-tests.el ends here
