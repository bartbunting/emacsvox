;;; emacsvox-project-tests.el --- Project advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Project advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'project)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-project.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--project-after-targets
  '(project-vc-dir project-switch-to-buffer project-find-file project-dired)
  "Project commands using generated native after advice.")

(ert-deftest emacsvox-project-advice-is-directly-registered ()
  "Migrated Project advice uses native advice directly."
  (dolist (target emacsvox-test--project-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-project-feedback-is-target-aware ()
  "Read the chosen buffer and header once, only on an explicit switch."
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "GardenNotes"))
      (setq-local header-line-format (concat "Fresh " (propertize "Pears" 'secret t)))
      (let ((target (current-buffer)) (emacsvox-speak-messages nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'project--read-project-buffer) (lambda () target)))
            (let* ((out (emacsvox-test--command-output #'project-switch-to-buffer))
                   (wire (car out)))
              (should (eq target (window-buffer)))
              (should (< (string-search "GardenNotes" wire) (string-search "Fresh" wire)))
              (should (= 2 (length (split-string wire "GardenNotes"))))
              (emacsvox-test--check-live-only out "Pears")))
          (should-not
           (nth 1 (emacsvox-test--command-output
                   (lambda () (interactive) (project-switch-to-buffer target))))))))))

(provide 'emacsvox-project-tests)
;;; emacsvox-project-tests.el ends here
