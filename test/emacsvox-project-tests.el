;;; emacsvox-project-tests.el --- Project advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Project advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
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

(ert-deftest emacsvox-project-list-buffers-follows-the-viewer ()
  "Read the displayed project row, leaving focus wherever the viewer put it."
  (require 'emacsvox-buff-menu)
  (require 'emacsvox-ibuffer)
  (save-window-excursion
    (ert-with-temp-directory dir
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (rename-buffer "Garden Pears" t)
        (setq default-directory (file-name-as-directory dir)
              buffer-file-name (expand-file-name (buffer-name) dir))
        (setq-local header-line-format (list "Caller " (propertize "Pears" 'secret t)))
        (let* ((source (current-buffer))
               (project (cons 'transient default-directory))
               (menu (get-buffer "*Buffer List*"))
               (list-name (format "*Ibuffer-%s*" (project-name project)))
               (inhibit-message nil) (emacsvox-speak-messages t)
               (ibuffer-expert nil) (ibuffer-hook nil))
          (unwind-protect
              (cl-letf (((symbol-function 'project-current) (lambda (&rest _) project)))
                (dolist (project-buffers-viewer '(project-list-buffers-buffer-menu
                                                 project-list-buffers-ibuffer))
                  (switch-to-buffer source)
                  (delete-other-windows)
                  (let* ((ibuffer (eq project-buffers-viewer 'project-list-buffers-ibuffer))
                         (out (emacsvox-test--command-output #'project-list-buffers '(4)))
                         (wire (car out)))
                    (should (get-buffer-window (if ibuffer list-name "*Buffer List*")))
                    (should (eq (not ibuffer) (eq (window-buffer) source)))
                    (should (string-search "Garden" wire))
                    (should (string-search "/open-object." wire))
                    (should-not (string-match-p "Commands:\\|Formats have\\|Updating buffer\\|Caller" wire))
                    (when (display-graphic-p) (emacsvox-test--check-live-only out "Pears")))))
            (when-let* ((buf (get-buffer list-name))) (kill-buffer buf))
            (unless menu
              (when-let* ((buf (get-buffer "*Buffer List*"))) (kill-buffer buf)))))))))

(provide 'emacsvox-project-tests)
;;; emacsvox-project-tests.el ends here
