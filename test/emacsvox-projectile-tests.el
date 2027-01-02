;;; emacsvox-projectile-tests.el --- Projectile advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(require 'projectile)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-projectile.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-projectile-advice-is-current-and-direct ()
  "Current Projectile targets use native advice directly."
  (dolist (entry emacsvox-projectile--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-projectile-confirm-the-file-opened ()
  "The file hook names the selected buffer before its own header."
  (save-window-excursion
    (let* ((file (make-temp-file "Orchard" nil ".txt"))
           (name (file-name-nondirectory file))
           (target (find-file-noselect file))
           (emacsvox-speak-messages nil))
      (unwind-protect
          (progn
            (with-current-buffer target (setq-local header-line-format "Fruit list"))
            (cl-letf (((symbol-function 'projectile-acquire-root)
                       (lambda () (file-name-directory file)))
                      ((symbol-function 'projectile-project-files) (lambda (&rest _) (list name)))
                      ((symbol-function 'projectile-completing-read) (lambda (&rest _) name)))
              (let ((wire (car (emacsvox-test--command-output #'projectile-find-file))))
                (should (eq target (window-buffer)))
                (should (< (string-search name wire) (string-search "Fruit list" wire))))))
        (kill-buffer target)
        (delete-file file)))))

(ert-deftest emacsvox-projectile-known-projects-cue-removals-only ()
  "Keep cleanup messages and avoid replaying the current draft."
  (let* ((dir (file-name-as-directory (make-temp-file "project-list" t)))
         (projectile-known-projects-file (expand-file-name "known" dir))
         (projectile-known-projects-on-file nil)
         (projectile--known-projects-file-mtime nil)
         (projectile-known-projects (list dir (expand-file-name "removed/" dir)))
         (emacsvox-speak-messages nil))
    (unwind-protect
        (with-temp-buffer
          (insert "Unrelated draft")
          (dolist (command '(projectile-cleanup-known-projects projectile-clear-known-projects))
            (let ((out (emacsvox-test--command-output command)))
              (should-not (string-search "Unrelated" (car out)))
              (should (equal (mapcar #'emacsvox-aural-concrete-action-cue
                                     (emacsvox-aural-concrete-plan-before (caadr out)))
                             '(task-done))))
            (should-not (nth 1 (emacsvox-test--command-output command))))
          (should-not projectile-known-projects))
      (delete-directory dir t))))

(ert-deftest emacsvox-projectile-commands-leave-feedback-to-the-result ()
  "A delegated command or build launch must not read the draft or cue success."
  (with-temp-buffer
    (insert "Unrelated draft")
    (let ((emacsvox-speak-messages nil) commands)
      (cl-letf (((symbol-function 'projectile--run-lifecycle-phase)
                 (lambda (phase &rest _) (push phase commands)))
                ((symbol-function 'projectile-acquire-root) (lambda () temporary-file-directory))
                ((symbol-function 'execute-extended-command)
                 (lambda () (interactive) (push 'command commands)))
                ((symbol-function 'read-shell-command) (lambda (&rest _) "printf Apples"))
                ((symbol-function 'shell-command) (lambda (&rest _) (push 'shell commands)))
                ((symbol-function 'async-shell-command) (lambda (&rest _) (push 'async commands))))
        (dolist (command '(projectile-compile-project projectile-test-project
                           projectile-run-project projectile-run-command-in-root
                           projectile-run-shell-command-in-root
                           projectile-run-async-shell-command-in-root))
          (should-not (nth 1 (emacsvox-test--command-output command))))
        (should (equal (nreverse commands) '(compile test run command shell async)))))))

(ert-deftest emacsvox-projectile-list-and-settings-keep-their-cues ()
  "Read the filtered Ibuffer row and the directory settings after their cues."
  (require 'emacsvox-ibuffer)
  (save-window-excursion
    (ert-with-temp-directory dir
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (rename-buffer "Garden Pears" t)
        (setq-local header-line-format (list (propertize "Pears" 'secret t)))
        (setq default-directory (file-name-as-directory dir)
              buffer-file-name (expand-file-name "Fruit.txt" dir))
        (let* ((source (current-buffer))
               (root default-directory)
               (settings (expand-file-name ".dir-locals.el" dir))
               (name (format "*%s Buffers*" (funcall projectile-project-name-function root)))
               (inhibit-message nil) (emacsvox-speak-messages t)
               (ibuffer-expert nil) (ibuffer-hook nil))
          (write-region ";; Directory settings\n" nil settings nil 'quiet)
          (unwind-protect
              (cl-letf (((symbol-function 'projectile-acquire-root) (lambda () root))
                        ((symbol-function 'projectile-project-root) (lambda (&rest _) root))
                        ((symbol-function 'projectile-project-buffer-p)
                         (lambda (buffer &rest _) (eq buffer source))))
                (let* ((out (emacsvox-test--command-output #'projectile-ibuffer))
                       (wire (car out)))
                  (should (eq source (ibuffer-current-buffer)))
                  (should (string-search "Garden" wire))
                  (should-not (string-match-p "Commands:\\|Formats have\\|Updating buffer" wire))
                  (should-not (string-match "^s$" wire (string-search "/task-done." wire)))
                  (should (string-search "/task-done." wire))
                  (when (display-graphic-p) (emacsvox-test--check-live-only out "Pears")))
                (switch-to-buffer source)
                (let ((wire (car (emacsvox-test--command-output #'projectile-edit-dir-locals))))
                  (should (< (string-search "/open-object." wire)
                             (string-search "Directory settings" wire)))
                  (should-not (string-match "^s$" wire (string-search "/open-object." wire)))))
            (when-let* ((buf (get-buffer name))) (kill-buffer buf))
            (when-let* ((buf (get-file-buffer settings))) (kill-buffer buf))))))))

(provide 'emacsvox-projectile-tests)
;;; emacsvox-projectile-tests.el ends here
