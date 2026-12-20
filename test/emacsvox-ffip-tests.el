;;; emacsvox-ffip-tests.el --- FFIP advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'find-file-in-project)
(load (expand-file-name "../lisp/integrations/emacsvox-ffip.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ffip-advice-is-current-and-direct ()
  "Current FFIP targets use native advice directly."
  (dolist (target emacsvox-ffip--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(require 'emacsvox-test-speech)

(ert-deftest emacsvox-ffip-empty-search-keeps-only-the-failure ()
  "An unsuccessful project search never opens the source buffer."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "FruitList" t)
      (insert "missing.txt")
      (goto-char 2)
      (let ((source (current-buffer))
            (emacsvox-speak-messages nil))
        (cl-letf (((symbol-function 'ffip-project-search)
                   (lambda (&rest _) nil))
                  ((symbol-function 'ffip-read-keyword) (lambda () "missing")))
          (dolist (command '(ffip find-file-in-project
                             find-file-in-project-by-selected
                             find-file-in-project-at-point))
            (let ((out (emacsvox-test--command-output command nil 2)))
              (should (eq source (window-buffer)))
              (should-not (string-search "/open-object." (car out)))
              (should-not (string-search "FruitList" (car out)))
              (should-not (string-search "FruitList" (nth 2 out))))))))))

(ert-deftest emacsvox-ffip-opens-the-selected-file-once ()
  "A single match opens immediately and can return nil on success."
  (let* ((root (make-temp-file "ffip-test" t))
         (file (expand-file-name "Blueberry.txt" root))
         (ffip-project-root root)
         (ffip-find-files-history nil))
    (unwind-protect
        (save-window-excursion
          (write-region "Fruit" nil file nil 'silent)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq default-directory (file-name-as-directory root))
            (insert "./Blueberry.txt")
            (goto-char 4)
            (let ((source (current-buffer)))
              (cl-letf (((symbol-function 'ffip-project-search)
                         (lambda (&rest _) (list (cons "Blueberry.txt" file))))
                        ((symbol-function 'ffip-read-keyword) (lambda () "Blueberry")))
                (dolist (command '(ffip find-file-in-project
                                   find-file-in-project-by-selected
                                   find-file-in-project-at-point))
                  (switch-to-buffer source)
                  (let* ((out (emacsvox-test--command-output command))
                         (wire (car out))
                         (cue (string-search "/open-object." wire)))
                    (should (equal file buffer-file-name))
                    (should cue)
                    (should-not (string-search "/open-object." wire (1+ cue)))
                    (should (string-search "Blueberry" wire cue))
                    (should-not (string-search "\ns\n" wire cue))
                    (should (nth 1 out))
                    (should (cl-every
                             (lambda (plan)
                               (eq 'ffip (plist-get
                                          (emacsvox-aural-concrete-plan-context plan)
                                          :module)))
                             (nth 1 out)))))))))
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
      (delete-directory root t))))

(provide 'emacsvox-ffip-tests)
;;; emacsvox-ffip-tests.el ends here
