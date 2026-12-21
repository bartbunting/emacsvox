;;; emacsvox-projectile-tests.el --- Projectile advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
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

(provide 'emacsvox-projectile-tests)
;;; emacsvox-projectile-tests.el ends here
