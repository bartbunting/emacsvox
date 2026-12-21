;;; emacsvox-eglot-tests.el --- Eglot advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'eglot)
(require 'eldoc)
(require 'ert)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-eglot.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-eglot-navigation-follows-the-xref-result ()
  "Read the selected list or source once and leave failed lookups alone."
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "OrchardTarget"))
      (insert "A " (propertize "Pear" 'secret t) " tree.\nA Plum tree.\n")
      (let* ((target (current-buffer))
             (items (list (xref-make "A Pear tree." (xref-make-buffer-location target 3))
                          (xref-make "A Plum tree." (xref-make-buffer-location target 16))))
             (xref-buffer-name (generate-new-buffer-name "*eglot-xref-test*"))
             (xref--history (xref--make-xref-history))
             (xref-history-storage #'xref-global-history)
             (xref-show-xrefs-function #'xref--show-xref-buffer)
             (emacsvox-speak-messages nil))
        (unwind-protect
            (with-temp-buffer
              (let ((source (current-buffer)))
                (insert "Original line.")
                (setq-local xref-backend-functions (list (lambda () 'eglot)))
                (cl-letf (((symbol-function 'eglot--lsp-xrefs-for-method)
                           (lambda (&rest _) items)))
                  (dolist (action '(nil show t))
                    (switch-to-buffer source)
                    (delete-other-windows)
                    (let* ((xref-auto-jump-to-first-xref action)
                           (out (emacsvox-test--command-output #'eglot-find-declaration)))
                      (should-not (string-search "Original line" (car out)))
                      (should (eq (window-buffer)
                                  (if (eq action t) target (get-buffer xref-buffer-name))))
                      (if action
                          (emacsvox-test--check-live-only out "Pear")
                        (should (string-search "OrchardTarget" (car out))))))
                  (switch-to-buffer source)
                  (delete-other-windows)
                  (setq items nil)
                  (should-not (nth 1 (emacsvox-test--command-output #'eglot-find-implementation)))
                  (setq items (list (xref-make "Missing" (xref-make-bogus-location "Unavailable"))))
                  (let ((xref-auto-jump-to-first-xref t))
                    (should-not (nth 1 (emacsvox-test--command-output #'eglot-find-typeDefinition)))))))
          (when-let* ((buf (get-buffer xref-buffer-name))) (kill-buffer buf)))))))

(ert-deftest emacsvox-eglot-help-feedback-is-mode-scoped ()
  "Only read an ElDoc buffer displayed from a managed buffer."
  (save-window-excursion
    (let ((eldoc--doc-buffer (generate-new-buffer " *eglot-doc*"))
          (emacsvox-speak-messages nil))
      (unwind-protect
          (progn
            (with-current-buffer eldoc--doc-buffer
              (insert "Doc for " (propertize "Pears" 'secret t) "."))
            (dolist (action '(display-buffer-no-window display-buffer-same-window
                              display-buffer-pop-up-window))
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (delete-other-windows)
                (let ((display-buffer-overriding-action (list action '(allow-no-window . t)))
                      (eglot--managed-mode t))
                  (let ((out (emacsvox-test--command-output #'eldoc-doc-buffer)))
                    (if (eq action 'display-buffer-no-window)
                        (should-not (nth 1 out))
                      (emacsvox-test--check-live-only out "Pears"))))))
            (let ((eglot--managed-mode nil))
              (should-not (nth 1 (emacsvox-test--command-output #'eldoc-doc-buffer)))))
        (kill-buffer eldoc--doc-buffer)))))

(provide 'emacsvox-eglot-tests)
