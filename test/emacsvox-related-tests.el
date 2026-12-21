;;; emacsvox-related-tests.el --- Related advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'related)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-related.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-related-advice-is-current-and-direct ()
  "Current Related targets use native advice directly."
  (dolist (target emacsvox-related--advice-targets)
    (should (commandp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-related-announces-real-selections ()
  "Read the selected name and header.  A failed choice gets no cue."
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "OrchardList.txt"))
      (switch-to-buffer (current-buffer))
      (let ((source (current-buffer)) (emacsvox-speak-messages nil))
        (should-not (nth 1 (emacsvox-test--command-output #'related-switch-forward)))
        (with-temp-buffer
          (rename-buffer (generate-new-buffer-name "OrchardList.md"))
          (setq-local header-line-format "Fresh apples")
          (let ((target (current-buffer)))
            (switch-to-buffer source)
            (let ((wire (car (emacsvox-test--command-output #'related-switch-forward))))
              (should (eq target (window-buffer)))
              (should (< (string-search "OrchardList.md" wire) (string-search "Fresh apples" wire))))
            (should (string-search "OrchardList.txt"
                                   (car (emacsvox-test--command-output #'related-switch-backward))))
            (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Missing")))
              (should-not (nth 1 (emacsvox-test--command-output #'related-switch-buffer)))
              (should (eq source (window-buffer))))))))))

(provide 'emacsvox-related-tests)
;;; emacsvox-related-tests.el ends here
