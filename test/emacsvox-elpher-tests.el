;;; emacsvox-elpher-tests.el --- Elpher advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(require 'emacsvox-test-speech)
(package-initialize)
(require 'elpher)
(load (expand-file-name "../lisp/integrations/emacsvox-elpher.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-elpher-advice-is-current-and-direct ()
  "Current Elpher targets use native advice directly."
  (dolist (target emacsvox-elpher--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-elpher-feedback-is-target-aware ()
  "Only the matching interactive Elpher command provides feedback."
  (let ((ems--interactive-fn-name 'elpher-go)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (emacsvox--advice-elpher-jump-after)
      (emacsvox--advice-elpher-go-after))
    (should (equal (nreverse events) '(mode-line open-object)))))

(ert-deftest emacsvox-elpher-link-uses-the-displayed-label ()
  "The first Tab and later button steps honour the same speech marks."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (elpher-mode)
      (setq-local voice-lock-mode t)
      (let ((inhibit-read-only t) (emacsvox-speak-messages nil))
        (insert "Library\n")
        (elpher-insert-index-record "Blue Pears Mint"
                                    (elpher-address-from-url "gemini://example.invalid/First"))
        (elpher-insert-index-record "Second"
                                    (elpher-address-from-url "gemini://example.invalid/Two"))
        (goto-char (point-min))
        (search-forward "Pears")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (search-forward "Mint")
        (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
        (dolist (cmd '(elpher-next-link elpher-prev-link))
          (goto-char (point-min))
          (when (eq cmd 'elpher-prev-link) (search-forward "Second") (backward-char))
          (let* ((out (emacsvox-test--command-output cmd))
                 (wire (car out)))
            (should (button-at (point)))
            (should (string-search "large-movement" wire))
            (should-not (string-search "Mint" wire))
            (should-not (string-search "Second" wire))
            (should-not (string-search "button.ogg" wire))
            (emacsvox-test--check-live-only out "Pears")))))))

(provide 'emacsvox-elpher-tests)
;;; emacsvox-elpher-tests.el ends here
