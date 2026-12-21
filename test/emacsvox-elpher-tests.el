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

(ert-deftest emacsvox-elpher-copy-follows-the-saved-url ()
  "Keep marked URL components across escaping, filtering and later review."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (elpher-mode)
      (setq-local voice-lock-mode t)
      (let* ((inhibit-read-only t)
             (interprogram-cut-function nil) (interprogram-paste-function nil)
             (url (concat "gemini://example.invalid/" (propertize "Green Péars" 'secret t)
                          "/" (propertize "Mint" 'personality 'inaudible) "/Apple")))
        (elpher-insert-index-record "Fruit" (elpher-address-from-url url))
        (setq-local elpher-current-page (elpher-page-from-url url))
        (goto-char (point-min))
        (search-forward "Fruit")
        (backward-char)
        (dolist (cmd '(elpher-copy-link-url elpher-copy-current-url))
          (dolist (emacsvox-speak-messages '(t nil))
            (dolist (filter '(plain shorter decline))
              (let* ((kill-ring (list "Earlier")) (kill-ring-yank-pointer kill-ring)
                     (emacsvox-last-message nil)
                     (kill-transform-function
                      (pcase filter
                        ('plain #'substring-no-properties)
                        ('shorter (lambda (_) "Plum"))
                        ('decline #'ignore)))
                     (out (emacsvox-test--command-output cmd))
                     (wire (car out)))
                (should-not (string-search "Earlier" wire))
                (should-not (string-search "Mint" wire))
                (should-not (string-search "key.ogg" wire))
                (if (eq filter 'decline)
                    (progn
                      (should (equal kill-ring '("Earlier")))
                      (should (string-search "Nothing copied" wire))
                      (should-not (string-search "mark-object" wire)))
                  (should (string-search "mark-object" wire)))
                (pcase filter
                  ('plain
                   (should (equal (car kill-ring)
                                  "gemini://example.invalid/Green%20P%C3%A9ars/Mint/Apple"))
                   (should (string-search "Apple" wire))
                   (should (eq (get-text-property (string-search "Mint" (car kill-ring))
                                                  'personality (car kill-ring))
                               'inaudible))
                   (emacsvox-test--check-live-only out "Green")
                   (should-not (string-search "A9ars" (prin1-to-string (cdr out)))))
                  ('shorter
                   (should (equal (car kill-ring) "Plum"))
                   (should (string-search "Plum" wire))))
                (unless (eq filter 'plain) (should-not (string-search "Green" wire)))))))))))

(provide 'emacsvox-elpher-tests)
;;; emacsvox-elpher-tests.el ends here
