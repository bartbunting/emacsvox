;;; emacsvox-iedit-tests.el --- Iedit advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'iedit)
(load (expand-file-name "../lisp/integrations/emacsvox-iedit.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-iedit-advice-is-current-and-direct ()
  "Current Iedit targets use native advice directly."
  (dolist (entry emacsvox-iedit--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(require 'emacsvox-test-speech)

(ert-deftest emacsvox-iedit-last-occurrence-keeps-explicit-properties ()
  "Keep explicit protection and voices for repeat, leaving plain words available."
  (let ((transient-mark-mode t)
        (iedit-auto-save-occurrence-in-kill-ring t)
        (iedit-last-occurrence-global nil)
        (iedit-last-initial-string-global nil)
        (iedit-occurrence-type-global nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (kill-ring nil) (kill-ring-yank-pointer nil))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "GreenOranges\nGreenOranges\n")
        (goto-char 7)
        (put-text-property 1 6 'personality 'inaudible)
        (put-text-property 6 13 'secret t)
        (emacsvox-test--command-output 'iedit-mode)
        (should (= 2 (length iedit-occurrences-overlays)))
        (emacsvox-test--command-output 'iedit-mode)
        (should (equal (car kill-ring) "GreenOranges"))
        (should (eq (get-text-property 0 'personality (car kill-ring)) 'inaudible))
        (should (equal "Green hidden password"
                       (emacsvox-aural--replay-copy (car kill-ring))))
        (emacsvox-test--command-output 'iedit-mode '(4))
        (should (= 2 (length iedit-occurrences-overlays)))
        (should (equal "Green hidden password"
                       (emacsvox-aural--replay-copy iedit-initial-string-local)))
        (emacsvox-test--command-output 'iedit-mode)))))

(ert-deftest emacsvox-iedit-graphical-retains-masks-on-the-chosen-match ()
  "Keep a partial mark through messages, case changes, copy and reuse."
  (skip-unless (display-graphic-p))
  (let ((transient-mark-mode t)
        (inhibit-message nil) (message-log-max 200)
        (iedit-last-occurrence-global nil)
        (iedit-last-initial-string-global nil)
        (iedit-occurrence-type-global nil)
        (iedit-search-invisible search-invisible)
        (emacsvox-last-message nil)
        (iedit-auto-save-occurrence-in-kill-ring t)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (select-active-regions nil)
        (kill-ring nil) (kill-ring-yank-pointer nil))
    (save-window-excursion
      (dolist (overlay '(nil t))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (setq-local voice-lock-mode t emacsvox-speak-messages t)
          (insert "Red+Oranges pie\nRed+Oranges juice\n")
          (if overlay
              (overlay-put (make-overlay 4 12) 'secret t)
            (put-text-property 4 12 'secret t))
          (put-text-property 1 4 'personality 'voice-animate)
          (goto-char 12)
          (push-mark 1 t t)
          (setq mark-active t deactivate-mark nil)
          (cl-labels
              ((check (command &optional prefix)
                 (let ((out (emacsvox-test--command-output command prefix)))
                   (should (string-search "Red" (car out)))
                   (should (string-search "hidden password" (car out)))
                   (dolist (part out)
                     (should-not (string-search "Oranges" (format "%S" part)))))))
            (check 'iedit-mode)
            (should (= 2 (length iedit-occurrences-overlays)))
            (check 'emacsvox-speak-message-again)
            (check 'iedit-toggle-case-sensitive)
            (check 'emacsvox-speak-message-again '(4))
            (check 'iedit-toggle-search-invisible)
            (emacsvox-test--command-output 'iedit-mode)
            (should (equal "Red+Oranges" (car kill-ring)))
            (should (eq 'voice-animate (get-text-property 0 'personality (car kill-ring))))
            (should-not (string-search "Oranges" (emacsvox-aural--replay-copy (car kill-ring))))
            (check 'iedit-mode '(4))
            (emacsvox-test--command-output 'iedit-mode)
            (goto-char 17)
            (push-mark 17 t t)
            (goto-char 28)
            (setq mark-active t deactivate-mark nil)
            (let ((wire (car (emacsvox-test--command-output 'iedit-mode))))
              (should (string-search "Oranges" wire))
              (should-not (string-search "hidden password" wire)))
            (emacsvox-test--command-output 'iedit-mode)))))))

(provide 'emacsvox-iedit-tests)
;;; emacsvox-iedit-tests.el ends here
