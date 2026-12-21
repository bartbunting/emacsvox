;;; emacsvox-hide-lines-tests.el --- hide-lines advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'hide-lines)
(load (expand-file-name "../lisp/integrations/emacsvox-hide-lines.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-hide-lines-advice-is-current-and-direct ()
  "Current hide-lines targets use native advice directly."
  (dolist (target emacsvox-hide-lines--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--hide-lines-button (wire)
  "Check for one button in WIRE and return its index."
  (let ((pos (string-search "/button." wire)))
    (should pos)
    (should-not (string-search "/button." wire (1+ pos)))
    pos))

(ert-deftest emacsvox-hide-lines-show-all-requires-hidden-text ()
  "Skip empty folds, then expose the last line without a final newline."
  (with-temp-buffer
    (insert "Apples\nPears")
    (hide-lines-not-matching ".")
    (should-not (string-search
                 "/button." (car (emacsvox-test--command-output 'hide-lines-show-all))))
    (hide-lines-matching "Apples")
    (let ((wire (car (emacsvox-test--command-output 'hide-lines-show-all))))
      (should (< (emacsvox-test--hide-lines-button wire) (string-search "Pears" wire)))
      (should (eobp)))
    (should-not (string-search
                 "/button." (car (emacsvox-test--command-output 'hide-lines-show-all))))))

(ert-deftest emacsvox-hide-lines-follows-the-visible-row ()
  "Filtering can change the line at the cursor while leaving point alone."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (use-local-map (copy-keymap (current-local-map)))
      (local-set-key (kbd "C-c z") #'hide-lines)
      (insert "Red apples\n" (propertize "Lemon" 'secret t) " "
              (propertize "wedges" 'personality 'inaudible) "\nPlum jam\n")
      (goto-char 4)
      (let* ((voice-lock-mode t) (hide-lines-reverse-prefix nil)
             (emacsvox-speak-messages nil)
             (keys (lambda () (interactive) (execute-kbd-macro (kbd "C-c z R e d RET"))))
             (out (emacsvox-test--command-output keys))
             (wire (car out)))
        (should (= (point) 4))
        (should (invisible-p (point)))
        (redisplay t)
        (let ((xy (posn-x-y (posn-at-point))))
          (should (= 12 (posn-point (posn-at-x-y (car xy) (cdr xy) (selected-window))))))
        (emacsvox-test--check-live-only out "Lemon")
        (should (< (emacsvox-test--hide-lines-button wire) (string-search "Lemon" wire)))
        (should-not (string-match-p "wedges\\|apples" wire))
        (should-not (string-search "/button." (car (emacsvox-test--command-output keys))))
        (let ((again (car (emacsvox-test--command-output 'hide-lines '(16)))))
          (should (< (emacsvox-test--hide-lines-button again) (string-search "apples" again))))
        (let ((filtered (car (emacsvox-test--command-output
                              (lambda () (interactive)
                                (execute-kbd-macro (kbd "C-u C-c z P l u m RET")))))))
          (should (< (emacsvox-test--hide-lines-button filtered) (string-search "jam" filtered)))
          (should-not (string-match-p "Lemon\\|apples" filtered)))))))

(ert-deftest emacsvox-hide-lines-overlapping-filters ()
  "Ignore a new overlay covering only lines already hidden."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Apple\nPear\nPlum\n")
      (goto-char 1)
      (hide-lines-matching "^P")
      (minibuffer-with-setup-hook
          (lambda () (insert "Apple") (setq unread-command-events '(13)))
        (let ((wire (car (emacsvox-test--command-output 'hide-lines-not-matching))))
          (should-not (string-search "/button." wire))))
      (minibuffer-with-setup-hook
          (lambda () (insert "Apple") (setq unread-command-events '(13)))
        (let ((wire (car (emacsvox-test--command-output 'hide-lines-matching))))
          (emacsvox-test--hide-lines-button wire)
          (should-not (string-match-p "Pear\\|Plum" wire)))))))

(provide 'emacsvox-hide-lines-tests)
;;; emacsvox-hide-lines-tests.el ends here
