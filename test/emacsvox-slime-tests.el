;;; emacsvox-slime-tests.el --- Slime advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'slime)
(slime-setup '(slime-fancy slime-asdf))
(load (expand-file-name "../lisp/integrations/emacsvox-slime.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-slime-advice-is-current-and-direct ()
  "Current Slime targets use native advice directly."
  (dolist (entry emacsvox-slime--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-slime-completion-calls-original-once ()
  "Slime completion advice preserves the result and calls once."
  (with-temp-buffer
    (insert "cl")
    (let ((ems--interactive-fn-name 'slime-complete-symbol)
          (calls 0))
      (cl-letf (((symbol-function 'tts-speak) #'ignore)
                ((symbol-function 'emacsvox-speak-completions-if-available)
                 #'ignore))
        (should
         (eq 'completed
             (emacsvox--advice-slime-complete-symbol-around
              (lambda ()
                (cl-incf calls)
                (insert "ear")
                'completed))))
        (should (= calls 1))))))

(defun emacsvox-test--slime-repl ()
  "Set up SLIME with one earlier prompt and no connection or saved history."
  (let ((slime-repl-history-file nil)) (slime-repl-mode))
  (slime-reset-repl-markers)
  (cl-letf (((symbol-function 'slime-lisp-package-prompt-string) (lambda () "FRUIT")))
    (slime-repl-insert-prompt)
    (insert (propertize "(old Peach)\n" 'slime-repl-old-input 1) "32\n")
    (slime-mark-input-start)
    (slime-mark-output-start)
    (slime-repl-insert-prompt))
  (setq-local voice-lock-mode t))

(ert-deftest emacsvox-slime-history-protects-multiline-matches ()
  "Keep speech marks through prefix matching, including replacement from mark."
  (dolist (prefix '(nil (4)))
    (with-temp-buffer
      (emacsvox-test--slime-repl)
      (let* ((search "Pears. +Mute")
             (slime-repl-input-history (list (concat search "\nApple")
                                             (concat search "\nOrange")))
             (slime-repl-history-pattern nil) (slime-repl-input-history-position -1)
             (slime-repl-wrap-history nil) (last-command nil)
             (slime-repl-history-use-mark nil)
             (emacsvox-speak-messages t) (inhibit-message nil))
        (when prefix (insert "Kept ") (set-mark (point)))
        (let ((from (point)))
          (insert "Pears. +" (propertize "Mute" 'personality 'inaudible))
          (overlay-put (make-overlay from (+ from 5)) 'secret t))
        (dolist (suffix '("Apple" "Orange"))
          (let ((out (emacsvox-test--command-output #'slime-repl-previous-input prefix)))
            (should (equal (slime-repl-current-input)
                           (concat (when prefix "Kept ") search "\n" suffix)))
            (should (equal slime-repl-history-pattern (concat "^" (regexp-quote search))))
            (should (string-search suffix (nth 2 out)))
            (should (string-search "large-movement" (car out)))
            (should-not (string-search "History item" (car out)))
            (should-not (string-search "Mute" (car out)))
            (emacsvox-test--check-live-only out "Pears")
            (setq last-command 'slime-repl-history-replace)))
        (let ((out (emacsvox-test--command-output #'slime-repl-previous-input prefix)))
          (should-not (string-search "large-movement" (car out)))
          (should-not (string-search "Orange" (car out)))
          (when (display-graphic-p)
            (should (string-search "Beginning of history" (car out)))
            (should-not (string-search "Pears" (prin1-to-string (cdr out))))
            (should-not (string-search "Mute" (car out)))))))))

(provide 'emacsvox-slime-tests)
;;; emacsvox-slime-tests.el ends here
