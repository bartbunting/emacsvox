;;; emacsvox-tempo-tests.el --- Tempo advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'tempo)
(load
 (expand-file-name "../lisp/integrations/emacsvox-tempo.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-tempo-advice-is-directly-registered ()
  (dolist (target '(tempo-forward-mark tempo-backward-mark))
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-tempo-defers-html-helper-advice ()
  (should
   (fboundp 'emacsvox--advice-html-helper-smart-insert-item-after))
  (unless (featurep 'html-helper-mode)
    (should-not (fboundp 'html-helper-smart-insert-item))))

(ert-deftest emacsvox-tempo-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'tempo-backward-mark) events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-tempo-forward-mark-after)
      (emacsvox--advice-tempo-backward-mark-after)
      (emacsvox--advice-html-helper-smart-insert-item-after))
    (should (equal events '(line)))))

(defvar emacsvox-tempo-test-template)

(ert-deftest emacsvox-tempo-protects-prompt-history-and-repeated-answers ()
  "Keep only speech marks on a pasted answer, including its named reuse."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local voice-lock-mode t)
      (let* ((emacsvox-tempo-test-template '("fruit " (p "Name: " fruit) " and " (s fruit)))
             (tempo-interactive t) (minibuffer-history nil)
             (interprogram-paste-function nil) (interprogram-cut-function nil)
             (kill-ring (list (concat "Red" (propertize "Pears" 'secret t 'face 'bold)
                                      (propertize "Mute" 'personality 'inaudible))))
             (kill-ring-yank-pointer kill-ring)
             (unread-command-events (listify-key-sequence (kbd "C-y RET"))))
        (emacsvox-test--command-output
         (lambda () (interactive) (tempo-insert-template 'emacsvox-tempo-test-template nil)))
        (should (equal (buffer-string) "fruit RedPearsMute and RedPearsMute"))
        (should-not (get-text-property 10 'face))
        (should (equal (emacsvox-aural--feedback-copy (car minibuffer-history))
                       "Red hidden password Mute"))
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
          (emacsvox-test--check-live-only out "Pears")
          (should (= 3 (length (split-string (car out) "Pears"))))
          (should-not (string-search "Mute" (car out))))))))

(ert-deftest emacsvox-tempo-tag-choices-retain-just-the-typed-marks ()
  "Preserve a marked prefix in the partial result and list of alternatives."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let ((old (get-buffer "*Completions*"))
          (tempo-tags '(("PearsMuteGold" . gold) ("PearsMuteRed" . red)))
          (tempo-show-completion-buffer t) (tempo-leave-completion-buffer t))
      (when old (with-current-buffer old (rename-buffer " *saved completions*" t)))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local voice-lock-mode t)
            (insert "PearsMu")
            (overlay-put (make-overlay 1 6) 'secret t)
            (put-text-property 6 8 'personality 'inaudible)
            (emacsvox-test--command-output 'tempo-complete-tag)
            (should (equal (buffer-string) "PearsMute"))
            (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
              (emacsvox-test--check-live-only out "Pears")
              (should-not (string-search "Mu" (car out)))
              (should (string-search "te" (car out))))
            (with-current-buffer "*Completions*"
              (let ((saved (emacsvox-aural--feedback-copy (buffer-string))))
                (should-not (string-search "Pears" saved))
                (should (string-search "MuteGold" saved))
                (should (string-search "MuteRed" saved))))
            (should-not (object-intervals (caar tempo-tags))))
        (when-let* ((choices (get-buffer "*Completions*"))) (kill-buffer choices))
        (when old (with-current-buffer old (rename-buffer "*Completions*")))))))

(ert-deftest emacsvox-tempo-empty-expansion-leaves-the-following-word-alone ()
  (require 'emacsvox-test-speech)
  (dolist (cmd '(tempo-expand-if-complete tempo-complete-tag))
    (with-temp-buffer
      (let ((tempo-tags '(("Pears" . emacsvox-tempo-test-template)))
            (emacsvox-tempo-test-template nil))
        (insert (propertize "Pears" 'secret t) "Pears")
        (goto-char 6)
        (emacsvox-test--command-output cmd)
        (should (equal (buffer-string) "Pears"))
        (should-not (emacsvox-aural--marked-string-p (buffer-string)))))))

(provide 'emacsvox-tempo-tests)
