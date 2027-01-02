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
    (should (commandp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-tempo-defers-html-helper-advice ()
  (should
   (fboundp 'emacsvox--advice-html-helper-smart-insert-item-after))
  (unless (featurep 'html-helper-mode)
    (should-not (fboundp 'html-helper-smart-insert-item))))

(ert-deftest emacsvox-tempo-feedback-is-target-aware ()
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (insert "First line\nLast line\n")
    (setq tempo-marks (list (copy-marker 1) (copy-marker 12)))
    (goto-char 1)
    (let ((out (emacsvox-test--command-output
                (lambda () (interactive)
                  (tempo-forward-mark)
                  (emacsvox--advice-html-helper-smart-insert-item-after)))))
      (should (= 12 (point)))
      (should-not (cadr out)))
    (let ((out (emacsvox-test--command-output 'tempo-backward-mark)))
      (should (= 1 (point)))
      (should (= 1 (length (cadr out))))
      (should (string-search "line" (car out))))
    (should-not (cadr (emacsvox-test--command-output 'tempo-backward-mark)))
    (setq tempo-marks nil)
    (should-not (cadr (emacsvox-test--command-output 'tempo-forward-mark)))))

(defvar emacsvox-tempo-test-template)
(defvar tempo-template-emacsvox-test)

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

(ert-deftest emacsvox-tempo-reads-the-first-mark-once ()
  "Check direct, exact and completed insertions of a real template."
  (require 'emacsvox-test-speech)
  (let ((tempo-tags nil) (tempo-show-completion-buffer nil)
        (tempo-template-emacsvox-test nil))
    (cl-letf (((symbol-function 'tempo-template-emacsvox-test) nil))
      (let ((template (tempo-define-template
                       "emacsvox-test" (list "fruit " (propertize "Pears" 'secret t)
                                             " " 'p "field" 'n "second " 'p "field")
                       "fruit")))
        (dolist (command (list template 'tempo-expand-if-complete 'tempo-complete-tag))
          (with-temp-buffer
            (unless (eq command template) (insert (if (eq command 'tempo-complete-tag) "fr" "fruit")))
            (let* ((out (emacsvox-test--command-output command))
                   (plan (car (cadr out)))
                   (context (emacsvox-aural-concrete-plan-context plan)))
              (should (= (point) 13))
              (should (= 1 (length (cadr out))))
              (should (eq 'tempo (plist-get context :module)))
              (should (eq 'edit (plist-get context :occasion)))
              (should (= 2 (length (split-string (car out) "/select-object\\."))))
              (should-not (string-search "second" (car out)))
              (emacsvox-test--check-live-only out "Pears"))
            (let* ((out (emacsvox-test--command-output 'tempo-forward-mark))
                   (context (emacsvox-aural-concrete-plan-context (car (cadr out)))))
              (should (eq 'navigation (plist-get context :occasion)))
              (should (string-search "second" (car out)))
              (should-not (string-search "Pears" (car out))))))))))

(ert-deftest emacsvox-tempo-tag-reports-only-a-real-completion ()
  (require 'emacsvox-test-speech)
  (let ((tempo-tags '(("fruitapple" . apple) ("fruitpear" . pear)))
        (tempo-show-completion-buffer nil))
    (with-temp-buffer
      (insert "fr")
      (let ((out (emacsvox-test--command-output 'tempo-complete-tag)))
        (should (equal "fruit" (buffer-string)))
        (should (string-search "/complete." (car out)))
        (should (string-search "fruit" (car out))))
      (should-not (cadr (emacsvox-test--command-output 'tempo-complete-tag)))
      (insert "x")
      (dolist (command '(tempo-complete-tag tempo-expand-if-complete))
        (should-not (cadr (emacsvox-test--command-output command)))))))

(provide 'emacsvox-tempo-tests)
