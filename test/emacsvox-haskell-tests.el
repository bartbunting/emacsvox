;;; emacsvox-haskell-tests.el --- Haskell advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(mapc #'require '(haskell-mode haskell-cabal haskell-indentation
                  haskell-commands haskell-navigate-imports haskell))
(load (expand-file-name "../lisp/integrations/emacsvox-haskell.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-haskell-advice-is-current-and-direct ()
  "Current Haskell targets use native advice directly."
  (dolist (entry emacsvox-haskell--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-haskell-cabal-follows-the-actual-section ()
  "Leave a missing section's message intact and skip movement at a boundary."
  (with-temp-buffer
    (haskell-cabal-mode)
    (insert "name: baskets\nversion: 1\n\nlibrary\n  exposed-modules: Pears\n")
    (goto-char 1)
    (let ((emacsvox-speak-messages t) (inhibit-message nil))
      (should-not (cadr (emacsvox-test--command-output 'haskell-cabal-previous-section)))
      (let ((out (emacsvox-test--command-output 'haskell-cabal-goto-library-section)))
        (should (looking-at "library"))
        (should (string-search "library" (car out)))
        (should (= 1 (length (cadr out)))))
      (should-not (cadr (emacsvox-test--command-output 'haskell-cabal-section-end)))
      (let ((wire (car (emacsvox-test--command-output 'haskell-cabal-goto-benchmark-section))))
        (should-not (string-search "large-movement" wire))
        (should-not (string-search "library" wire))
        (when (display-graphic-p) (should (string-search "benchmark" wire)))))))

(ert-deftest emacsvox-haskell-import-navigation-and-return ()
  "Follow the import and the return to the previous source line."
  (with-temp-buffer
    (haskell-mode)
    (insert "module Garden where\n\nimport Pears\n\napple x = x + 1\n")
    (goto-char 1) (search-forward "Pears")
    (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
    (forward-line 2)
    (let ((here (point)) (haskell-navigate-imports-start-point nil))
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output 'haskell-navigate-imports) "Pears")
      (should (string-search
               "apple" (car (emacsvox-test--command-output 'haskell-navigate-imports '(4)))))
      (should (= (point) here))
      (should-not (cadr (emacsvox-test--command-output 'haskell-navigate-imports-return))))))

(ert-deftest emacsvox-haskell-tag-fallback-reports-one-destination ()
  "Follow the nested interactive tag lookup even at the same offset."
  (save-window-excursion
    (with-temp-buffer
      (insert "fruit = Pears 2\n")
      (goto-char 1)
      (let ((dest (current-buffer)) (folder (make-temp-file "haskell-tags-" t)))
        (unwind-protect
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (haskell-mode)
              (insert "fruit")
              (goto-char 1)
              (cl-letf (((symbol-function 'haskell-session-maybe) #'ignore)
                        ((symbol-function 'haskell-ident-at-point) (lambda () "fruit"))
                        ((symbol-function 'haskell-cabal--find-tags-dir) #'ignore))
                (should-not (cadr (emacsvox-test--command-output
                                   'haskell-mode-jump-to-def-or-tag)))
                (with-temp-file (expand-file-name "TAGS" folder))
                (cl-letf (((symbol-function 'haskell-cabal--find-tags-dir)
                           (lambda () (file-name-as-directory folder)))
                          ((symbol-function 'xref-find-definitions)
                           (lambda (_) (switch-to-buffer dest))))
                  (let ((out (emacsvox-test--command-output 'haskell-mode-jump-to-def-or-tag)))
                    (should (eq (current-buffer) dest))
                    (should (string-search "Pears" (car out)))
                    (should (= 1 (length (cadr out))))))))
          (delete-directory folder t))))))

(ert-deftest emacsvox-haskell-imports-retain-marks-and-mutes ()
  "Carry marks through padding, sorting and the combined import command."
  (dolist (cmd '(haskell-align-imports haskell-sort-imports haskell-mode-format-imports))
    (with-temp-buffer
      (haskell-mode)
      (setq-local voice-lock-mode t)
      (insert "module Garden where\n\nimport Pears\nimport qualified Data.List as List\n"
              "import Mute\nimport Apple (peel,\n              Peach)\n\napple x = x + 1\n")
      (goto-char 1)
      (search-forward "Pears")
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (search-forward "Mute")
      (put-text-property (- (point) 4) (point) 'personality 'inaudible)
      (search-forward "Peach")
      (put-text-property (- (point) 5) (point) 'secret t)
      (goto-char 1) (search-forward "import")
      (let ((emacsvox-show-point nil))
        (dotimes (_ 2)
          (let ((out (emacsvox-test--command-output cmd)))
            (when (string-search "Pears" (car out))
              (emacsvox-test--check-live-only out "Pears")))
          (save-excursion
            (goto-char 1)
            (unless (eq cmd 'haskell-align-imports)
              (should (search-forward "\n\nimport Apple" nil t)))
            (unless (eq cmd 'haskell-sort-imports)
              (should (re-search-forward "^import   +Pears$" nil t)))
            (dolist (word '("Pears" "Peach" "Mute"))
              (goto-char 1)
              (search-forward word)
              (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
                (if (equal word "Mute")
                    (progn
                      (should (string-search "import" (car out)))
                      (should-not (string-search word (car out))))
                  (emacsvox-test--check-live-only out word))))))))))

(ert-deftest emacsvox-haskell-merged-imports-use-both-copies ()
  "When duplicates collapse, marks from either copy still apply."
  (dolist (index '(1 2))
    (with-temp-buffer
      (haskell-mode)
      ;; Haskell Mode rewrites only a group that needs sorting after deduplication.
      (insert "module Garden where\n\nimport Pears\nimport Zulu\nimport Pears\n\nfruit = 1\n")
      (goto-char 1)
      (search-forward "Pears" nil nil index)
      (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
      (haskell-sort-imports)
      (goto-char 1)
      (search-forward "import Pears")
      (should (looking-at "\nimport Zulu"))
      (should-not (search-forward "Pears" nil t))
      (emacsvox-test--check-live-only
       (emacsvox-test--command-output 'emacsvox-speak-line) "Pears"))))

(ert-deftest emacsvox-haskell-distinct-lines-keep-separate-marks ()
  "Padding two identical imports must not mark the other copy."
  (with-temp-buffer
    (haskell-mode)
    (insert "import Pears\nimport qualified Data.List as List\nimport Pears\n\nfruit = 1\n")
    (goto-char 1)
    (search-forward "Pears")
    (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
    (haskell-align-imports)
    (goto-char 1)
    (search-forward "Pears")
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output 'emacsvox-speak-line) "Pears")
    (search-forward "Pears")
    (should-not (emacsvox-aural--password-at-p (1- (point))))))

(ert-deftest emacsvox-haskell-electric-keys-respect-typing-echo ()
  "Echo punctuation once and stay quiet with a zero count."
  (with-temp-buffer
    (haskell-mode)
    (let ((post-self-insert-hook '(emacsvox-post-self-insert-hook))
          (emacsvox-word-echo nil) (electric-indent-mode nil) (electric-pair-mode nil))
      (dolist (event '(?, ?\; ?\) ?\] ?\}))
        (let ((last-input-event event) (last-command-event event)
              (cmd (key-binding (vector event))))
          (should (eq cmd 'haskell-indentation-common-electric-command))
          (dolist (emacsvox-character-echo '(nil t))
            (erase-buffer)
            (insert "Apple ")
            (dolist (count '(1 0 2))
              (let* ((before (point))
                     (out (emacsvox-test--command-output cmd count)))
                (should (= (point) (+ before count)))
                (should-not (string-search "Apple" (car out)))
                (should (= (length (cadr out))
                           (if (and (not noninteractive) emacsvox-character-echo
                                    (> count 0))
                               1 0)))))))))))

(ert-deftest emacsvox-haskell-edit-feedback-requires-a-result ()
  "Skip empty edits and repeated alignment.  Report real changes once."
  (with-temp-buffer
    (haskell-mode)
    (insert "apple = 1\n")
    (goto-char 1)
    (dolist (cmd '(haskell-indentation-indent-line haskell-indentation-indent-backwards
                   haskell-auto-insert-module-template haskell-align-imports))
      (should-not (cadr (emacsvox-test--command-output cmd))))
    (insert "import Pears\nimport qualified Data.List as List\n\n")
    (goto-char 1)
    (let ((out (emacsvox-test--command-output 'haskell-align-imports)))
      (should (string-search "Pears" (car out)))
      (should (string-search "task-done" (car out)))
      (should (= 1 (length (cadr out)))))
    (should-not (cadr (emacsvox-test--command-output 'haskell-align-imports)))
    (erase-buffer)
    (let ((buffer-file-name (expand-file-name "Garden.hs" temporary-file-directory))
          (haskell-auto-insert-module-format-string "module %s where\n"))
      (let ((out (emacsvox-test--command-output 'haskell-auto-insert-module-template)))
        (should (string-search "Garden" (car out)))
        (should (string-search "task-done" (car out)))
        (should (= 1 (length (cadr out))))))))

(ert-deftest emacsvox-haskell-recall-keeps-input-marks ()
  "Keep marks on history and old lines without changing the submitted expression."
  (with-temp-buffer
    (let ((haskell-interactive-prompt "ghci> ") (emacsvox-show-point nil)
          (emacsvox-speak-messages t) (inhibit-message nil) submitted)
      (haskell-interactive-mode)
      (remove-hook 'kill-buffer-hook #'haskell-interactive-kill t)
      (setq-local voice-lock-mode t
                  haskell-session (list (cons 'interactive-buffer (current-buffer))
                                        (cons 'process (list (cons 'evaluating nil)))))
      (goto-char (point-max))
      (insert "sum Pears Mute")
      (overlay-put (make-overlay (- (point) 10) (- (point) 5)) 'secret t)
      (put-text-property (- (point) 4) (point) 'personality 'inaudible)
      (cl-letf (((symbol-function 'haskell-interactive-mode-do-expr)
                 (lambda (text) (setq submitted text))))
        (emacsvox-test--command-output 'haskell-interactive-mode-return))
      (should (equal-including-properties submitted "sum Pears Mute"))
      (insert "\n42\n")
      (haskell-interactive-mode-prompt)
      (goto-char (point-max))
      (dolist (cmd '(haskell-interactive-mode-history-previous
                     haskell-interactive-mode-return haskell-interactive-copy-to-prompt))
        (unless (eq cmd 'haskell-interactive-mode-history-previous)
          (goto-char 1))
        (let ((out (emacsvox-test--command-output cmd)))
          (should (equal "sum Pears Mute" (haskell-interactive-mode-input)))
          (should (= 1 (length (cadr out))))
          (should-not (string-search "History item" (car out)))
          (dolist (result (list out (emacsvox-test--command-output 'emacsvox-speak-line)))
            (should-not (string-search "Mute" (car result)))
            (emacsvox-test--check-live-only result "Pears"))))
      (let ((out (emacsvox-test--command-output 'haskell-interactive-mode-history-next)))
        (should (equal "" (haskell-interactive-mode-input)))
        (should (string-search "ghci" (car out)))
        (should-not (string-search "Pears" (car out)))))))

(ert-deftest emacsvox-haskell-prompt-movement-and-history ()
  "Follow the actual prompt and read all lines of a recalled command."
  (with-temp-buffer
    (let ((haskell-interactive-prompt "ghci> ") (emacsvox-show-point nil))
      (haskell-interactive-mode)
      (remove-hook 'kill-buffer-hook #'haskell-interactive-kill t)
      (setq-local haskell-session (list (cons 'interactive-buffer (current-buffer))))
      (goto-char (point-max))
      (insert "apple\nGarden.hs:6:3: missing\n")
      (haskell-interactive-mode-prompt)
      (goto-char (point-max))
      (should-not (cadr (emacsvox-test--command-output 'haskell-interactive-mode-history-previous)))
      (haskell-interactive-mode-history-add "let peach = 1\n     in peach")
      (dolist (entry '((haskell-interactive-mode-history-previous "let" "in peach")
                       (haskell-interactive-mode-beginning "let")
                       (haskell-interactive-mode-prompt-previous "apple")
                       (haskell-interactive-mode-error-forward "missing")
                       (haskell-interactive-mode-prompt-next "let")))
        (let ((out (emacsvox-test--command-output (car entry))))
          (should (= 1 (length (cadr out))))
          (dolist (word (cdr entry))
            (should (string-search word (car out))))))
      (should-not (cadr (emacsvox-test--command-output 'haskell-interactive-mode-prompt-next)))
      (should-not (cadr (emacsvox-test--command-output 'haskell-interactive-mode-bol)))
      (goto-char (point-max))
      (let ((last-command-event 32) (last-input-event 32)
            (post-self-insert-hook '(emacsvox-post-self-insert-hook))
            (emacsvox-character-echo t) (emacsvox-word-echo nil))
        (insert " ")
        (should-not (cadr (emacsvox-test--command-output 'haskell-interactive-mode-space 0)))))))

(provide 'emacsvox-haskell-tests)
;;; emacsvox-haskell-tests.el ends here
