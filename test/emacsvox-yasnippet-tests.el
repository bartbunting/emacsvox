;;; emacsvox-yasnippet-tests.el --- Yasnippet advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'yasnippet)
(load (expand-file-name "../lisp/integrations/emacsvox-yasnippet.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-yasnippet-advice-is-current-and-direct ()
  "Every Yasnippet target exists and uses native advice directly."
  (dolist (target emacsvox-yasnippet--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-yasnippet-insert-feedback-is-target-aware ()
  "Only interactive insertion gives a selection and destination."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil))
    (yas-define-snippets 'text-mode '(("veg" "Name: ${1:Carrot}" "Vegetables")))
    (dolist (direct '(t nil))
      (with-temp-buffer
        (text-mode)
        (yas-minor-mode 1)
        (let* ((command (if direct 'yas-insert-snippet
                          (lambda () (interactive) (yas-insert-snippet))))
               (wire (car (emacsvox-test--command-output command))))
          (should (equal (buffer-substring (pos-bol) (pos-eol)) "Name: Carrot"))
          (if direct
              (progn
                (should (string-search "/select-object." wire))
                (should (string-search "Carrot" wire)))
            (should-not (string-search "/select-object." wire))))))))

(ert-deftest emacsvox-yasnippet-move-speaks-one-destination ()
  "Check the actual Tab bindings, field voice and final exit."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil)
        (yas-triggers-in-field nil) (yas-use-menu nil)
        (emacsvox-aural-presentation-history-limit 6))
    (yas-define-snippets
     'text-mode '(("veg" "Name: ${1:Carrot}\nType: ${2:Orange}\nDone $0" "Vegetables")))
    (with-temp-buffer
      (text-mode)
      (setq-local voice-lock-mode t)
      (yas-minor-mode 1)
      (insert "veg")
      (dolist (step '(("TAB" "Carrot" state-change)
                      ("TAB" "Orange" navigation)
                      ("<backtab>" "Carrot" navigation)
                      ("TAB" "Orange" navigation)
                      ("TAB" "Done" navigation)))
        (pcase-let* ((`(,key ,word ,occasion) step)
                     (command (key-binding (kbd key)))
                     (out (emacsvox-test--command-output command))
                     (plans (cadr out)) (plan (car plans))
                     (facts (emacsvox-aural-concrete-plan-facts plan)))
          (ert-info ((format "%s to %s" command word))
            (should (looking-at-p (if (equal "Done" word) "$" word)))
            (should (string-search word (car out)))
            (should (= 2 (length (split-string (car out) "/select-object\\."))))
            (should (= 1 (length plans)))
            (should (eq 'yasnippet
                        (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
            (should (eq occasion (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
            (should (equal (list 'yasnippet 'position (point))
                           (emacsvox-aural-concrete-plan-object-id plan)))
            (should (memq (if (eq occasion 'state-change) 'object-changed 'focus-entered)
                          (plist-get facts :events)))
            (if (equal "Done" word)
                (should-not (eq 'field (plist-get facts :role)))
              (should (eq 'field (plist-get facts :role)))
              (should (eq 'voice-animate (get-char-property (point) 'personality)))
              (should (cl-some
                       (lambda (part)
                         (let ((c (emacsvox-aural-concrete-plan-content part)))
                           (and (eq 'animate (emacsvox-aural-concrete-content-voice-request c))
                                (string-search (substring word 1)
                                               (emacsvox-aural-concrete-content-text c)))))
                       (emacsvox-aural-presentation-record-effective-plans
                        (car (read (nth 2 out)))))))))))))

(ert-deftest emacsvox-yasnippet-no-template-does-not-claim-a-selection ()
  "Leave a failed expansion to the fallback and the native message."
  (let ((yas--tables (make-hash-table)) (yas-snippet-dirs nil)
        (yas-fallback-behavior 'return-nil)
        (emacsvox-speak-messages t) (emacsvox-last-message nil))
    (with-temp-buffer
      (text-mode)
      (yas-minor-mode 1)
      (insert "Unrelated")
      (dolist (command '(yas-expand yas-insert-snippet))
        (let ((wire (car (emacsvox-test--command-output command))))
          (should-not (string-search "/select-object." wire))
          (should-not (string-search "Unrelated" wire))
          ;; In batch there is no echo area for automatic message speech.
          (when (and (not noninteractive) (eq command 'yas-insert-snippet))
            (should (string-search "No snippets" wire)))))
      ;; A fallback can edit the buffer and return a non-nil value.
      (let* ((yas-fallback-behavior '(apply insert " text"))
             (wire (car (emacsvox-test--command-output 'yas-expand))))
        (should (equal (buffer-string) "Unrelated text"))
        (should-not (string-search "/select-object." wire))))))

(ert-deftest emacsvox-yasnippet-expansion-without-fields-is-an-edit ()
  "A plain snippet has no active field after expansion."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil))
    (yas-define-snippets 'text-mode '(("veg" "Carrot" "Vegetables")))
    (with-temp-buffer
      (text-mode)
      (yas-minor-mode 1)
      (insert "veg")
      (let* ((out (emacsvox-test--command-output 'yas-expand))
             (plan (car (cadr out))))
        ;; The point voice can put the final letter in its own speech run.
        (should
         (equal "Carrot"
                (mapconcat
                 (lambda (part)
                   (emacsvox-aural-concrete-content-text
                    (emacsvox-aural-concrete-plan-content part)))
                 (emacsvox-aural-presentation-record-effective-plans
                  (car (read (nth 2 out)))) "")))
        (should (string-search "/select-object." (car out)))
        (should (eq 'edit (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)))
        (should-not (eq 'field (plist-get (emacsvox-aural-concrete-plan-facts plan) :role)))))))

(ert-deftest emacsvox-yasnippet-selection-keeps-speech-marks ()
  "Wrapped and transformed selections keep their marks on each copy."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (yas-indent-line 'fixed) (transient-mark-mode t))
    (pcase-dolist
        (`(,wrap ,snippet ,expected)
         '((t "Wrap [ $0 ]" "Wrap [ R$\"PearsMute ]")
           (nil "Two `(yas-selected-text)` and `(upcase yas-selected-text)`"
                "Two R$\"PearsMute and R$\"PEARSMUTE")
           (nil "Print `(format \"%S\" yas-selected-text)` `(yas-escape-text yas-selected-text)`"
                "Print \"R$\\\"PearsMute\" R\\$\"PearsMute")
           (nil "Same `(concat yas-selected-text yas-selected-text)`"
                "Same R$\"PearsMuteR$\"PearsMute")
           (nil "Literal R\\$\"PearsMute" "Literal R$\"PearsMute")))
      (let ((yas-wrap-around-region wrap))
        (yas-define-snippets 'text-mode (list (list "veg" snippet "Vegetables")))
        (with-temp-buffer
          (text-mode)
          (setq-local voice-lock-mode t)
          (yas-minor-mode 1)
          (insert "R$\"PearsMute")
          (overlay-put (make-overlay 4 9) 'secret t)
          (put-text-property 9 13 'personality 'inaudible)
          (goto-char 1)
          (push-mark 13 t t)
          (let ((out (emacsvox-test--command-output 'yas-insert-snippet)))
            (should (equal expected (buffer-string)))
            (if (string-prefix-p "Literal" expected)
                (progn
                  (should (string-search "Pears" (nth 2 out)))
                  (should (string-search "Mute" (car out))))
              (emacsvox-test--check-live-only out "Pears")
              (when (string-search "PEARS" expected)
                (emacsvox-test--check-live-only out "PEARS"))
              (should-not (string-search "MUTE" (upcase (car out)))))))))))

(ert-deftest emacsvox-yasnippet-linked-fields-keep-pasted-marks ()
  "The next line can contain both plain and uppercase mirrors of a paste."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (select-enable-clipboard nil) (select-enable-primary nil)
        kill-ring kill-ring-yank-pointer)
    (kill-new (concat "Red" (propertize "Pears" 'secret t)
                      (propertize "Mute" 'personality 'inaudible)))
    (yas-define-snippets
     'text-mode
     '(("veg" "Name: ${1:Carrot}\nNext: ${2:Colour} $1 ${1:$(upcase yas-text)} $0" "Vegetables")))
    (with-temp-buffer
      (text-mode)
      (setq-local voice-lock-mode t)
      (yas-minor-mode 1)
      (insert "veg")
      (emacsvox-test--command-output 'yas-expand)
      (emacsvox-test--command-output 'yank)
      (let ((out (emacsvox-test--command-output 'yas-next-field)))
        (should (equal (buffer-string) "Name: RedPearsMute\nNext: Colour RedPearsMute REDPEARSMUTE "))
        (emacsvox-test--check-live-only out "Pears")
        (emacsvox-test--check-live-only out "PEARS")
        (should-not (string-search "MUTE" (upcase (car out))))))))

(ert-deftest emacsvox-yasnippet-new-snippet-keeps-selection-marks ()
  "Carry the selection to the new template without changing the source."
  (let ((yas-new-snippet-buffer-name (generate-new-buffer-name " *test-snippet*"))
        (yas-new-snippet-default "New `(yas-escape-text yas-selected-text)`")
        (yas-snippet-dirs nil) (yas-use-menu nil)
        (transient-mark-mode t))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (text-mode)
            (insert "R\\dPears")
            (overlay-put (make-overlay 4 9) 'secret t)
            (push-mark 1 t t)
            (save-current-buffer
              (emacsvox-test--command-output 'yas-new-snippet)
              (should (equal (buffer-name) yas-new-snippet-buffer-name))
              (should (equal (buffer-string) "New R\\\\dPears"))
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output 'emacsvox-speak-line) "Pears"))
            (should (equal (buffer-string) "R\\dPears")))
        (when-let* ((buffer (get-buffer yas-new-snippet-buffer-name)))
          (kill-buffer buffer))))))

(ert-deftest emacsvox-yasnippet-triggers-and-exits ()
  "Direct triggers, snippet bindings and exit commands give one destination."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (emacsvox-speak-messages nil))
    (yas-define-snippets
     'text-mode
     (list (list "veg" "Name: ${1:Carrot}\nDone $0" "Vegetables"
                 nil nil nil nil (kbd "C-c v"))))
    (save-window-excursion
      (dolist (key '(nil t))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (text-mode)
          (yas-minor-mode 1)
          (unless key (insert "veg"))
          (let* ((command (if key (lambda () (interactive) (execute-kbd-macro (kbd "C-c v")))
                            'yas-expand-from-trigger-key))
                 (out (emacsvox-test--command-output command)))
            (should (looking-at-p "Carrot"))
            (should (= 1 (length (cadr out))))
            (should (string-search "Carrot" (car out))))
          (let ((out (emacsvox-test--command-output
                      (if key 'yas-exit-all-snippets 'yas-exit-snippet))))
            (should (eobp))
            (should (= 1 (length (cadr out))))
            (should (string-search "Done" (car out))))
          (should-not (cadr (emacsvox-test--command-output 'yas-exit-all-snippets))))))))

(ert-deftest emacsvox-yasnippet-clear-and-skip ()
  "Read the cleared field once or the next field if point moves."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (emacsvox-speak-messages nil))
    (yas-define-snippets
     'text-mode '(("veg" "Name: ${1:Carrot} $1\nType: ${2:Orange}\nDone $0" "Vegetables")))
    (save-window-excursion
      (dolist (key '("DEL" "C-d"))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (text-mode)
          (yas-minor-mode 1)
          (insert "veg")
          (emacsvox-test--command-output 'yas-expand)
          (overlay-put (make-overlay (point) (+ (point) 6)) 'secret t)
          (let ((out (emacsvox-test--command-output
                      (lambda () (interactive) (execute-kbd-macro (kbd key))))))
            (should (equal (buffer-string) "Name:  \nType: Orange\nDone "))
            (should (= 1 (length (cadr out))))
            (if (equal key "C-d")
                (progn
                  (should (looking-at-p "Orange"))
                  (should (string-search "Orange" (car out)))
                  (should-not (string-search "Carrot" (car out))))
              (emacsvox-test--check-live-only out "Carrot")
              (should (string-search "/delete-object." (car out)))
              (should (= 2 (length (split-string (car out) "Carrot"))))
              (should-not (cadr (emacsvox-test--command-output 'yas-clear-field))))))))))

(ert-deftest emacsvox-yasnippet-empty-and-lisp-expansions ()
  "Starting an expansion does not guarantee an interactive change."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (emacsvox-speak-messages nil))
    (yas-define-snippets 'text-mode '(("veg" "" "Empty")))
    (with-temp-buffer
      (text-mode)
      (yas-minor-mode 1)
      (insert "veg")
      (should-not (cadr (emacsvox-test--command-output 'yas-insert-snippet)))
      (should (equal "veg" (buffer-string)))
      (should-not (cadr (emacsvox-test--command-output
                         (lambda () (interactive) (yas-expand)))))
      (should (bobp)))))

(ert-deftest emacsvox-yasnippet-editor-protects-loaded-and-test-copies ()
  "Check the template body, its trial buffer name and both snippet tables."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (yas-verbosity 3) (yas-indent-line 'fixed)
        (emacsvox-speak-messages nil)
        (trial "*testing snippet: RedPears*")
        (tables '("*YASnippet Tables*" "*YASnippet Tables by NAMEHASH*")))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (snippet-mode)
            (setq-local yas--guessed-modes '(text-mode))
            (insert "# name: RedPears\n# key: Peach\n# --\nName: ${1:Carrot} RedMelonMute")
            (goto-char (point-min))
            (dolist (word '("Pears" "Peach" "Melon"))
              (search-forward word)
              (overlay-put (make-overlay (- (point) 5) (point)) 'secret t))
            (put-text-property (point) (point-max) 'personality 'inaudible)
            (yas-load-snippet-buffer 'text-mode t)
            (with-current-buffer (messages-buffer)
              (save-excursion
                (goto-char (point-max))
                (search-backward "RedPears")
                (should-not (string-search
                             "Pears" (emacsvox-aural--feedback-copy
                                      (emacsvox-aural-source-substring (pos-bol) (pos-eol)))))))
            (save-current-buffer
              (emacsvox-test--command-output 'yas-tryout-snippet)
              (setq-local voice-lock-mode t)
              (should (equal (buffer-name) trial))
              (emacsvox-test--check-live-only
               (emacsvox-test--command-output 'emacsvox-speak-mode-line) "Pears")
              (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
                (emacsvox-test--check-live-only out "Melon")
                (should-not (string-search "Mute" (car out)))
                (should-not (string-search "Pears" (prin1-to-string (cdr out))))))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (text-mode)
              (setq-local voice-lock-mode t)
              (yas-minor-mode 1)
              (let ((out (emacsvox-test--command-output 'yas-insert-snippet)))
                (should (equal "Name: Carrot RedMelonMute" (buffer-string)))
                (emacsvox-test--check-live-only out "Melon")
                (should-not (string-search "Mute" (car out))))
              (yas-define-snippets 'text-mode '(("Peach" "Other" "Another Name")))
              (yas-describe-tables)
              (yas-describe-table-by-namehash)
              (dolist (table tables)
                (with-current-buffer table
                  (goto-char (point-min))
                  (search-forward "RedPears")
                  (beginning-of-line)
                  (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
                    (emacsvox-test--check-live-only out "Pears")
                    (emacsvox-test--check-live-only out "Peach"))))))
        (dolist (name (cons trial tables))
          (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))))

(ert-deftest emacsvox-yasnippet-window-destinations ()
  "Check visits, field entry, displayed tables and a suppressed display."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (yas-prompt-functions '(yas-no-prompt)) (yas-verbosity 0)
        (yas-new-snippet-buffer-name " *test-yas-new*")
        (yas-new-snippet-default "New: ${1:Template}")
        (emacsvox-speak-messages nil))
    (yas-define-snippets 'text-mode '(("veg" "Name: ${1:Carrot}" "Test Vegetables")))
    (save-window-excursion
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (text-mode)
            (yas-minor-mode 1)
            (dolist (command '(yas-describe-tables yas-describe-table-by-namehash))
              (let ((source (current-buffer))
                    (out (emacsvox-test--command-output command)))
                (should (eq (window-buffer) source))
                (should (string-search "/open-object." (car out))))
              (let ((display-buffer-alist '(("YASnippet Tables" display-buffer-no-window
                                            (allow-no-window . t)))))
                (should-not (string-search
                             "/open-object." (car (emacsvox-test--command-output command))))))
            (let ((out (emacsvox-test--command-output 'yas-visit-snippet-file)))
              (should (derived-mode-p 'snippet-mode))
              (should (string-search "Vegetables" (car out))))
            (setq-local yas--guessed-modes '(text-mode))
            (let ((out (emacsvox-test--command-output 'yas-tryout-snippet)))
              (should (looking-at-p "Carrot"))
              (should (string-search "Carrot" (car out)))
              (should (= 1 (length (cadr out)))))
            (let ((out (emacsvox-test--command-output 'yas-new-snippet)))
              (should (looking-at-p "Template"))
              (should (string-search "Template" (car out)))
              (should (= 1 (length (cadr out))))))
        (dolist (name (list yas-new-snippet-buffer-name "*Test Vegetables*"
                            "*testing snippet: Test Vegetables*" "*YASnippet Tables*"
                            "*YASnippet Tables by NAMEHASH*"))
          (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))))

(ert-deftest emacsvox-yasnippet-load-and-close ()
  "Announce the return only after the snippet window really closes."
  (let ((yas--tables (make-hash-table)) (yas--menu-table (make-hash-table))
        (yas--direct-keymaps nil) (yas-snippet-dirs nil) (yas-use-menu nil)
        (yas-verbosity 0) (emacsvox-speak-messages nil) (quit-window-kill-buffer nil))
    (save-window-excursion
      (delete-other-windows)
      (let ((home (selected-window)) (target (split-window-right)))
        (with-temp-buffer
          (set-window-buffer target (current-buffer))
          (select-window target)
          (snippet-mode)
          (insert "# name: Test Vegetables\n# key: veg\n# --\nCarrot")
          (set-buffer-modified-p nil)
          (set-window-dedicated-p target t)
          (set-window-parameter target 'quit-restore nil)
          (cl-letf (((symbol-function 'yas--read-table) (lambda () 'text-mode)))
            (set-window-parameter target 'delete-window 'ignore)
            (let ((out (emacsvox-test--command-output 'yas-load-snippet-buffer-and-close)))
              (should (eq target (selected-window)))
              (should-not (string-search "/close-object." (car out))))
            (set-window-parameter target 'delete-window nil)
            (let ((out (emacsvox-test--command-output 'yas-load-snippet-buffer-and-close)))
              (should (eq home (selected-window)))
              (should-not (window-live-p target))
              (should (string-search "/close-object." (car out))))))))))

(provide 'emacsvox-yasnippet-tests)
;;; emacsvox-yasnippet-tests.el ends here
