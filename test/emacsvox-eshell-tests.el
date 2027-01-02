;;; emacsvox-eshell-tests.el --- Eshell advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Eshell advice.

;;; Code:

(require 'ert)
(require 'eshell)
(require 'esh-mode)
(require 'em-hist)
(require 'em-prompt)
(require 'esh-arg)
(require 'em-cmpl)
(require 'em-rebind)
(require 'emacsvox-test-speech)

;; Bind EAT's state dynamically even when running without the package.
(defvar eat-terminal)
(defvar emacsvox-eat--eshell-output-owned-p)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-eshell.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--eshell-selection-after-targets
  '(eshell
    eshell-copy-old-input)
  "Eshell selection commands with direct after advice.")

(defconst emacsvox-test--eshell-editing-advice
  '((eshell-delchar-or-maybe-eof
     :around emacsvox--advice-eshell-delchar-or-maybe-eof-around)
    (eshell-delete-backward-char
     :around emacsvox--advice-eshell-delete-backward-char-around)
    (eshell-show-output
     :around emacsvox--advice-eshell-show-output-around)
    (eshell-mark-output
     :around emacsvox--advice-eshell-mark-output-around)
    (eshell-delete-output
     :around emacsvox--advice-eshell-delete-output-around)
    (eshell-kill-input
     :around emacsvox--advice-eshell-kill-input-around)
    (eshell-complete-lisp-symbol
     :around emacsvox--advice-eshell-complete-lisp-symbol-around))
  "Current Eshell editing commands and their direct advice.")

(ert-deftest emacsvox-eshell-selection-advice-is-directly-registered ()
  "Eshell selection advice uses native advice directly."
  (dolist (target emacsvox-test--eshell-selection-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eshell-history-reads-the-whole-recalled-command ()
  "Read the final match across lines, including any suffix Eshell keeps."
  (with-temp-buffer
    (emacsvox-test--eshell-output "")
    (setq-local eshell-history-ring (make-ring 4) eshell-history-index nil
                eshell-save-history-index nil voice-lock-mode t)
    (eshell-put-history (concat "echo Apple\n" (propertize "Pears" 'secret t)
                                " " (propertize "Mute" 'personality 'inaudible)))
    (eshell-put-history "echo Lime")
    (let* ((emacsvox-speak-messages t) (inhibit-message nil)
           (out (emacsvox-test--command-output 'eshell-previous-input nil 2))
           (wire (car out)))
      (should (= 1 (length (nth 1 out))))
      (should (string-search "select-object" wire))
      (should (string-search "Apple" wire))
      (emacsvox-test--check-live-only out "Pears")
      (should-not (string-match-p "Mute\\|Draft\\|Test\\|Lime\\|History item" wire)))
    (delete-region eshell-last-output-end (point-max))
    (insert "echo Trailing")
    (goto-char (+ 5 eshell-last-output-end))
    (let* ((last-command nil)
           (out (emacsvox-test--command-output 'eshell-previous-matching-input-from-input 2))
           (input (buffer-substring-no-properties eshell-last-output-end (point-max))))
      (should (= 1 (length (nth 1 out))))
      (should (string-search "Apple" (car out)))
      (emacsvox-test--check-live-only out "Pears")
      (should (eq (and (string-search "Trailing" input) t)
                  (and (string-search "Trailing" (car out)) t))))
    (let ((emacsvox-speak-messages nil))
      (should-not (nth 1 (emacsvox-test--command-output
                          (lambda () (interactive) (eshell-next-input 1))))))))

(ert-deftest emacsvox-eshell-next-history-reports-only-the-result ()
  "Announce an unavailable recall once without a paste sound or stale input."
  (with-temp-buffer
    (emacsvox-test--eshell-output "")
    (setq-local eshell-history-ring (make-ring 4) eshell-history-index nil
                eshell-save-history-index nil)
    (eshell-put-history "echo Apple\necho Lime")
    (dolist (messages '(nil t))
      (let* ((emacsvox-speak-messages messages) (inhibit-message nil)
             (out (emacsvox-test--command-output 'eshell-get-next-from-history)))
        (should (string-search "No previous history command" (car out)))
        (should-not (string-match-p "yank-object\\|Draft" (car out)))
        (should (= 1 (length (nth 1 out))))))
    (setq-local eshell-save-history-index 0)
    (let ((out (emacsvox-test--command-output 'eshell-get-next-from-history)))
      (should (= 1 (length (nth 1 out))))
      (dolist (token '("yank-object" "Apple" "Lime"))
        (should (string-search token (car out))))
      (should-not (string-match-p "Test\\|Draft" (car out))))
    (setq-local eshell-history-ring (make-ring 4))
    (should-error (emacsvox-test--command-output 'eshell-next-input))))

(ert-deftest emacsvox-eshell-copy-input-keeps-the-original-marks ()
  "Read only the copied input and leave the draft and command text alone."
  (with-temp-buffer
    (insert (propertize "Garden$ " 'field 'prompt 'rear-nonsticky t))
    (insert "echo Pears Mute\n")
    (insert (propertize "Garden$ " 'field 'prompt 'rear-nonsticky t))
    (setq-local eshell-last-output-end (point-marker) voice-lock-mode t)
    (insert "Draft")
    (goto-char (point-min))
    (search-forward "Pears")
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (put-text-property (1+ (point)) (+ 5 (point)) 'personality 'inaudible)
    (let* ((copy (emacsvox-test--command-output 'eshell-copy-old-input))
           (wire (car copy))
           (facts (emacsvox-aural-concrete-plan-facts (car (nth 1 copy)))))
      (should (equal (buffer-substring-no-properties eshell-last-output-end (point-max))
                     "echo Pears MuteDraft"))
      (should (emacsvox-aural--marked-at-p (+ eshell-last-output-end 5)))
      (should-not (emacsvox-aural--marked-at-p (point)))
      (emacsvox-test--check-live-only copy "Pears")
      (should (string-search "yank-object" wire))
      (should-not (string-match-p "Garden\\|Mute\\|Draft" wire))
      (should (eq (plist-get facts :command-input-origin) 'copied)))
    (goto-char (point-max))
    (insert "\n")
    (let ((text (buffer-string)))
      (should-not (nth 1 (emacsvox-test--command-output 'eshell-copy-old-input)))
      (should (equal text (buffer-string))))))

(ert-deftest emacsvox-eshell-resubmitted-input-keeps-its-marks ()
  "Return and Meta-Return copy the command and its marks into history."
  (save-window-excursion
    (dolist (command '(eshell-send-input eshell-queue-input))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eshell-modules-list '(eshell-prompt eshell-hist))
              (eshell-prompt-function (lambda () (copy-sequence "Test $ ")))
              (eshell-history-file-name nil)
              (tts-quiet t))
          (with-environment-variables (("HISTFILE" nil))
            (eshell-mode))
          (setq-local voice-lock-mode t)
          (let ((input "(ignore \"Pears\" \"Mute\")"))
            (insert input)
            (call-interactively 'eshell-send-input)
            (goto-char eshell-last-input-start)
            (search-forward "Pears")
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
            (search-forward "Mute")
            (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
            (let ((eshell-hist-ignoredups nil))
              (call-interactively command))
            (should (= 2 (ring-length eshell-history-ring)))
            (should (equal (eshell-get-history 0) input))
            (should (emacsvox-aural--marked-at-p (+ eshell-last-input-start 9)))
            (goto-char (point-max))
            (let ((out (emacsvox-test--command-output 'eshell-previous-input)))
              (emacsvox-test--check-live-only out "Pears")
              (should-not (string-search "Mute" (car out)))
              (should (equal input (buffer-substring-no-properties
                                    eshell-last-output-end (point-max)))))))))))

(ert-deftest emacsvox-eshell-history-search-keeps-the-draft ()
  "Restore marked and muted draft text when Eshell supports history Isearch."
  (if (not (fboundp 'eshell-history-isearch-push-state))
      (should-not (fboundp 'eshell-goto-history))
    (with-temp-buffer
      (insert (propertize "Test $ " 'field 'prompt 'rear-nonsticky t))
      (setq-local eshell-last-output-end (point-marker) voice-lock-mode t)
      (setq-local eshell-history-ring (make-ring 3) eshell-history-index nil)
      (eshell-put-history "echo Olive")
      (insert "echo Pears\nMute")
      (put-text-property (- (point) 4) (point) 'personality 'inaudible)
      (search-backward "Pears")
      (overlay-put (make-overlay (point) (match-end 0)) 'secret t)
      (goto-char (point-max))
      (let ((isearch-forward nil))
        (eshell-history-isearch-wrap))
      (should (emacsvox-aural--marked-at-p (+ eshell-last-output-end 5)))
      (should (eq 'inaudible (get-text-property (1- (point)) 'personality)))
      (let ((restore (eshell-history-isearch-push-state)))
        (eshell-previous-input 1)
        (should (equal "echo Olive" (buffer-substring-no-properties
                                    eshell-last-output-end (point-max))))
        (funcall restore nil))
      (should (equal "echo Pears\nMute" (buffer-substring-no-properties
                                        eshell-last-output-end (point-max))))
      (should (emacsvox-aural--marked-at-p (+ eshell-last-output-end 5)))
      (should (eq 'inaudible (get-text-property (1- (point)) 'personality)))
      (should (equal '("echo Olive") (ring-elements eshell-history-ring)))
      (let ((out (emacsvox-test--command-output
                  (lambda () (interactive)
                    (emacsvox-speak-region eshell-last-output-end (point-max))))))
        (emacsvox-test--check-live-only out "Pears")
        (should-not (string-search "Mute" (car out)))))))

(ert-deftest emacsvox-eshell-repeat-argument-reports-the-actual-paste ()
  "Read only the text Eshell repeats, after any paste transformation."
  (save-window-excursion
    (dolist (kind '(marked changed empty))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((eshell-modules-list '(eshell-prompt))
              (eshell-prompt-function (lambda () (copy-sequence "Test $ ")))
              (tts-quiet t))
          (eshell-mode))
        (insert "echo Pears")
        (let* ((start (point))
               (kill-ring (list "Older")) (kill-ring-yank-pointer kill-ring)
               (interprogram-cut-function nil) (interprogram-paste-function nil)
               (filter-buffer-substring-function
                (if (eq kind 'empty) (lambda (&rest _) "")
                  filter-buffer-substring-function))
               (yank-transform-functions (and (eq kind 'changed) (list #'upcase))))
          (when (eq kind 'marked)
            (overlay-put (make-overlay (- start 5) start) 'secret t))
          (let* ((out (emacsvox-test--command-output (key-binding (kbd "C-c C-y"))))
                 (text (buffer-substring-no-properties start (point))))
            (if (eq kind 'empty)
                (progn (should (string-empty-p text)) (should-not (nth 1 out)))
              (should (equal text (if (eq kind 'marked) "Pears" "PEARS")))
              (should (= 1 (length (nth 1 out))))
              (should (string-search "yank-object" (car out)))
              (should (string-search text (car out)))
              (should-not (string-match-p "echo\\|Older" (car out)))
              (when (eq kind 'marked)
                (emacsvox-test--check-live-only out "Pears")))))))))

(ert-deftest emacsvox-eshell-prompt-cues-follow-real-movement ()
  "Read the final prompt destination and stay quiet at a boundary."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dolist (text '("echo Pears\n" "echo Lime\n" ""))
        (insert (propertize "Test $ " 'field 'prompt 'rear-nonsticky t))
        (insert text))
      (setq-local eshell-last-output-end (point-marker))
      (save-excursion
        (search-backward "Pears")
        (overlay-put (make-overlay (point) (match-end 0)) 'secret t))
      (should-not (nth 1 (emacsvox-test--command-output 'eshell-next-prompt)))
      (let* ((out (emacsvox-test--command-output 'eshell-previous-prompt nil 2))
             (wire (car out)))
        (should (= 1 (length (nth 1 out))))
        (should (string-search "select-object" wire))
        (should-not (string-match-p "Test\\|Lime" wire))
        (emacsvox-test--check-live-only out "Pears"))
      (let ((out (emacsvox-test--command-output 'eshell-next-prompt 2)))
        (should (= (point) (point-max)))
        (should (= 1 (length (nth 1 out))))
        (should (string-search "Test" (car out)))
        (should-not (string-search "Lime" (car out))))
      (goto-char (point-min))
      (should-not (nth 1 (emacsvox-test--command-output 'eshell-previous-prompt))))))

(ert-deftest emacsvox-eshell-matching-input-stops-at-either-end ()
  "Search distinct command fields and leave point alone when the search fails."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dolist (text '("echo Apple\n" "echo Lime\n" "echo Pears\n" "Draft"))
        (insert (propertize "Garden$ " 'field 'prompt 'rear-nonsticky t))
        (insert text))
      (setq-local eshell-last-output-end (copy-marker (line-beginning-position)))
      (save-excursion
        (search-backward "Pears")
        (overlay-put (make-overlay (point) (match-end 0)) 'secret t))
      (pcase-dolist
          (`(,command ,from-end ,prefix ,pattern ,expected)
           '((eshell-forward-matching-input nil 1 "Missing" nil)
             (eshell-backward-matching-input t 1 "Missing" nil)
             (eshell-backward-matching-input t 1 "Garden" nil)
             (eshell-forward-matching-input nil 2 "Draft" nil)
             (eshell-backward-matching-input t 4 "echo" nil)
             (eshell-forward-matching-input t 1 "Draft" nil)
             (eshell-forward-matching-input nil 2 "echo" "Pears")
             (eshell-backward-matching-input t 3 "echo" "Apple")
             (eshell-forward-matching-input t -1 "echo" "Pears")
             (eshell-backward-matching-input nil -1 "Lime" "Lime")))
        (goto-char (if from-end (point-max) (point-min)))
        (let ((start (point)) (steps 0) (move (symbol-function 'eshell-next-prompt)))
          (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) pattern))
                    ((symbol-function 'eshell-next-prompt)
                     (lambda (n)
                       (when (> (cl-incf steps) 5) (error "Search revisited a prompt"))
                       (funcall move n))))
            (if expected
                (let ((out (emacsvox-test--command-output command prefix)))
                  (should (string-search expected (field-string)))
                  (should (length= (cadr out) 1))
                  (should (string-search expected (car out)))
                  (when (equal expected "Pears")
                    (emacsvox-test--check-live-only out expected)))
              (should (equal (should-error (emacsvox-test--command-output command prefix))
                             '(user-error "Not found")))
              (should (= start (point))))))))))

(ert-deftest emacsvox-eshell-argument-cue-travels-with-the-line ()
  "Use one movement sound for the latest argument and keep the line's marks."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((eshell-modules-list '(eshell-prompt))
            (eshell-prompt-function (lambda () (copy-sequence "Test $ ")))
            (tts-quiet t))
        (eshell-mode))
      (insert "echo Pears Apple Lime")
      (save-excursion
        (search-backward "Pears")
        (overlay-put (make-overlay (point) (match-end 0)) 'secret t))
      (let ((out (emacsvox-test--command-output 'eshell-backward-argument nil 2)))
        (should (looking-at "Apple"))
        (should (= 1 (length (nth 1 out))))
        (should (string-search "large-movement" (car out)))
        (emacsvox-test--check-live-only out "Pears"))
      (let ((out (emacsvox-test--command-output 'eshell-forward-argument)))
        (should (looking-back "Apple" (line-beginning-position)))
        (should (= 1 (length (nth 1 out))))
        (emacsvox-test--check-live-only out "Pears")))))

(ert-deftest emacsvox-eshell-insert-reference-speaks-only-the-new-argument ()
  "Read the inserted reference once, retaining marks through Eshell quoting."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((eshell-modules-list '(eshell-prompt))
            (eshell-prompt-function (lambda () (copy-sequence "Test $ ")))
            (tts-quiet t))
        (eshell-mode))
      (setq-local voice-lock-mode t)
      (let* ((name (concat "Lime " (propertize "Pears" 'secret t) " "
                           (propertize "Mute" 'personality 'inaudible)))
             (read-buffer-function (lambda (&rest _) name))
             (process (make-pipe-process :name "Olive" :noquery t)))
        (unwind-protect
            (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 3))
                      ((symbol-function 'eshell-read-process-name)
                       (lambda (&rest _) (process-name process)))
                      ((symbol-function 'read-envvar-name)
                       (lambda (&rest _) (propertize "Pears" 'secret t))))
              (dolist (target '(eshell-insert-envvar eshell-insert-process
                                eshell-insert-buffer-name eshell-insert-marker))
                (delete-region eshell-last-output-end (point-max))
                (insert "echo Apple Draft")
                (backward-char 5)
                (let* ((start (point))
                       (out (emacsvox-test--command-output target))
                       (wire (car out)))
                  (should (= 1 (length (nth 1 out))))
                  (should (string-search "select-object" wire))
                  (should-not (string-match-p "Mute\\|Test\\|Apple\\|Draft" wire))
                  (should (looking-at "Draft"))
                  (should-not (emacsvox-aural--marked-at-p (point)))
                  (if (eq target 'eshell-insert-process)
                      (should (string-search "Olive" wire))
                    (emacsvox-test--check-live-only out "Pears")
                    (save-excursion
                      (search-backward "Pears" start)
                      (should (emacsvox-aural--marked-at-p (point))))
                    (unless (eq target 'eshell-insert-envvar)
                      (should (string-search "Lime" wire))
                      (should (string-search (eshell-quote-argument name)
                                             (buffer-substring-no-properties start (point)))))))))
          (delete-process process))))))

(ert-deftest emacsvox-eshell-editing-advice-is-directly-registered ()
  "Eshell editing advice is attached directly to current targets."
  (dolist (entry emacsvox-test--eshell-editing-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-eshell-emacs31-replacement-targets-and-bindings-exist ()
  "Emacs 31 Eshell uses the current line, completion, and output commands."
  (should (fboundp 'eshell-delete-output))
  (should (eq (symbol-function 'eshell-kill-output) 'eshell-delete-output))
  (should (eq (symbol-function 'eshell-bol) 'beginning-of-line))
  (should (eq (symbol-function 'eshell-pcomplete) 'completion-at-point))
  (should-not (fboundp 'emacsvox--advice-eshell-kill-output-after))
  (with-temp-buffer
    (cl-letf (((symbol-function 'tts-speak) #'ignore)
              ((symbol-function 'emacsvox-icon) #'ignore))
      (eshell-mode))
    (should (eq (key-binding (kbd "C-a")) 'move-beginning-of-line))
    (should (eq (key-binding (kbd "TAB")) 'completion-at-point))
    (should (eq (key-binding (kbd "C-c C-o")) 'eshell-delete-output))))

(ert-deftest emacsvox-eshell-optional-toggle-targets-remain-absent ()
  "Loading Eshell support does not create optional toggle commands."
  (should-not (featurep 'eshell-toggle))
  (should-not (fboundp 'eshell-toggle))
  (should-not (fboundp 'eshell-toggle-cd)))

(defun emacsvox-test--eshell-input (text offset)
  "Set up Eshell's optional input bindings at OFFSET into TEXT."
  (insert "Test $ ")
  (setq-local eshell-last-output-end (copy-marker (point))
              eshell-foreground-command nil eshell-remap-previous-input nil
              voice-lock-mode t tts-punctuation-mode 'none)
  (insert text)
  (goto-char (+ eshell-last-output-end offset))
  (eshell-setup-input-keymap)
  (use-local-map eshell-input-keymap))

(ert-deftest emacsvox-eshell-rebound-input-deletion ()
  "Read what each input binding removes, and keep prompt text out."
  (dolist (case '(("<backspace>" "abcXYZ" 3 -1 "abcYZ" "X")
                  ("<backspace>" "abcXYZ" 3 2 "aXYZ" "bc")
                  ("<backspace>" "abcXYZ" 3 0 "abcXYZ" nil)
                  ("<backspace>" "aQb" 2 nil "ab" "Q" secret)
                  ("<backspace>" "aQb" 2 nil "ab" "Deleted hidden text" fold)
                  ("<backspace>" "aQb" 2 nil "ab" muted mute)
                  ("C-d" "abcXYZ" 3 -1 "abXYZ" "c")
                  ("C-d" "abcXYZ" 3 2 "abcZ" "XY")
                  ("C-d" "abcXYZ" 3 0 "abcXYZ" nil)
                  ("C-d" "aQb" 1 nil "ab" "Q" secret)
                  ("C-d" "aQb" 1 nil "ab" "Deleted hidden text" fold)
                  ("C-d" "aQb" 1 nil "ab" muted mute)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (emacsvox-test--eshell-input (nth 1 case) (nth 2 case))
        (let ((start (1+ eshell-last-output-end)) (kill-ring nil)
              (interprogram-cut-function nil))
          (pcase (nth 6 case)
            ('secret (overlay-put (make-overlay start (1+ start)) 'secret ?*))
            ('fold (overlay-put (make-overlay start (1+ start)) 'invisible t))
            ('mute (put-text-property start (1+ start) 'personality 'inaudible)))
          (let ((facts (emacsvox-test--check-deletion
                        'eshell (key-binding (kbd (car case))) (nth 3 case)
                        (concat "Test $ " (nth 4 case)) (nth 5 case))))
            (when facts
              (should (eq 'command-input (plist-get facts :role)))
              (should (eq 'shell (plist-get facts :command-interaction-kind))))))))))

(ert-deftest emacsvox-eshell-rebound-input-boundaries ()
  "An input boundary cannot confirm either deletion or EOF."
  (dolist (key '("<backspace>" "C-d"))
    (with-temp-buffer
      (emacsvox-test--eshell-input "abc" (if (equal key "C-d") 3 0))
      (let ((emacsvox-speak-messages nil) (ring-bell-function #'ignore)
            calls)
        (cl-letf (((symbol-function 'process-send-eof)
                   (lambda (&rest _) (push 'eof calls)))
                  ((symbol-function 'message)
                   (lambda (&rest args) (push args calls))))
          (pcase-let ((`(,wire ,plans . ,_)
                       (emacsvox-test--command-output (key-binding (kbd key)))))
            (should (equal "Test $ abc" (buffer-string)))
            (should-not (string-match-p "EOF" (format "%S%s" calls wire)))
            (should (string-search (if (equal key "C-d")
                                       "End of input" "Beginning of input") wire))
            (should (= 1 (length plans)))
            (dolist (plan plans)
              (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq 'input-boundary (plist-get facts :command-operation)))
                (should (equal '(operation-failed) (plist-get facts :events))))
              (should-not (eq 'deletion (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                   :edit-operation))))))))))

(ert-deftest emacsvox-eshell-rebound-exit-follows-the-selected-buffer ()
  "Confirm an actual kill or burial.  A veto leaves the shell selected."
  (save-window-excursion
    (dolist (outcome '(killed buried kept))
      (let ((draft (generate-new-buffer "Test draft"))
            (shell (generate-new-buffer "*Test Eshell*"))
            (eshell-kill-on-exit (not (eq outcome 'buried)))
            (emacsvox-speak-messages nil))
        (unwind-protect
            (progn
              (switch-to-buffer draft)
              (setq-local header-line-format "Weekly notes")
              (switch-to-buffer shell)
              (emacsvox-test--eshell-input "" 0)
              (when (eq outcome 'kept)
                (setq-local kill-buffer-query-functions (list #'ignore)))
              (pcase-let ((`(,wire ,plans . ,_)
                           (emacsvox-test--command-output (key-binding (kbd "C-d")))))
                (should-not (string-search "EOF" wire))
                (should (eq (buffer-live-p shell) (not (eq outcome 'killed))))
                (if (eq outcome 'kept)
                    (progn (should (eq shell (window-buffer)))
                           (should-not (string-search "close-object" wire))
                           (should-not plans))
                  (should (eq (window-buffer) draft))
                  (should (string-search "/close-object." wire))
                  (should (< (string-search "/close-object." wire)
                             (string-search (buffer-name draft) wire)
                             (string-search "Weekly notes" wire)))
                  (should (equal '(destination-buffer destination-header)
                                 (mapcar #'emacsvox-aural-concrete-plan-object-id plans)))
                  (should-not (string-search "/close-object." wire
                                             (1+ (string-search "/close-object." wire))))
                  (dolist (plan plans)
                    (should (eq 'eshell
                                (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
                    (should (equal '(focus-entered)
                                   (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                              :events)))))))
          (when (buffer-live-p shell)
            (with-current-buffer shell (setq-local kill-buffer-query-functions nil))
            (kill-buffer shell))
          (kill-buffer draft))))))

(ert-deftest emacsvox-eshell-rebound-eof-confirms-success-only ()
  "Run Control d on an empty input line with a foreground command."
  (with-temp-buffer
    (emacsvox-test--eshell-input "" 0)
    (setq-local eshell-foreground-command '(command (test-process)))
    (let ((emacsvox-speak-messages t) (inhibit-message nil)
          (command (key-binding (kbd "C-d")))
          calls)
      (should (eq command 'eshell-delchar-or-maybe-eof))
      (cl-letf (((symbol-function 'process-send-eof)
                 (lambda () (push 'sent calls) 'sent)))
        (dotimes (_ 2)
          (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output command))
                       (plan (car plans)))
            (should (string-search "Sent EOF" wire))
            (should (= 1 (length plans)))
            (should (eq 'eshell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                           :module)))
            (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (equal '(command-process-signalled) (plist-get facts :events)))
              (should (eq 'send-eof (plist-get facts :command-operation)))
              (should (eq 'command-interaction (plist-get facts :role)))))))
      (should (equal calls '(sent sent)))
      (cl-letf (((symbol-function 'process-send-eof)
                 (lambda () (user-error "Send failed")))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (push 'spoke calls)))
                ((symbol-function 'message)
                 (lambda (&rest _) (push 'message calls))))
        (should-error (call-interactively command) :type 'user-error)
        (should (equal calls '(sent sent)))))))

(defun emacsvox-test--eshell-output (text)
  "Insert one command with output TEXT followed by unfinished input."
  (use-local-map eshell-mode-map)
  (setq-local eshell-modules-list '(eshell-prompt))
  (insert (propertize "Test $ " 'field 'prompt 'rear-nonsticky t))
  (setq-local eshell-last-input-start (copy-marker (point)))
  (insert "Previous command\n")
  (setq-local eshell-last-input-end (copy-marker (point)))
  (insert text)
  (setq-local eshell-last-output-start (copy-marker (point)))
  (insert (propertize "Test $ " 'field 'prompt 'rear-nonsticky t))
  (setq-local eshell-last-output-end (copy-marker (point)))
  (insert "Draft"))

(ert-deftest emacsvox-eshell-kill-input-reports-only-the-actual-range ()
  "Confirm one kill from a draft or an earlier line without reading ahead."
  (save-window-excursion
    (dolist (case '(draft earlier empty protected))
      (ert-info ((symbol-name case))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eshell-output "Pears\n")
          (let ((kill-ring (list "old")) (interprogram-cut-function nil))
            (pcase case
              ('draft (goto-char (+ 3 eshell-last-output-end)))
              ('earlier (goto-char (+ 3 eshell-last-input-end)))
              ('empty (goto-char eshell-last-output-end))
              ('protected (overlay-put (make-overlay eshell-last-output-end (point)) 'secret ?*)))
            (pcase-let ((`(,wire ,plans ,history ,log)
                         (emacsvox-test--command-output (key-binding (kbd "C-c C-u")))))
              (if (eq case 'empty)
                  (progn
                    (should-not plans)
                    (should-not (string-search "delete-object" wire)))
                (should (string-search "delete-object" wire))
                (should-not (string-match-p "^t \\|Test\\|Pears" wire))
                (if (eq case 'protected)
                    (progn
                      (emacsvox-test--check-live-only (list wire plans history log) "Draft")
                      (should (equal (car kill-ring) "Draft")))
                  (should-not (string-search "Draft" wire))
                  (let ((part (if (eq case 'draft) "Dra" "Pea")))
                    (should (equal (car kill-ring) part))
                    (should (string-search part wire))))
                (should (= (length plans) 1))
                (let* ((plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (eq 'eshell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                                 :module)))
                  (should (eq (if (eq case 'earlier) 'command-interaction 'command-input)
                              (plist-get facts :role)))
                  (should (eq 'kill-input (plist-get facts :command-operation)))
                  (should (equal '(object-changed) (plist-get facts :events))))))))))))

(ert-deftest emacsvox-eshell-empty-output-leaves-banner-and-draft-alone ()
  "There is nothing to display, mark or copy before a result exists."
  (save-window-excursion
    (dolist (case '(banner silent))
      (dolist (key '("C-c C-r" "C-c M-o" "C-c C-o"))
        (ert-info ((format "%S %s" case key))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--eshell-output "")
            (when (eq case 'banner)
              (set-marker eshell-last-input-start (point-min))
              (set-marker eshell-last-input-end (point-min)))
            (push-mark (point-min) t)
            (let ((before (buffer-string)) (here (point))
                  (kill-ring (list "old")) (interprogram-cut-function nil)
                  (emacsvox-speak-messages nil))
              (pcase-let ((`(,wire (,plan) . ,_)
                           (emacsvox-test--command-output (key-binding (kbd key)) '(4))))
                (should (equal (buffer-string) before))
                (should (= here (point)))
                (should (= (mark t) (point-min)))
                (should (equal kill-ring '("old")))
                (should-not (buffer-narrowed-p))
                (should (string-search "No output" wire))
                (should-not (string-match-p "movement\\|mark-object\\|delete-object" wire))
                (should (equal '(operation-failed)
                               (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                          :events)))))))))))

(ert-deftest emacsvox-eshell-output-stops-at-the-first-prompt ()
  "Empty Returns after a command leave its result available for review."
  (save-window-excursion
    (dolist (key '("C-c C-r" "C-c M-o"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((text "Apples\nBananas\n"))
          (emacsvox-test--eshell-output
           (concat text (propertize "Test $ " 'field 'prompt) "\n"))
          (let* ((start (marker-position eshell-last-input-end))
                 (end (+ start (length text)))
                 (wire (car (emacsvox-test--command-output (key-binding (kbd key)) '(4)))))
            (should (equal text (buffer-string)))
            (should (= end (point-max)))
            (should (= start (point)))
            (should (string-search "pples" wire))
            (should-not (string-match-p "Test\\|Draft" wire))
            (if (equal key "C-c M-o")
                (progn
                  (should (= (mark t) end))
                  (should (string-search "mark-object" wire))
                  (should-not (string-search "Bananas" wire)))
              (should (string-search "large-movement" wire))
              (should (string-search "Bananas" wire)))
            ;; The later prompt markers remain outside the narrowed result.
            (let ((again (car (emacsvox-test--command-output (key-binding (kbd key))))))
              (should (string-search "pples" again))
              (should-not (string-search "Test" again)))))))))

(ert-deftest emacsvox-eshell-clear-only-the-result-once ()
  "Even output identical to the cleared marker is a result on first use."
  (save-window-excursion
    (dolist (text '("Apples\n" "*** output flushed ***\n"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--eshell-output
         (concat text (propertize "Test $ " 'field 'prompt 'read-only t) "\n"))
        (let ((kill-ring (list "old")) (interprogram-cut-function nil)
              (emacsvox-speak-messages nil)
              (clear (key-binding (kbd "C-c C-o"))))
          (pcase-let ((`(,wire (,plan) . ,_) (emacsvox-test--command-output clear '(4))))
            (should (equal kill-ring (list text "old")))
            (should (string-suffix-p "Test $ \nTest $ Draft" (buffer-string)))
            (should (string-search "Output cleared" wire))
            (should (string-search "delete-object" wire))
            (should (eq 'delete-output
                        (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                   :command-operation))))
          (let ((before (buffer-string)) (here (point)))
            (dolist (key '("C-c C-r" "C-c M-o" "C-c C-o"))
              (let ((wire (car (emacsvox-test--command-output (key-binding (kbd key)) '(4)))))
                (should (string-search "No output" wire))
                (should (equal (buffer-string) before))
                (should (= (point) here))
                (should (equal kill-ring (list text "old")))))))))))

(ert-deftest emacsvox-eshell-output-review-blank-line ()
  "A newline is a result with a movement cue and an empty line condition."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--eshell-output "\n")
      (pcase-let ((`(,wire (,plan) . ,_)
                   (emacsvox-test--command-output (key-binding (kbd "C-c C-r")))))
        (should (string-search "large-movement" wire))
        (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (eq 'command-output (plist-get facts :role)))
          (should (eq 'empty (plist-get facts :line-condition))))))))

(ert-deftest emacsvox-eshell-review-follows-output-and-keeps-mark ()
  "Review the last output even when the mark is missing or in the draft."
  (save-window-excursion
    (dolist (case '(("C-c C-r" nil) ("C-M-l" old) ("C-c C-r" draft)
                    ("C-c C-r" nil (4)) ("C-c C-r" draft nil protected)))
      (ert-info ((format "%S" case))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eshell-output "Apples\nBananas\n")
          (let* ((start (marker-position eshell-last-input-end))
                 (end (marker-position eshell-last-output-start))
                 (mark (pcase (nth 1 case) ('old (point-min)) ('draft (point-max)))))
            (when mark (push-mark mark t))
            (when (nth 3 case)
              (overlay-put (make-overlay start (+ start 6)) 'secret ?*))
            (pcase-let ((`(,wire ,plans ,history ,diagnostics)
                         (emacsvox-test--command-output (key-binding (kbd (car case)))
                                                        (nth 2 case))))
              (should (= (point) start))
              (should (equal mark (mark t)))
              (when (nth 2 case)
                (should (= start (point-min)))
                (should (= end (point-max))))
              (should (string-search "large-movement" wire))
              (should (string-search "Bananas" wire))
              (should (string-search "Apples" wire))
              (dolist (record (list wire history diagnostics))
                (should-not (string-match-p "Previous\\|Draft" record)))
              (when (nth 3 case)
                (emacsvox-test--check-live-only (list wire plans history diagnostics) "Apples"))
              (should plans)
              (dolist (plan plans)
                (should (eq 'eshell (plist-get (emacsvox-aural-concrete-plan-context plan)
                                               :module)))
                (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                  (should (eq 'command-output (plist-get facts :role)))
                  (should (eq 'output-navigation (plist-get facts :command-operation))))))))))))

(ert-deftest emacsvox-eshell-review-mark-and-clear-include-live-output ()
  "Use all the output received so far, excluding the draft and later arrivals."
  (save-window-excursion
    (dolist (key '("C-c C-r" "C-c M-o" "C-c C-o"))
      (dolist (prefix '(nil (4)))
        (ert-info ((format "%s %S" key prefix))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-test--eshell-output "")
            ;; Keep the draft, but the command has not emitted a prompt yet.
            (delete-region eshell-last-output-start eshell-last-output-end)
            (let ((eshell-preoutput-filter-functions nil)
                  (eshell-output-filter-functions nil)
                  (kill-ring (list "Previous"))
                  (interprogram-cut-function nil)
                  (emacsvox-speak-messages nil))
              (eshell-interactive-filter (current-buffer) "Apples\n")
              (eshell-interactive-filter (current-buffer) "Bananas\n")
              (let* ((start (marker-position eshell-last-input-end))
                     (end (marker-position eshell-last-output-end))
                     (wire (car (emacsvox-test--command-output (key-binding (kbd key))
                                                              prefix))))
                (should-not (string-match-p "Draft\\|Test\\|Previous" wire))
                (pcase key
                  ("C-c C-o"
                   (should (string-search "Output cleared" wire))
                   (should (equal (car kill-ring) (if prefix "Apples\nBananas\n" "Previous")))
                   (should (string-suffix-p "*** output flushed ***\nDraft" (buffer-string))))
                  (_
                   (should (= start (point)))
                   (should (string-search "pples" wire))
                   (when prefix (should (= end (point-max))))
                   (if (equal key "C-c C-r")
                       (should (string-search "Bananas" wire))
                     (should-not (string-search "Bananas" wire))
                     (should (= end (mark t))))))
                (widen)
                (eshell-interactive-filter (current-buffer) "Cherries\n")
                (should (string-suffix-p "Cherries\nDraft" (buffer-string)))
                (let ((later (car (emacsvox-test--command-output
                                   (key-binding (kbd "C-c C-r"))))))
                  (should (string-search "Cherries" later))
                  (should-not (string-match-p "Draft\\|flushed" later))
                  (if (equal key "C-c C-o")
                      (should-not (string-search "Bananas" later))
                    (should (string-search "Bananas" later))))))))))))

(ert-deftest emacsvox-eshell-mark-output-stops-before-the-prompt ()
  "Keep the first prompt and the draft outside the marked passage."
  (save-window-excursion
    (dolist (text '("Apples" "Apples\n"))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (emacsvox-test--eshell-output text)
        (let* ((emacsvox-speak-messages nil)
               (wire (car (emacsvox-test--command-output (key-binding (kbd "C-c M-o"))))))
          (should (= (point) eshell-last-input-end))
          (should (= (mark t) eshell-last-output-start))
          (should-not (string-match-p "Test\\|Draft" wire))
          (should (string-search "mark-object" wire))
          (should (string-search "pples" wire)))))))

(ert-deftest emacsvox-eshell-review-long-output-stays-in-the-window ()
  "The windowful fallback starts at output and keeps the movement cue."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--eshell-output
       (concat "First result\n"
               (apply #'concat (make-list (+ 20 (window-body-height)) "More output\n"))
               "Final result\n"))
      (redisplay t)
      (let* ((ems--large-text-size 50)
             (wire (car (emacsvox-test--command-output (key-binding (kbd "C-c C-r"))))))
        (should (string-search "First result" wire))
        (should (< (string-search "large-movement" wire) (string-search "scroll" wire)))
        (should-not (string-search "Final result" wire))
        (should (= (point) eshell-last-input-end))))))

(ert-deftest emacsvox-eshell-output-noninteractive-stays-quiet ()
  "A Lisp caller still gets native output commands without a confirmation."
  (with-temp-buffer
    (emacsvox-test--eshell-output "Apples\n")
    (let ((ems--interactive-fn-name 'other-command))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (ert-fail "Unexpected speech"))))
        (eshell-delete-output)
        (should-not (string-search "Apples" (buffer-string)))
        (should (string-search "output flushed" (buffer-string)))))))

(defun emacsvox-test--eshell-stream (chunks &optional status filter)
  "Run CHUNKS through Eshell with STATUS, FILTER and an unfinished draft."
  (emacsvox-test--eshell-output "")
  (delete-region eshell-last-output-start eshell-last-output-end)
  (let ((eshell-prompt-function (lambda () (copy-sequence "Garden$ ")))
        (eshell-last-command-status (or status 0))
        (eshell-after-prompt-hook '(emacsvox-eshell-prompt-function))
        (eshell-before-prompt-hook nil)
        (eshell-preoutput-filter-functions nil)
        (eshell-output-filter-functions
         (append (and filter (list filter)) '(emacsvox-eshell-speak-output))))
    (emacsvox-test--command-output
     (lambda ()
       (interactive)
       (dolist (text chunks) (eshell-interactive-filter (current-buffer) text))
       (eshell-emit-prompt)))))

(ert-deftest emacsvox-eshell-output-announces-new-lines-and-prompt-once ()
  "Repeated output filters should neither replay nor interrupt earlier lines."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((out (emacsvox-test--eshell-stream
                   '("Pears\n" "Olive\n" "Cherry\n") 0
                   (lambda ()
                     (when (equal (buffer-substring-no-properties
                                   eshell-last-output-start eshell-last-output-end) "Olive\n")
                       (overlay-put (make-overlay eshell-last-output-start
                                                  (1- eshell-last-output-end))
                                    'secret t)))))
             (wire (car out)))
        (should (string-suffix-p "Pears\nOlive\nCherry\nGarden$ Draft" (buffer-string)))
        (dolist (word '("Pears" "Olive" "Cherry" "Garden" "item.ogg"))
          (should (= 2 (length (split-string wire (regexp-quote word))))))
        (should (< (string-search "Pears" wire) (string-search "Olive" wire)
                   (string-search "Cherry" wire) (string-search "Garden" wire)))
        (should (= 1 (cl-count "s" (split-string wire "\n") :test #'equal)))
        (should-not (string-match-p "Draft\\|Previous" wire))
        (emacsvox-test--check-live-only out "Olive")))))

(ert-deftest emacsvox-eshell-empty-return-does-not-repeat-the-prompt ()
  "A new prompt after empty input keeps only its own status sound."
  (dolist (status '(0 1))
    (with-temp-buffer
      (let* ((out (emacsvox-test--eshell-stream nil status
                   (lambda ()
                     ;; Empty Return does not advance the last input marker.
                     (when (eq (get-text-property eshell-last-output-start 'field) 'prompt)
                       (set-marker eshell-last-input-end (point-min))))))
             (wire (car out)))
        (should-not (string-match-p "Test\\|Previous\\|Draft" wire))
        (should (= 2 (length (split-string wire "Garden"))))
        (should (string-search (if (zerop status) "item.ogg" "warn-user.ogg") wire))))))

(ert-deftest emacsvox-eshell-checks-protection-on-fragmented-output ()
  "Join a word once, retaining early marks and checking later folds and masks."
  (dolist (case '(plain marked early concealed folded opened))
    (ert-info ((symbol-name case))
      (with-temp-buffer
        (let* (overlay
               (out (emacsvox-test--eshell-stream
                     '("First\nPine" "ap" "ple\nOlive") 0
                     (lambda ()
                       (save-excursion
                         (goto-char eshell-last-input-end)
                         (when (search-forward "Pine" eshell-last-output-end t)
                           (let ((start (match-beginning 0)))
                             (cond
                              ((and (memq case '(early opened)) (not overlay))
                               (setq overlay (make-overlay start (point)))
                               (overlay-put overlay (if (eq case 'early) 'secret 'invisible) t))
                              (overlay (delete-overlay overlay))
                              ((search-forward "ple" eshell-last-output-end t)
                               (pcase case
                                 ('concealed
                                  (put-text-property start (point) 'emacsvox-aural--password-source
                                                     'concealed))
                                 ('marked (overlay-put (make-overlay start (point)) 'secret t))
                                 ('folded (overlay-put (make-overlay start (point)) 'invisible t)))))))))))
               (wire (car out)))
          (dolist (word '("First" "Olive" "Garden"))
            (should (= 2 (length (split-string wire word)))))
          (if (memq case '(folded concealed))
              (should-not (string-match-p "Pine\\|apple" wire))
            (should (= 2 (length (split-string wire "Pineapple")))))
          (if (memq case '(plain opened))
              (should (string-search "Pineapple" (nth 2 out)))
            (dolist (record (cdr out))
              (should-not (string-search "Pine" (prin1-to-string record))))))))))

(ert-deftest emacsvox-eshell-no-newline-and-interruption ()
  "Read an incomplete prompt once unless the reader loses ownership."
  (save-window-excursion
    (dolist (case '(waiting interrupted cleared terminal))
      (ert-info ((symbol-name case))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-test--eshell-output "")
          (delete-region eshell-last-output-start eshell-last-output-end)
          (let* ((eshell-preoutput-filter-functions nil)
                 (eshell-output-filter-functions '(emacsvox-eshell-speak-output))
                 (emacsvox-eat--eshell-output-owned-p nil)
                 (out (emacsvox-test--command-output
                       (lambda ()
                         (interactive)
                         (eshell-interactive-filter nil "Ready")
                         (should emacsvox-eshell--pending-output)
                         (pcase case
                           ('interrupted (run-hooks 'pre-command-hook))
                           ('cleared (delete-region eshell-last-output-start
                                                    eshell-last-output-end))
                           ('terminal (setq emacsvox-eat--eshell-output-owned-p t)))
                         (let ((limit (+ 2 (float-time))))
                           (while (and emacsvox-eshell--pending-output (< (float-time) limit))
                             (accept-process-output nil 0.02)))
                         (should-not emacsvox-eshell--pending-output)
                         (setq emacsvox-eat--eshell-output-owned-p nil)
                         (eshell-interactive-filter nil "Done\n"))))
                 (wire (car out)))
            (if (eq case 'waiting)
                (should (= 2 (length (split-string wire "Ready"))))
              (should-not (string-search "Ready" wire)))
            (should (= 2 (length (split-string wire "Done"))))
            (should-not (string-search "Draft" wire))))))))

(ert-deftest emacsvox-eshell-output-stays-on-the-selected-speech-connection ()
  "Keep lines and partial prompts on their own connection, including after detach."
  (require 'emacsvox-frame-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-test--eshell-output "")
      (delete-region eshell-last-output-start eshell-last-output-end)
      (let* ((frame (selected-frame))
             (desktop (make-pipe-process :name "desktop" :noquery t))
             (attached (make-pipe-process :name "attached" :noquery t))
             (tts-speaker-process desktop) (tts-notify-process nil)
             (tts-program "log-null") (tts-quiet nil)
             (emacsvox-play-program nil) (emacsvox-use-icons nil)
             (eshell-preoutput-filter-functions nil)
             (eshell-output-filter-functions '(emacsvox-eshell-speak-output))
             (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal))
             (emacsvox-aural-presentation-history nil)
             packets)
        (unwind-protect
            (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                      ((symbol-function 'process-send-string)
                       (lambda (proc text) (push (cons proc text) packets))))
              (emacsvox-frame-speech-attach frame attached)
              (cl-flet ((destinations (word)
                          (cl-loop for (worker . text) in packets
                                   when (string-search word text) collect worker))
                        (finish ()
                          (let ((limit (+ 2 (float-time))))
                            (while (and emacsvox-eshell--pending-output (< (float-time) limit))
                              (accept-process-output nil 0.02)))
                          (dolist (proc (list desktop attached))
                            (emacsvox-aural-flush-pending-deliveries proc))))
                (eshell-interactive-filter nil "Pears\n")
                (emacsvox-frame-speech-call nil #'eshell-interactive-filter nil "Plums\n")
                (eshell-interactive-filter nil "Carrot")
                (finish)
                (eshell-interactive-filter nil "Pine")
                (eshell-interactive-filter nil "apple\n")
                (let ((emacsvox-use-icons t)
                      (eshell-before-prompt-hook nil)
                      (eshell-after-prompt-hook '(emacsvox-eshell-prompt-function))
                      (eshell-prompt-function (lambda () (copy-sequence "Garden$ ")))
                      (eshell-last-command-status 0))
                  (eshell-emit-prompt))
                (eshell-interactive-filter nil "Blue")
                (emacsvox-frame-speech-detach frame)
                (eshell-interactive-filter nil "berry\nRhubarb\n")
                (finish)
                (emacsvox-frame-speech-attach frame attached)
                (eshell-interactive-filter nil "Olive")
                (emacsvox-frame-speech-detach frame)
                (finish)
                (should-not emacsvox-eshell--pending-output)
                (should (equal (destinations "Pears") (list attached)))
                (should (equal (destinations "Plums") (list desktop)))
                (should (equal (destinations "Carrot") (list attached)))
                (should (equal (destinations "Pineapple") (list attached)))
                (should (equal (destinations "Garden") (list attached)))
                (should (equal (destinations "item.ogg") (list attached)))
                (should-not (destinations "Blue"))
                (should (equal (destinations "Rhubarb") (list desktop)))
                (should-not (destinations "Olive"))))
          (emacsvox-frame-speech-detach frame)
          (delete-process desktop)
          (delete-process attached))))))

(ert-deftest emacsvox-eshell-output-defers-to-active-eat-terminal ()
  "Generic Eshell output never duplicates an active EAT screen observer."
  (with-temp-buffer
    (emacsvox-test--eshell-output "Result")
    (let ((eat-terminal 'embedded-terminal)
          (emacsvox-eat--eshell-output-owned-p nil)
          calls)
      (cl-letf (((symbol-function 'eat-term-live-p)
                 (lambda (terminal)
                   (should (eq terminal eat-terminal))
                   t))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (&rest arguments) (push arguments calls))))
        (emacsvox-eshell-speak-output)
        (should-not calls)
        (setq eat-terminal nil)
        (setq emacsvox-eat--eshell-output-owned-p t)
        (emacsvox-eshell-speak-output)
        (should-not calls)
        (setq emacsvox-eat--eshell-output-owned-p nil)
        (emacsvox-eshell-speak-output)
        (should (= (length calls) 1))))))

(ert-deftest emacsvox-eshell-dead-eat-terminal-restores-generic-output ()
  "A stale EAT terminal value cannot suppress ordinary Eshell output."
  (with-temp-buffer
    (emacsvox-test--eshell-output "Result")
    (let ((eat-terminal 'dead-terminal)
          (emacsvox-eat--eshell-output-owned-p nil)
          checked calls)
      (cl-letf (((symbol-function 'eat-term-live-p)
                 (lambda (terminal) (setq checked terminal) nil))
                ((symbol-function 'emacsvox-speak-region)
                 (lambda (&rest arguments) (push arguments calls))))
        (emacsvox-eshell-speak-output))
      (should (eq checked 'dead-terminal))
      (should (= (length calls) 1)))))

(ert-deftest emacsvox-eshell-completion-calls-original-once ()
  "Eshell Lisp completion preserves the result and speaks inserted text."
  (with-temp-buffer
    (insert "ec")
    (let ((ems--interactive-fn-name 'eshell-complete-lisp-symbol)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push (list 'speak text) events)))
                ((symbol-function 'emacsvox-speak-completions-if-available)
                 (lambda () (push 'completions events))))
        (should
         (eq
          (emacsvox--advice-eshell-complete-lisp-symbol-around
           (lambda (&rest _)
             (cl-incf calls)
             (insert "ho")
             'completed))
          'completed)))
      (should (= calls 1))
      (should (equal (nreverse events) '((speak "echo")))))))

(ert-deftest emacsvox-eshell-completion-uses-the-actual-symbol ()
  "Complete the selected symbol once without reading adjacent input or failed matches."
  (let ((completion-in-region-function #'completion--in-region)
        (completion-auto-help nil) (completion-cycle-threshold nil)
        (completion-styles '(basic)) (completion-ignore-case nil)
        (minibuffer-message-timeout 0) (emacsvox-speak-messages nil)
        (calls 0))
    (cl-letf (((symbol-function 'elisp-completion-at-point)
               (lambda ()
                 (cl-incf calls)
                 (list (1+ (save-excursion (search-backward "("))) (point)
                       '("PearsHarvest")))))
      (dolist (name '("Pears" "PearsHarvest" "PearsAbsent"))
        (with-temp-buffer
          (insert "Prefix(before)(" name)
          (overlay-put (make-overlay (1+ (save-excursion (search-backward "(")))
                                     (point)) 'secret t)
          (let ((out (emacsvox-test--command-output 'eshell-complete-lisp-symbol)))
            (if (equal name "Pears")
                (progn
                  (should (equal "Prefix(before)(PearsHarvest" (buffer-string)))
                  (should (string-search "Harvest" (car out)))
                  (should-not (string-match-p "Prefix\\|before\\|(" (car out)))
                  (emacsvox-test--check-live-only out "Pears")
                  (should (= 1 (length (nth 1 out)))))
              (should-not (string-search "Pears" (car out)))))))
      (should (= calls 3)))))

(provide 'emacsvox-eshell-tests)
;;; emacsvox-eshell-tests.el ends here
