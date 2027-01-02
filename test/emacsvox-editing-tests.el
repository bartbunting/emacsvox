;;; emacsvox-editing-tests.el --- Editing advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated editing advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(defconst emacsvox-test--editing-after-targets
  '(blink-matching-open zap-to-char exchange-point-and-mark
    abort-recursive-edit insert-parentheses)
  "Editing functions using native after advice.")

(ert-deftest emacsvox-editing-advice-is-directly-registered ()
  "Migrated editing advice uses native advice directly."
  (dolist (target emacsvox-test--editing-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-editing-expression-movements-follow-point ()
  "Read a passage within one line and the destination after crossing lines."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert "(defun " (propertize "Pears" 'secret t) " ()\n  (message \"Orange\")\n  42)\n"
              "(defun apple () 123)\n")
      (let ((emacsvox-speak-messages nil))
        (dolist (command '(backward-sexp beginning-of-defun))
          (goto-char (point-min))
          (should-not (nth 1 (emacsvox-test--command-output command)))
          (forward-line 3)
          (let ((out (emacsvox-test--command-output command)))
            (should (bobp))
            (should (= 1 (length (nth 1 out))))
            (should (string-search "large-movement" (car out)))
            (should-not (string-search "Orange" (car out)))
            (emacsvox-test--check-live-only out "Pears")))
        (dolist (command '(forward-sexp end-of-defun))
          (goto-char (point-max))
          (should-not (nth 1 (emacsvox-test--command-output command)))
          (goto-char (point-min))
          (let* ((out (emacsvox-test--command-output command))
                 (wire (car out)))
            (should (= 1 (length (nth 1 out))))
            (should (< (string-search "s\n" wire) (string-search "large-movement" wire)))
            (should-not (string-search "Orange" wire))
            (should (string-search (if (eq command 'forward-sexp) "42" "apple") wire))))
        (goto-char (point-min))
        (should-not (nth 1 (emacsvox-test--command-output #'forward-sexp 0)))
        (search-forward "defun")
        (let ((out (emacsvox-test--command-output #'forward-sexp)))
          (emacsvox-test--check-live-only out "Pears")
          (should-not (string-search "defun" (car out))))))))

(ert-deftest emacsvox-matching-delimiter-feedback-is-unconditional ()
  "The internal matching-delimiter callback always speaks its match."
  (let ((ems--interactive-fn-name nil)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-matching-paren)
               (lambda () (push 'speak-match events))))
      (emacsvox--advice-blink-matching-open-after))
    (should (equal events '(speak-match)))))

(ert-deftest emacsvox-zap-feedback-is-target-aware ()
  "Interactive character zapping cues deletion before speaking the line."
  (let ((ems--interactive-fn-name 'zap-to-char)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&optional argument)
                 (push (list 'speak-line argument) events))))
      (emacsvox--advice-zap-to-char-after))
    (should
     (equal
      (nreverse events)
      '((icon delete-object) (speak-line 1))))))

(ert-deftest emacsvox-exchange-point-and-mark-highlights-point ()
  "Interactive point/mark exchange temporarily enables point highlighting."
  (let ((ems--interactive-fn-name 'exchange-point-and-mark)
        (emacsvox-show-point nil)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda ()
                 (push (list 'speak-line emacsvox-show-point) events))))
      (emacsvox--advice-exchange-point-and-mark-after))
    (should-not emacsvox-show-point)
    (should
     (equal
      (nreverse events)
      '((icon large-movement) (speak-line t))))))

(ert-deftest emacsvox-abort-recursive-edit-feedback-is-target-aware ()
  "Only an interactive recursive-edit abort announces itself."
  (let ((ems--interactive-fn-name 'abort-recursive-edit)
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push (apply #'format format-string arguments) messages))))
      (emacsvox--advice-abort-recursive-edit-after))
    (should (equal messages '("Aborting recursive edit")))))

(ert-deftest emacsvox-insert-parentheses-feedback-preserves-order ()
  "Interactive parenthesis insertion speaks before its open-object cue."
  (let ((ems--interactive-fn-name 'insert-parentheses)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-insert-parentheses-after))
    (should
     (equal
      (nreverse events)
      '(speak-line (icon open-object))))))

(ert-deftest emacsvox-editing-deletion-reports-actual-span ()
  "Use the successful deletion for character feedback and semantic kill speech."
  (dolist (case '((delete-char -1 2 "abc" "a" "bc")
                  (backward-delete-char -1 2 "abc" "b" "ac")
                  (delete-char 2 2 "abcd" "bc" "ad")
                  (kill-word -1 6 "left right tail" "left " "right tail")
                  (kill-word 2 6 "left right tail" "right tail" "left ")
                  (backward-kill-word -1 6 "left right tail" "right" "left  tail")
                  (kill-sentence 1 1 "First.  Stay." "First." "  Stay.")
                  (kill-sentence 1 1 "One\ntwo.  Stay." "One\ntwo." "  Stay.")
                  (kill-sexp 2 1 "(a) (b) (c)" "(a) (b)" " (c)")
                  (kill-line nil 2 "abc\ndef" "bc" "a\ndef")
                  (kill-line 1 2 "abc\ndef" "bc\n" "adef")
                  (kill-whole-line -1 7 "def\nabc" "\nabc" "def")
                  (kill-whole-line 1 3 "abc\ndef" "abc\n" "def")))
    (pcase-let ((`(,command ,count ,position ,input ,removed ,remaining) case))
      (with-temp-buffer
        (insert input)
        (goto-char position)
        (let ((kill-ring nil) (last-command nil) (interprogram-cut-function nil)
              (current-prefix-arg count) spoken)
          (cl-letf (((symbol-function 'emacsvox-speak-edit-operation) #'ignore)
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (ch) (push (string ch) spoken)))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest options)
                       (should (eq (plist-get options :occasion) 'edit))
                       (should (equal (plist-get options :facts)
                                      '(:edit-operation deletion)))
                       (push text spoken))))
            (call-interactively command))
          (should (equal (buffer-string) remaining))
          (should (equal spoken (list removed))))))))

(ert-deftest emacsvox-editing-line-kills-interrupt-main-speech-once ()
  "Line kills replace earlier main speech and announce the complete deletion."
  (dolist (command '(kill-line kill-whole-line))
    (with-temp-buffer
      (insert "alpha\nbeta\n")
      (goto-char (point-min))
      (let ((current-prefix-arg 1) (last-command nil)
            (kill-ring nil) (interprogram-cut-function nil) reports)
        (cl-letf (((symbol-function 'tts--speak)
                   (lambda (text)
                     (push (list text emacsvox-aural-submission-lane
                                 emacsvox-aural-submission-delivery-policy
                                 emacsvox-aural-submission-interruption-policy)
                           reports))))
          (call-interactively command))
        (should (equal (car kill-ring) "alpha\n"))
        (should (equal reports '(("alpha\n" main replaceable lane))))))))

(ert-deftest emacsvox-editing-deletion-rejects-counts-outside-the-buffer ()
  "Preserve the error, point and kill ring on either side of a narrowing."
  (dolist (command '(delete-char delete-backward-char backward-delete-char-untabify))
    (dolist (count '(20 -20))
      (dolist (narrow '(nil t))
        (ert-info ((format "%S %S narrowed %S" command count narrow))
          (with-temp-buffer
            (insert "abcXYZ")
            (put-text-property 3 5 'secret ?*)
            (when narrow (narrow-to-region 2 5))
            (goto-char 4)
            (let* ((kill-ring '("Previous")) (kill-ring-yank-pointer kill-ring)
                   (interprogram-cut-function nil)
                   (current-prefix-arg count) (this-command command)
                   (end (+ 4 (if (eq command 'delete-char) count (- count))))
                   (tick (buffer-chars-modified-tick))
                   (inspect (symbol-function 'emacsvox--kill-protection-at))
                   (steps 0))
              (cl-letf (((symbol-function 'emacsvox--kill-protection-at)
                         (lambda (pos)
                           ;; Stop a non-advancing scan before it hangs the suite.
                           (when (> (cl-incf steps) 8) (ert-fail "Stalled at the buffer end"))
                           (funcall inspect pos)))
                        ((symbol-function 'emacsvox--present-deletion)
                         (lambda (&rest _) (ert-fail "Reported a failed deletion"))))
                (should (equal (should-error (call-interactively command)
                                             :type 'args-out-of-range)
                               (list 'args-out-of-range (current-buffer) 4 end))))
              (should (= (point) 4))
              (should (= (buffer-chars-modified-tick) tick))
              (should (equal kill-ring '("Previous"))))))))))

(ert-deftest emacsvox-editing-whitespace-deletion-uses-the-command-result ()
  "Report the new column, character count or only the configured deletion cue."
  (dolist (choice '((column "Column 5") (count "3 characters") (cue-only muted)))
    (dolist (command '(delete-char delete-forward-char delete-backward-char
                      backward-delete-char backward-delete-char-untabify))
      (dolist (prefix '(3 -3))
        (ert-info ((format "%s %s %s" command choice prefix))
          (with-temp-buffer
            (insert "\tx \t Y")
            (setq-local tab-width 4 backward-delete-char-untabify-method nil)
            (let* ((emacsvox-whitespace-deletion-feedback (car choice))
                   (forward (memq command '(delete-char delete-forward-char)))
                   (kill-ring nil) (interprogram-cut-function nil))
              (goto-char (if (if forward (> prefix 0) (< prefix 0)) 3 6))
              (emacsvox-test--check-deletion
               'core command prefix "\txY" (cadr choice))
              (should (= 3 (point))))))))))

(ert-deftest emacsvox-editing-untabifying-reports-one-logical-deletion ()
  "Avoid counting the expansion of a tab as another deleted character."
  (dolist (case '((untabify nil "abc    Y" "tab")
                  (untabify 2 "abc   Y" "2 characters")
                  (hungry nil "abcY" "2 characters")))
    (with-temp-buffer
      (insert "abc \tY")
      (goto-char 6)
      (let* ((backward-delete-char-untabify-method (car case))
             (tab-width 8) (kill-ring nil) (interprogram-cut-function nil)
             (emacsvox-whitespace-deletion-feedback 'count)
             (out (emacsvox-test--command-output
                   'backward-delete-char-untabify (cadr case))))
        (should (equal (buffer-string) (nth 2 case)))
        (should (string-search (concat "q {" (nth 3 case) " ") (car out)))
        (should (= 1 (cl-count-if (lambda (line) (string-prefix-p "t " line))
                                 (split-string (car out) "\n"))))))))

(ert-deftest emacsvox-editing-single-deletion-respects-muted-voices ()
  "Forward and backward deletion keep the edit tone on silent characters."
  (dolist (command '(delete-char delete-forward-char delete-backward-char
                     backward-delete-char-untabify))
    (dolist (kind '(personality face overlay disabled ordinary))
      (ert-info ((format "%s with %s" command kind))
        (with-temp-buffer
          (insert "abqz")
          (goto-char (if (memq command '(delete-char delete-forward-char)) 3 4))
          (setq-local voice-lock-mode (not (eq kind 'disabled)))
          (let ((voice-setup-face-voice-table (make-hash-table :test #'eq))
                events)
            (puthash 'emacsvox-test-muted 'inaudible voice-setup-face-voice-table)
            (pcase kind
              ((or 'disabled 'personality)
               (put-text-property 3 4 'personality 'inaudible))
              ('face (put-text-property 3 4 'face 'emacsvox-test-muted))
              ('overlay (overlay-put (make-overlay 3 4) 'face 'emacsvox-test-muted)))
            (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                       (lambda (operation) (push operation events)))
                      ((symbol-function 'tts-letter)
                       (lambda (letter) (push letter events))))
              (call-interactively command))
            (should (equal (buffer-string) "abz"))
            (should (equal (nreverse events)
                           (if (memq kind '(ordinary disabled))
                               '(deletion "q")
                             '(deletion))))))))))

(ert-deftest emacsvox-editing-deletion-is-quiet-on-failure-or-no-change ()
  (with-temp-buffer
    (insert "abc")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'emacsvox--present-deletion)
               (lambda (&rest _) (ert-fail "Unexpected deletion"))))
      (let ((current-prefix-arg 0)) (call-interactively #'delete-char))
      (should-error (call-interactively #'delete-backward-char))
      (let ((buffer-read-only t))
        (should-error (call-interactively #'kill-word) :type 'buffer-read-only))
      (should (equal (buffer-string) "abc")))))

(ert-deftest emacsvox-editing-case-word-preserves-lookahead-and-negative-range ()
  "Keep forward review and read the affected range with either negative prefix."
  (dolist (prefix '(1 2 - -1))
    (with-temp-buffer
      (insert "abc deF gHi")
      (goto-char (if (< (prefix-numeric-value prefix) 0) 7 1))
      (let ((current-prefix-arg prefix) events)
        (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                   (lambda (operation) (push (list operation (buffer-string)) events)))
                  ((symbol-function 'tts--speak)
                   (lambda (text) (push (string-trim text) events))))
          (call-interactively 'upcase-word))
        (should (equal (nreverse events)
                       (pcase prefix
                         (1 '((uppercase "ABC deF gHi") "deF"))
                         (2 '((uppercase "ABC DEF gHi") "gHi"))
                         (_ '((uppercase "abc DEF gHi") "DE")))))))))

(ert-deftest emacsvox-editing-case-word-never-confirms-a-missing-edit ()
  "No edit cue or final word claim on failure, zero, unchanged text or a boundary."
  (dolist (command '(capitalize-word upcase-word downcase-word))
    (dolist (kind '(read-only zero boundary unchanged))
      (with-temp-buffer
        (insert (if (eq kind 'unchanged) "123" "Mixed"))
        (unless (eq kind 'boundary) (goto-char (point-min)))
        (let ((current-prefix-arg (if (eq kind 'zero) 0 1))
              (buffer-read-only (eq kind 'read-only))
              operations messages)
          (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                     (lambda (operation) (push operation operations)))
                    ((symbol-function 'message)
                     (lambda (&rest args) (push (apply #'format args) messages)))
                    ((symbol-function 'tts-speak) #'ignore))
            (if buffer-read-only
                (should-error (call-interactively command) :type 'buffer-read-only)
              (call-interactively command)))
          (should-not operations)
          (should-not (string-match-p "final word" (string-join messages))))))))

(ert-deftest emacsvox-editing-newline-echo-follows-the-completed-line ()
  "Use real newline commands, including repeated indentation and a zero count."
  (dolist (mode '(fundamental-mode emacs-lisp-mode))
    (dolist (command '(newline newline-and-indent electric-newline-and-maybe-indent))
      (dolist (count '(nil 0 3))
        (dolist (echo '(line word character neither))
          (ert-info ((format "%s %s %s %s" mode command count echo))
            (with-temp-buffer
              (funcall mode)
              (insert "alpha beta")
              (let ((this-command command) (last-command nil) (current-prefix-arg count)
                    (emacsvox-line-echo (eq echo 'line))
                    (emacsvox-word-echo (memq echo '(line word)))
                    (emacsvox-character-echo (not (eq echo 'neither)))
                    (emacsvox-speak-messages nil) (emacsvox-use-icons nil)
                    (post-self-insert-hook '(emacsvox-post-self-insert-hook))
                    (indent-line-function #'ignore)
                    (n (if (eq command 'electric-newline-and-maybe-indent) 1 (or count 1)))
                    heard)
                (cl-letf (((symbol-function 'tts-stop) #'ignore)
                          ((symbol-function 'tts--speak)
                           (lambda (text) (push (substring-no-properties text) heard)))
                          ((symbol-function 'emacsvox-speak-edit-operation)
                           (lambda (operation) (push operation heard))))
                  (let ((noninteractive nil)) (call-interactively command)))
                (should (equal (buffer-string) (concat "alpha beta" (make-string n ?\n))))
                (should (equal (nreverse heard)
                               (when (> n 0)
                                 (pcase echo
                                   ('line '("alpha beta"))
                                   ('word '("beta" line-created))
                                   ('character '("newline" line-created))
                                   (_ '(line-created))))))))))))))

(provide 'emacsvox-editing-tests)
;;; emacsvox-editing-tests.el ends here
