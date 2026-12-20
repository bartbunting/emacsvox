;;; emacsvox-terminal-editing-tests.el --- Typing, deletion, movement and history  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(defun emacsvox-eat-test--type (initial event reply &optional quiet reviewing)
  "Return character feedback for EVENT and REPLY on a real INITIAL display.
REPLY can be a list of separate updates.  The symbol expire advances
past the echo deadline.  QUIET disables typing echo.  REVIEWING leaves
point in scrollback."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-character-echo (not quiet)
                  emacsvox-word-echo nil)
      (let (speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char speech)))
                      ((symbol-function 'emacsvox-aural-submit) #'ignore))
              (eat-term-resize eat-terminal 10 4)
              (eat-term-process-output eat-terminal initial)
              (eat-term-redisplay eat-terminal)
              (goto-char (eat-term-display-cursor eat-terminal))
              (setq emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
              (emacsvox--advice-eat-self-input-before 1 event)
              (dolist (update (if (stringp reply) (list reply) reply))
                (if (eq update 'expire)
                    (when emacsvox-terminal--recent-input
                      (setf (nth 2 emacsvox-terminal--recent-input) 0))
                  (eat-term-process-output eat-terminal update)
                  (eat-term-redisplay eat-terminal)
                  (goto-char (if reviewing (point-min) (eat-term-display-cursor eat-terminal)))
                  (emacsvox-eat-update-hook)
                  (emacsvox-eat-test--finish-screen-burst)))
              (emacsvox-eat-update-hook)
              (should-not emacsvox-terminal--recent-input)
              (nreverse speech))
          (emacsvox-terminal--clear-transient-state)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-input-correlates-immediate-cursor-feedback ()
  "Read only visible matching echoes, once, including the last column."
  (dolist (case '(("$ " ?x "x") ("$ " ?Z "Z") ("$ " ?界 "界")
                  ("123456789" ?Z "Z") ("12345678" ?界 "界")
                  ("1234567890" ?x "x") ("abc\e[D" ?b "\e[@b")))
    (ert-info ((format "Echo %S" case))
      (should (equal (apply #'emacsvox-eat-test--type case) (list (cadr case)))))))

(ert-deftest emacsvox-eat-input-waits-through-nonprinting-updates ()
  "A title, partial escape or cursor shape can arrive before the real echo."
  (dolist (reply '(("\e]0;working\a" "x")
                   ("\e]" "0;working\a" "x")
                   ("\e[?25l" "\e[?25hx")))
    (should (equal (emacsvox-eat-test--type "$ " ?x reply) '(?x))))
  (dolist (reply '(("\e]0;working\a" expire "x")
                   ("\e[D" "x")
                   ("z" "x")
                   ("\e[?1049h" "\e[?1049lx")))
    (should-not (emacsvox-eat-test--type "$ " ?x reply))))

(ert-deftest emacsvox-eat-input-skips-unrelated-changes ()
  "A redraw, movement or different response is insufficient evidence of echo."
  (dolist (case '(("$ x" ?x ("\e]0;title\a" expire)) ("$ xy" ?x "\e[D")
                  ("$ x" ?x "\e7\e[2;1Hasync\e8")
                  ("$ " ?x "Z") ("$ " f2 "menu")
                  ("$ " ?x "x" nil t) ("\e[?1049hApp" ?x "x")))
    (ert-info ((format "Unmatched %S" case))
      (should-not (apply #'emacsvox-eat-test--type case)))))

(ert-deftest emacsvox-eat-input-respects-disabled-character-echo ()
  "Typing preferences apply independently of automatic output."
  (should-not (emacsvox-eat-test--type "$ " ?x "x" t)))

(ert-deftest emacsvox-eat-space-speaks-only-the-character ()
  "A correlated Space never falls back to speaking the prompt and line."
  (cl-letf (((symbol-function 'emacsvox-speak-line)
             (lambda () (ert-fail "Space spoke the whole line"))))
    (should (equal (emacsvox-eat-test--type "$ a" ?\s " ") '(32)))
    (should (equal (emacsvox-eat-test--type "prompt> a" ?\s " ") '(32)))))

(defun emacsvox-eat-test--echo-space (prompt input chars words &optional reply keys)
  "Capture feedback after INPUT following PROMPT in a ten-column terminal.
INPUT is a rendered string or a sequence of (EVENT . RESPONSE) pairs.
CHARS and WORDS select the independent echo preferences.  KEYS defaults
to one Space.  REPLY overrides the rendered response to KEYS with
one string or a list of separate updates.  Numbers in the list advance
the simulated clock by that many seconds."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-character-echo chars
                  emacsvox-word-echo words)
      ;; A busy test runner must not turn an immediate echo into a late reply.
      (let ((clock (symbol-function 'float-time)) (now (float-time)) speech)
        (unwind-protect
            (cl-letf (((symbol-function 'float-time)
                       (lambda (&optional time) (if time (funcall clock time) now)))
                      ((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char speech)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech))))
              (eat-term-resize eat-terminal 10 5)
              (eat-term-process-output eat-terminal prompt)
              (eat-term-redisplay eat-terminal)
              (goto-char (eat-term-display-cursor eat-terminal))
              (setq emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (dolist (step (cond ((listp input) input)
                                  ((> (length input) 0)
                                   (list (cons (aref input 0) input)))))
                (eat-self-input 1 (car step))
                (emacsvox-eat-test--deliver-queued-output (cdr step)))
              (setq speech nil)
              (mapc (lambda (key) (eat-self-input 1 key)) (or keys " "))
              (dolist (update (if (consp reply) reply (list (or reply keys " "))))
                (if (numberp update)
                    (cl-incf now update)
                  (emacsvox-eat-test--deliver-queued-output update)))
              (nreverse speech))
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-input-tracks-wrapped-words-after-scrolling ()
  "Keep the prompt out of word echo as typing scrolls earlier rows away."
  (let ((prompt "1\r\n2\r\n3\r\n4\r\n$ "))
    (dolist (eat-term-scrollback-size '(131072 28))
      (dolist (case '(("xxxxxxxx build" "build")
                      ("xxxx wrapped_word" "wrapped_word")
                      ("xxxxxxxx build next" "next")
                      ("xxxxxx界 build" "build")))
        (ert-info ((format "Scrollback %S, input %s" eat-term-scrollback-size (car case)))
          (should (equal
                   (emacsvox-eat-test--echo-space prompt (car case) nil t)
                   (cdr case)))))
      (should (equal
               (emacsvox-eat-test--echo-space prompt "xxxx " nil t nil "build ")
               '("build")))
      (should-not
       (emacsvox-eat-test--echo-space prompt "xxxx " nil t "wrong " "build ")))
    ;; Trimming the entire scrolled row preserves the old display position.
    (let ((eat-term-scrollback-size 23))
      (should (equal (emacsvox-eat-test--echo-space prompt "xxxxxxxx build" nil t)
                     '("build"))))
    ;; More text leaves than arrives in this single grouped echo.
    (let ((eat-term-scrollback-size 20))
      (should (equal (emacsvox-eat-test--echo-space
                      "123456789\r\n2\r\n3\r\n4\r\n$ " "xxxx " nil t nil "build ")
                     '("build"))))
    ;; Insufficient retained text cannot confirm where input began.
    (let ((eat-term-scrollback-size 5))
      (should-not (emacsvox-eat-test--echo-space prompt "xxxxxxxx build" nil t)))))

(ert-deftest emacsvox-eat-wrapped-word-echo-requires-a-timely-space ()
  "Keep the last word through a scroll, but reject a late Space."
  (let ((eat-term-scrollback-size 28)
        (prompt "1\r\n2\r\n3\r\n4\r\n$ "))
    (should (equal (emacsvox-eat-test--echo-space
                    prompt "xxxxxxxx build next" nil t '(0.5 " "))
                   '("next")))
    (should-not (emacsvox-eat-test--echo-space
                 prompt "xxxxxxxx build next" nil t '(0.51 " ")))))

(ert-deftest emacsvox-eat-typing-recovers-after-interrupt ()
  "An interrupted command can end without Return and leave a new prompt."
  (dolist (prompt '("$ " "1\r\n2\r\n3\r\n4\r\n$ "))
    (let ((steps '((?o . "old") (?\C-c . "^C\r\nnew> "))))
      (should (equal (emacsvox-eat-test--echo-space
                      prompt (append steps '((?g . "go"))) nil t)
                     '("go")))
      (should (equal (emacsvox-eat-test--echo-space prompt steps nil t nil "go ")
                     '("go")))
      (should (equal (emacsvox-eat-test--echo-space prompt steps t nil nil "abc")
                     '("abc")))))
  ;; Another program might ignore the interrupt and keep the same input.
  (should (equal (emacsvox-eat-test--echo-space
                  "$ " '((?g . "go") (?\C-c . "\e]0;title\a")) nil t)
                 '("go"))))

(ert-deftest emacsvox-eat-input-echo-at-an-immediate-wrap ()
  "The last echoed cell can precede a wrap and a cursor at column zero."
  (dolist (case '(("123456789" ?x "x \r") ("12345678" ?界 "界 \r")))
    (should (equal (apply #'emacsvox-eat-test--type case) (list (cadr case)))))
  (should (equal (emacsvox-eat-test--echo-space "$ " "command" nil t "  \r")
                 '("command")))
  (should (equal (emacsvox-eat-test--echo-space "$ " "com" nil t "mand  \r" "mand ")
                 '("command")))
  (should-not (emacsvox-eat-test--type "123456789" ?x "x\r\n"))
  (should-not (emacsvox-eat-test--type "123456789" ?x "\e[8mx\e[0m \r"))
  (should-not (emacsvox-eat-test--echo-space "$ " "command" nil t " \r\n")))

(ert-deftest emacsvox-eat-space-completes-a-word-on-a-wrapped-blank ()
  "Bash can prefill a blank and then move over it in response to Space."
  (dolist (chars '(nil t))
    (should (equal (emacsvox-eat-test--echo-space "$ " "go build \r" chars t)
                   '("build"))))
  ;; Neither a hard break nor a move through the middle of the row
  ;; confirms a word, even when both forms of typing echo are enabled.
  (dolist (case '(("go build\r\n \r" t t)
                  ("build \e[D" t t)
                  ("go build \r" t nil)
                  ("go build  \r" t t "\e[2C")
                  ("go build \r" t t "\e[C" "x")
                  ("go build \r" t t "\e[C" "x ")
                  ("go build\e[8m \e[0m\r" t t "\e[C")
                  ("go build \r" t t "\e[C" "  ")))
    (should-not (apply #'emacsvox-eat-test--echo-space "$ " case))))

(ert-deftest emacsvox-eat-space-echoes-only-a-visible-input-word ()
  "Word echo has precedence at a verified Space and works without key echo."
  (dolist (case '(("$ " "build" t t ("build"))
                  ("Name" "build" nil t ("build"))
                  ("$ " "build" t nil (32))
                  ("$ " "build" nil nil nil)
                  ("$ " "café" t t ("café"))
                  ("$ " "界" t t ("界"))
                  ("$ " "file_id" t t ("file_id"))
                  ("$ " "wrap_here" t t ("wrap_here"))
                  ("$ " "12345678" t t ("12345678"))
                  ("1234567890" "build" nil t ("build"))
                  ("1234567890\r\n$ " "build" nil t ("build"))
                  ("$ " "123456界" nil t ("123456界"))
                  ("$ " "wrapped_word" nil t ("wrapped_word"))
                  ("$ " "two words" t t ("words"))
                  ("Name" "" t t (32))
                  ("$ " "build " t t (32))
                  ("$ " "build!" t t (32))
                  ("$ " "\e[8mhidden\e[0m" nil t nil)
                  ("$ " "a\e[8mb\e[0mc" t t (32))))
    (pcase-let ((`(,prompt ,input ,chars ,words ,expected) case))
      (ert-info ((format "Echo case %S" case))
        (should (equal (emacsvox-eat-test--echo-space prompt input chars words)
                       expected))))))

(ert-deftest emacsvox-eat-space-never-echoes-an-unrelated-response ()
  "An unrelated reply ending in a space is not a completed input word."
  (should-not (emacsvox-eat-test--echo-space "Name" "" nil t "other "))
  (should-not (emacsvox-eat-test--echo-space "$ " "12345678" nil t "\r\n "))
  (should-not (emacsvox-eat-test--echo-space "$ " "build" nil t " response "))
  (should-not (emacsvox-eat-test--echo-space "$ " "build" nil t "\r$ wrong ")))

(ert-deftest emacsvox-eat-input-groups-only-matching-visible-echoes ()
  "Combine rapid echoed keys once, with independent word and character echo."
  (dolist (case '(("" "abc" t nil ("abc"))
                  ("" "abc" nil t nil)
                  ("" "abc" nil nil nil)
                  ("" "   " t nil ("3 spaces"))
                  ("" "build " nil t ("build"))
                  ("" "bee dee " nil t ("bee dee"))
                  ("" "bee dee " t t ("bee dee"))
                  ("" "bee dee" nil t ("bee"))
                  ("bu" "ild " nil t ("build")) ; codespell:ignore bu
                  ("bu" "ild go" t t ("build go")) ; codespell:ignore bu
                  ("bu" "ild go" t nil ("ild go")) ; codespell:ignore bu
                  ("" "two   words " nil t ("two words"))
                  ("" "café 界 " nil t ("café 界"))
                  ("" "wrapped_word " nil t ("wrapped_word"))
                  ("" "abc " nil t nil "xyz ")
                  ("" "abc " nil t nil "ab ")
                  ("" "abc " nil t nil "\e[8mabc\e[0m ")
                  ("" "abc" t nil nil "\e[8mabc\e[0m")
                  ;; A real line break starts output of its own.
                  ("" "abc " nil t ("c ") "ab\r\nc ")
                  ("bu" "ild --flag " t t ("build --flag")) ; codespell:ignore bu
                  ("a" "-b " t t ("-b"))))
    (pcase-let ((`(,prior ,keys ,chars ,words ,expected . ,reply) case))
      (ert-info ((format "Echo group %S" case))
        (should (equal
                 (emacsvox-eat-test--echo-space "$ " prior chars words (car reply) keys)
                 expected))))))

(ert-deftest emacsvox-eat-grouped-input-survives-separate-screen-updates ()
  "A split echo can confirm all pending keys without repeating a prefix."
  (dolist (case '(("build " ("build" " ") nil t ("build"))
                  ("bee dee " ("bee " "dee" " ") nil t ("bee dee"))
                  ("abc" ("a" "b" "c") t nil ("abc"))
                  ("aba" ("a" "ba") t nil ("aba"))
                  ("café 界 " ("caf" "é 界" " ") nil t ("café 界")) ; codespell:ignore caf
                  ("wrapped_word " ("wrap" "ped_" "word ") nil t ("wrapped_word"))
                  ("echo " ("ec" "\e]0;title\a" "ho ") nil t ("echo"))
                  ("echo " ("ac" "ho ") nil t nil)
                  ("echo " ("\e[8mec\e[0m" "ho ") nil t nil)))
    (pcase-let ((`(,keys ,updates ,chars ,words ,expected) case))
      (ert-info ((format "Echo updates %S" case))
        (should (equal (emacsvox-eat-test--echo-space "$ " "" chars words updates keys)
                       expected))))))

(ert-deftest emacsvox-eat-input-concealed-echo-stays-silent ()
  "Do not disclose a concealed echo or announce a redacted blank as input."
  (should-not (emacsvox-eat-test--type "$ " ?Z "\e[8mZ\e[0m"))
  (should-not (emacsvox-eat-test--type "$ " ?\s "\e[8m \e[0m")))

(ert-deftest emacsvox-eat-prompt-navigation-reads-only-visible-text ()
  "A prompt reached in scrollback cannot disclose concealed cells."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (ems--interactive-fn-name 'eat-previous-shell-prompt)
          speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p) #'always)
                    ((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _) (push text speech))))
            (eat-term-resize eat-terminal 40 2)
            (eat-term-process-output
             eat-terminal "A界> \e[8mHIDDEN\e[0m end\r\none\r\ntwo\r\n")
            (eat-term-redisplay eat-terminal)
            (goto-char (point-min))
            (should (< (point) (eat-term-display-beginning eat-terminal)))
            (emacsvox--advice-eat-previous-shell-prompt-after)
            (should (equal speech '("A界>        end"))))
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-asynchronous-update-has-no-immediate-cursor-speech ()
  "Process output without recent input waits for semantic quiesced delivery."
  (with-temp-buffer
    (insert "background result")
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal)
          (emacsvox-terminal--pending-screen-diff '(:changes (text)))
          events)
      (cl-letf (((symbol-function 'emacsvox-eat--live-p) #'always)
                ((symbol-function 'emacsvox-terminal--observe-screen) #'ignore)
                ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) (point-marker)))
                ((symbol-function 'emacsvox-speak-line)
                 (lambda () (push '(line) events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (char) (push (list 'char char) events))))
        (emacsvox-eat-update-hook))
      (should-not events))))

(ert-deftest emacsvox-eat-input-recording-excludes-submit-and-completion ()
  "Raw actions and Tab clear echo state; printable input remains correlated."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal))
      (emacsvox--advice-eat-self-input-before 1 ?x)
      (should (= (cadr emacsvox-terminal--recent-input) ?x))
      (dolist (event
               `(8 10 11 13 127 linefeed return backspace delete deletechar
                 ,(aref (kbd "M-d") 0)))
        (setq emacsvox-terminal--recent-input '(0 ?x 9999999999.0))
        (emacsvox--advice-eat-self-input-before 1 event)
        (should-not emacsvox-terminal--recent-input))
      (cl-letf (((symbol-function 'emacsvox-eat--live-p) #'always)
                ((symbol-function 'eat-term-display-cursor)
                 (lambda (_terminal) nil)))
        (emacsvox--advice-eat-self-input-before 1 ?\t))
      (should-not emacsvox-terminal--recent-input))))

(ert-deftest emacsvox-eat-raw-input-actions-normalize-without-content ()
  "Return and deletion events normalize without retaining their raw event."
  (dolist (event '(10 13 linefeed return))
    (should (eq (emacsvox-terminal--raw-input-action event) 'submit)))
  (dolist (event '(127 backspace C-backspace))
    (should (eq (emacsvox-terminal--raw-input-action event) 'backspace)))
  (dolist (event '(?\C-w ?\C-u ?\M-\d M-backspace))
    (should (eq (emacsvox-terminal--raw-input-action event) 'backward-kill)))
  (should (eq (emacsvox-terminal--raw-input-action ?\C-d) 'delete-or-eof))
  (dolist (event '(delete deletechar C-delete M-deletechar))
    (should (eq (emacsvox-terminal--raw-input-action event) 'delete)))
  (dolist (event `(11 ,(aref (kbd "C-k") 0) ,(aref (kbd "M-d") 0)))
    (should (eq (emacsvox-terminal--raw-input-action event) 'kill)))
  (dolist (event '(nil 8 tab escape ?x))
    (should-not (emacsvox-terminal--raw-input-action event))))

(ert-deftest emacsvox-eat-raw-input-parses-fresh-key-symbols ()
  "Raw input actions do not depend on a previously parsed key event."
  (dolist (case '(("return" . submit) ("C-backspace" . backspace)
                  ("M-deletechar" . delete) ("tab" . nil)))
    (ert-info ((car case))
      (should (eq (emacsvox-terminal--raw-input-action (make-symbol (car case)))
                  (cdr case))))))

(ert-deftest emacsvox-eat-raw-deletion-cannot-speak-adjacent-screen-text ()
  "A deletion key clears the legacy character-correlation path."
  (with-temp-buffer
    (insert "secret-adjacent-text")
    (let ((emacsvox-terminal--generation 3)
          (emacsvox-terminal--pending-screen-diff '(:changes (text)))
          events)
      (emacsvox--advice-eat-self-input-before 1 'backspace)
      (cl-letf (((symbol-function 'emacsvox-speak-line)
                 (lambda () (push 'line events)))
                ((symbol-function 'emacsvox-speak-this-char)
                 (lambda (character) (push character events))))
        (emacsvox-terminal--speak-input-correlated-update (point) nil emacsvox-terminal--pending-screen-diff))
      (should-not emacsvox-terminal--recent-input)
      (should-not events))))

(ert-deftest emacsvox-eat-ambiguous-deletion-is-action-only-and-semantic ()
  "An ambiguous rendered deletion produces a replaceable tone transaction."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 7)
          (emacsvox-terminal--deletion-intent
           '(:generation 7 :serial 3 :action backspace
             :transported t :deadline 9999999999.0))
          submission)
      (cl-letf (((symbol-function 'emacsvox-terminal--raw-input-feedback-eligible-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-terminal--expire-deletion (current-buffer) 7 3))
      (should-not emacsvox-terminal--deletion-intent)
      (should-not emacsvox-terminal--deletion-timer)
      (should
       (equal
        (plist-get submission :facts)
        '(:role command-input
          :command-interaction-kind shell
          :events (object-changed)
          :command-input-origin current
          :edit-operation deletion)))
      (should (eq (plist-get submission :module) 'eat))
      (should (eq (plist-get submission :occasion) 'edit))
      (should (eq (plist-get submission :delivery-policy) 'replaceable))
      (let ((key (plist-get submission :replacement-key)))
        (should (eq (car key) 'eat))
        (should (eq (cadr key) 'deletion))
        (should (integerp (nth 2 key)))
        (should (= (nth 3 key) 7)))
      (setq emacsvox-terminal--deletion-intent
            '(:generation 7 :serial 4 :action delete
              :transported t :deadline 9999999999.0)
            submission nil)
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-terminal--expire-deletion (current-buffer) 7 3))
      (should (= (plist-get emacsvox-terminal--deletion-intent :serial) 4))
      (should-not submission)
      (emacsvox-terminal--cancel-deletion))))

(ert-deftest emacsvox-eat-alternate-editing-follows-verified-terminal-input ()
  "Opt in for one shell inside an application display without enabling output."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-character-echo t
                  emacsvox-word-echo t)
      (let (feedback)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char feedback)))
                      ((symbol-function 'emacsvox-speak-edit-operation)
                       (lambda (operation) (push operation feedback)))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest _) (push 'cue feedback)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text feedback))))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 5)
              (cl-labels
                  ((send (keys output)
                     (setq feedback nil)
                     (mapc (lambda (key) (eat-self-input 1 key)) keys)
                     (when output (emacsvox-eat-test--deliver-queued-output output))
                     (emacsvox-terminal--expire-deletion
                      (current-buffer) emacsvox-terminal--generation emacsvox-terminal--deletion-serial)
                     (nreverse feedback)))
                (send nil "\e[?1049h\e[5;1H[session]\e[H$ ")
                (should-not (send "a" "a"))
                (should-not (send [left] "\b"))
                (should-not (send [delete] "\e[K"))
                (should (emacsvox-eat-toggle-alternate-screen-editing))
                (should (equal (send "bee" "bee") '("bee")))
                (should (equal (send " " " ") '("bee")))
                (should (equal (send "x" "x") '(?x)))
                (should (equal (send [left] "\b") '("x")))
                (should (equal (send [right] "\e[C") '("End of terminal row")))
                (should (equal (send [left] "\b") '("x")))
                (should (equal (send (kbd "M-b") "\e[4D") '("bee")))
                (should (equal (send (kbd "M-f") "\e[3C") '("bee")))
                (should (equal (send [right] "\e[C") '("x")))
                (should (equal (send [delete] "\e[K") '(deletion ?x)))
                (should (equal (send "\C-w" "\e[4D\e[K") '("bee ")))
                (should-not (send [backspace] nil))
                (should-not (send [delete] "\e[5;1HUpdated\e[1;3H"))
                (should-not (send "x" "extra x"))
                (should-not (send "y" "\e[8my\e[m"))
                (should-not (send nil "\r\nquiet output\r\n$ "))
                (eat-self-input 1 ?z)
                (should-not (emacsvox-eat-toggle-alternate-screen-editing 0))
                (should-not (send nil "z"))
                (should (emacsvox-eat-toggle-alternate-screen-editing 1))
                (let ((emacsvox-eat-application-profile 'vim))
                  (should-not (emacsvox-terminal--raw-input-feedback-eligible-p)))
                (let ((emacsvox-terminal--secure-input-active-p t))
                  (should-not (emacsvox-terminal--raw-input-feedback-eligible-p)))
                (emacsvox-terminal--advance-generation)
                (should (eq emacsvox-terminal--alternate-screen-editing 'automatic))))
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-raw-input-feedback-requires-safe-main-screen ()
  "Raw key feedback requires selected live-follow, main, and nonsecure state."
  (with-temp-buffer
    (emacsvox-terminal--attach emacsvox-eat--adapter)
    (let ((eat-terminal 'terminal)
          selected-p live-p alternate-p following-p)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () selected-p))
                ((symbol-function 'eat-term-live-p)
                 (lambda (_terminal) live-p))
                ((symbol-function 'eat-term-in-alternative-display-p)
                 (lambda (_terminal) alternate-p))
                ((symbol-function 'emacsvox-terminal--following-live-p)
                 (lambda () following-p)))
        (setq selected-p t live-p t alternate-p nil following-p t)
        (should (emacsvox-terminal--raw-input-feedback-eligible-p))
        (setq emacsvox-terminal--secure-input-active-p t)
        (should-not (emacsvox-terminal--raw-input-feedback-eligible-p))
        (setq emacsvox-terminal--secure-input-active-p nil selected-p nil)
        (should-not (emacsvox-terminal--raw-input-feedback-eligible-p))
        (setq selected-p t live-p nil)
        (should-not (emacsvox-terminal--raw-input-feedback-eligible-p))
        (setq live-p t alternate-p t)
        (should-not (emacsvox-terminal--raw-input-feedback-eligible-p))
        (setq alternate-p nil following-p nil)
        (should-not (emacsvox-terminal--raw-input-feedback-eligible-p))
        (setq eat-terminal nil following-p t)
        (should-not (emacsvox-terminal--raw-input-feedback-eligible-p))))))

(ert-deftest emacsvox-eat-ineligible-raw-input-stays-silent ()
  "Alternate, background, scrollback, and protected raw input is app-owned."
  (let (transported)
    (cl-letf (((symbol-function 'emacsvox-terminal--raw-input-feedback-eligible-p)
               (lambda () nil))
              ((symbol-function 'emacsvox-terminal--capture-screen)
               (lambda () (ert-fail "ineligible input captured the screen")))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (&rest _) (ert-fail "ineligible input spoke")))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest _) (ert-fail "ineligible input cued"))))
      (dolist (event '(return backspace delete))
        (emacsvox--advice-eat-self-input-around
         (lambda (count delivered-event)
           (push (list count delivered-event) transported))
         1 event)))
    (should
     (equal
      (nreverse transported)
      '((1 return) (1 backspace) (1 delete))))))

(ert-deftest emacsvox-eat-deletion-arms-only-after-successful-transport ()
  "Deletion observation is silent until transport and cancels on failure."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 4)
          transported)
      (cl-letf (((symbol-function 'emacsvox-terminal--raw-input-feedback-eligible-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--capture-screen)
                 (lambda () (emacsvox-eat-test--screen "$ abc" 30 4)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (&rest _) (ert-fail "transport spoke early")))
                ((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest _) (ert-fail "transport cued early"))))
        (should
         (eq
          (emacsvox--advice-eat-self-input-around
           (lambda (count event)
             (should emacsvox-terminal--deletion-intent)
             (should-not
              (plist-get emacsvox-terminal--deletion-intent :transported))
             (setq transported (list count event))
             'sent)
           1 'backspace)
          'sent))
      (should (equal transported '(1 backspace)))
      (should (plist-get emacsvox-terminal--deletion-intent :transported))
      (should (timerp emacsvox-terminal--deletion-timer))
      (emacsvox-terminal--cancel-deletion)
      (cl-letf (((symbol-function 'emacsvox-terminal--raw-input-feedback-eligible-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--capture-screen)
                 (lambda () (emacsvox-eat-test--screen "$ abc" 30 4))))
        (should-error
         (emacsvox--advice-eat-self-input-around
          (lambda (&rest _) (error "transport failed"))
          1 'delete)))
      (should-not emacsvox-terminal--deletion-intent)
      (should-not emacsvox-terminal--deletion-timer)))))

(ert-deftest emacsvox-eat-observed-deletion-fails-closed ()
  "No echo, unrelated row changes, and concealed cells are never guessed."
  (let* ((old
          '(:generation 2 :text "$ x" :rows ("$ x") :styles nil
            :cursor-offset 3 :cursor-row 0 :cursor-column 3
            :alternate-screen nil))
         (intent (list :action 'backspace :count 1 :screen old)))
    (should-not (emacsvox-terminal--observed-deleted-text intent old))
    (should-not
     (emacsvox-terminal--observed-deleted-text
      intent
      '(:generation 2 :text "changed\n$  " :rows ("changed" "$  ")
        :styles nil :cursor-offset 11 :cursor-row 1 :cursor-column 2
        :alternate-screen nil)))
    (setf (plist-get old :styles) '((2 3 (:traits (concealed)))))
    (should-not
     (emacsvox-terminal--observed-deleted-text
      intent
      '(:generation 2 :text "$  " :rows ("$  ") :styles nil
        :cursor-offset 2 :cursor-row 0 :cursor-column 2
        :alternate-screen nil)))))

(ert-deftest emacsvox-eat-delete-before-repeated-characters ()
  "Anchor a forward removal at the cursor even when the next cell matches."
  (dolist (case '(("$ book" "$ bok" 3 "o")
                  ("$ aabb" "$ abb " 2 "a")
                  ("$ two  spaces" "$ two spaces" 5 " ")
                  ("$ 本本a" "$ 本a" 2 "本")
                  ("$ book" "$ bot" 3 nil)
                  ("$ book" "$ bok" 2 nil)
                  ("$  x" "$ x" 2 nil concealed)))
    (pcase-let* ((`(,before ,after ,cursor ,expected . ,concealed) case)
                 (old (emacsvox-eat-test--screen before))
                 (new (emacsvox-eat-test--screen after)))
      (dolist (screen (list old new))
        (setf (plist-get screen :cursor-offset) cursor
              (plist-get screen :cursor-column) cursor))
      (when concealed
        (setf (plist-get old :styles) '((2 3 (:traits (concealed))))))
      (should (equal (emacsvox-terminal--observed-deleted-text
                      (list :action 'delete :count 1 :screen old) new)
                     expected)))))

(ert-deftest emacsvox-eat-observed-forward-kills-speak-only-removed-text ()
  "Observed M-d and C-k edits return their exact same-row removals."
  (let ((old
         '(:generation 2 :text "$ echo alpha beta "
           :rows ("$ echo alpha beta ") :styles nil
           :cursor-offset 13 :cursor-row 0 :cursor-column 13
           :alternate-screen nil)))
    (should
     (equal
      (emacsvox-terminal--observed-deleted-text
       (list :action 'kill :count 1 :screen old)
       '(:generation 2 :text "$ echo alpha  " :rows ("$ echo alpha  ")
         :styles nil :cursor-offset 13 :cursor-row 0 :cursor-column 13
         :alternate-screen nil))
      "beta"))
    (setf (plist-get old :cursor-offset) 7
          (plist-get old :cursor-column) 7)
    (should
     (equal
      (emacsvox-terminal--observed-deleted-text
       (list :action 'kill :count 1 :screen old)
       '(:generation 2 :text "$ echo " :rows ("$ echo ") :styles nil
         :cursor-offset 7 :cursor-row 0 :cursor-column 7
         :alternate-screen nil))
      "alpha beta"))))

(ert-deftest emacsvox-eat-repeated-backspace-names-rendered-order ()
  "A repeated Backspace names bounded characters in deletion order."
  (should
   (equal
    (emacsvox-terminal--deleted-text-content
     "aBc" '(:action backspace :count 3))
    "c B a")))

(ert-deftest emacsvox-eat-real-backspace-speaks-rendered-deletion ()
  "Real EAT Backspace speaks the deleted cell after its rendered update."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-backspace*"))
        terminal sent submissions action-submissions feedback)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (eat-mode)
          (setq terminal (eat-term-make buffer (point-min))
                eat-terminal terminal)
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text sent)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ abA")
            (eat-term-redisplay terminal))
          (goto-char (eat-term-display-cursor terminal))
          (set-window-point (selected-window) (point))
          (setq emacsvox-terminal--screen-snapshot
                (emacsvox-terminal--capture-screen))
          (cl-letf
              (((symbol-function 'emacsvox-speak-edit-operation)
                (lambda (operation) (push operation feedback)))
               ((symbol-function 'tts-letter)
                (lambda (letter) (push letter feedback)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (list content arguments) submissions)))
               ((symbol-function 'emacsvox-aural-submit-actions)
                (lambda (&rest arguments)
                  (push arguments action-submissions))))
            (eat-self-input 1 'return)
            (should (equal sent '("\r")))
            (should-not submissions)
            (setq sent nil)
            (eat-self-input 1 'backspace)
            (should (equal sent '("\177")))
            (should-not submissions)
            (should-not feedback)
            (should
             (plist-get emacsvox-terminal--deletion-intent :transported))
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\b \b")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst))
          (should-not action-submissions)
          (should-not emacsvox-terminal--deletion-intent)
          (should-not emacsvox-terminal--deletion-timer)
          (should-not submissions)
          (should (equal (nreverse feedback) '(deletion "A"))))
      (with-current-buffer buffer
        (emacsvox-terminal--cancel-quiescence)
        (emacsvox-terminal--cancel-deletion))
      (when (and terminal (eat-term-live-p terminal))
        (let ((inhibit-read-only t)) (eat-term-delete terminal)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun emacsvox-eat-test--shell-edit (input key response &optional quote)
  "Send KEY through EAT after INPUT and return transport and RESPONSE feedback.
With QUOTE, use the semi-character quoted input command."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let (sent feedback)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char feedback)))
                      ((symbol-function 'emacsvox-speak-edit-operation)
                       (lambda (operation) (push operation feedback)))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest _) (push 'cue feedback)))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (when-let* ((op (plist-get (plist-get args :facts) :edit-operation)))
                           (push op feedback))
                         (push text feedback))))
              (eat-term-set-parameter eat-terminal 'input-function
                                      (lambda (_term bytes) (push bytes sent)))
              (if quote (eat-semi-char-mode) (eat-char-mode))
              (eat-term-resize eat-terminal 80 6)
              (eat-term-process-output eat-terminal input)
              (eat-term-redisplay eat-terminal)
              (goto-char (eat-term-display-cursor eat-terminal))
              (setq emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen)
                    feedback nil)
              (if quote
                  (progn
                    (should (eq (key-binding (kbd "C-u")) 'universal-argument))
                    (should (eq (key-binding (kbd "C-q")) 'eat-quoted-input))
                    (cl-letf (((symbol-function 'read-event) (lambda (&rest _) key)))
                      (call-interactively #'eat-quoted-input)))
                (should (eq (key-binding (vector key)) 'eat-self-input))
                (eat-self-input 1 key))
              (should-not feedback)
              (when response
                (emacsvox-eat-test--deliver-queued-output response))
              (emacsvox-terminal--expire-deletion
               (current-buffer) emacsvox-terminal--generation emacsvox-terminal--deletion-serial)
              (list (apply #'concat (nreverse sent)) (nreverse feedback)))
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-shell-edit-confirms-visible-removals ()
  "Use rendered removals for shell editing, preserving EAT transport."
  (dolist (key '(?\C-w ?\M-\d M-backspace))
    (should (equal (emacsvox-eat-test--shell-edit
                    "$ two words" key "\e[5D\e[K")
                   (list (if (eq key ?\C-w) "\C-w" "\e\177") '(deletion "words")))))
  (dolist (quote '(nil t))
    (should (equal (emacsvox-eat-test--shell-edit
                    "$ left right\e[5D" ?\C-u "\e[5D\e[5P" quote)
                   '("\C-u" (deletion "left ")))))
  (should (equal (emacsvox-eat-test--shell-edit "$ book\e[3D" ?\C-d "\e[P")
                 '("\C-d" (deletion ?o)))))

(ert-deftest emacsvox-eat-deletions-include-the-last-cell-before-wrap ()
  "At the right edge EAT can leave the visual cursor on the erased cell."
  (let ((prefix (make-string 76 ?x)))
    (dolist (erase '("\b \b" "\b\e[K"))
      (should (equal (cadr (emacsvox-eat-test--shell-edit
                            (concat prefix " las") 'backspace erase))
                     '(deletion ?s))))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix " las") ?\C-w "\r\e[77C\e[K"))
                   '(deletion "las")))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix "  界") 'backspace "\r\e[78C\e[K"))
                   '(deletion ?界)))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix " la\e[8ms\e[m") 'backspace "\b\e[K"))
                   '(cue)))))

(ert-deftest emacsvox-eat-deletions-cross-confirmed-wraps-only ()
  "Bash can park the cursor on a continuation row just after the last cell."
  (let ((prefix (concat (make-string 77 ?x) " "))
        (erase "\r\e[K\e[A\e[78C\e[K"))
    (should (equal (cadr (emacsvox-eat-test--shell-edit
                          (concat prefix "la \r") 'backspace "\r\e[K\e[A\e[79C\e[K"))
                   '(deletion ?a)))
    (dolist (key '(?\C-w ?\M-\d))
      (should (equal (cadr (emacsvox-eat-test--shell-edit (concat prefix "last") key erase))
                     '(deletion "last"))))
    ;; A full row followed by a real newline can look identical.
    (dolist (text '("la\r\nst" "l\e[8ma\e[mst" "la\e[8ms\e[mt"))
      (should-not (cadr (emacsvox-eat-test--shell-edit
                         (concat prefix text) ?\C-w erase))))
    (should-not (cadr (emacsvox-eat-test--shell-edit
                       (concat prefix "last") ?\C-w (concat erase "\e[HX\e[1;79H"))))))

(ert-deftest emacsvox-eat-shell-edit-needs-proof-of-deletion ()
  "No deletion cue on silence or EOF.  An unrelated reply remains audible."
  (dolist (key '(?\C-w ?\C-u ?\C-d ?\M-\d M-backspace))
    (should-not (cadr (emacsvox-eat-test--shell-edit "$ " key nil))))
  (should (equal (cadr (emacsvox-eat-test--shell-edit "$ " ?\C-d "\r\nfinished\r\n"))
                 '("finished")))
  (should-not (cadr (emacsvox-eat-test--shell-edit
                     "$ \e[8mhidden\e[0m" ?\C-w "\e[6D\e[K"))))

(ert-deftest emacsvox-eat-real-delete-speaks-rendered-deletion ()
  "Real EAT Delete speaks the cell removed at the rendered cursor."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-delete*"))
        terminal sent submissions action-submissions feedback)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (eat-mode)
          (setq terminal (eat-term-make buffer (point-min))
                eat-terminal terminal)
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text sent)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ abc\e[2D")
            (eat-term-redisplay terminal))
          (goto-char (eat-term-display-cursor terminal))
          (set-window-point (selected-window) (point))
          (setq emacsvox-terminal--screen-snapshot
                (emacsvox-terminal--capture-screen))
          (cl-letf
              (((symbol-function 'emacsvox-speak-edit-operation)
                (lambda (operation) (push operation feedback)))
               ((symbol-function 'tts-letter)
                (lambda (letter) (push letter feedback)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push (list content arguments) submissions)))
               ((symbol-function 'emacsvox-aural-submit-actions)
                (lambda (&rest arguments)
                  (push arguments action-submissions))))
            (eat-self-input 1 'delete)
            (should (equal sent '("\e[3~")))
            (should-not submissions)
            (should-not feedback)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\e[P")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst))
          (should-not action-submissions)
          (should-not emacsvox-terminal--deletion-intent)
          (should-not submissions)
          (should (equal (nreverse feedback) '(deletion "b"))))
      (with-current-buffer buffer
        (emacsvox-terminal--cancel-quiescence)
        (emacsvox-terminal--cancel-deletion))
      (when (and terminal (eat-term-live-p terminal))
        (let ((inhibit-read-only t)) (eat-term-delete terminal)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-tab-detection-accepts-raw-and-symbolic-events ()
  "Control-character normalization does not disguise a raw Tab as `i'."
  (should (emacsvox-terminal--tab-event-p 9))
  (should (emacsvox-terminal--tab-event-p 'tab))
  (should-not (emacsvox-terminal--tab-event-p ?i)))

(ert-deftest emacsvox-eat-navigation-events-have-content-free-directions ()
  "Terminal navigation keys normalize without retaining typed content."
  (dolist
      (case
       '((up . up) (prior . up) (16 . up)
         (down . down) (next . down) (14 . down)
         (left . left) (home . left) (2 . left)
         (right . right) (end . right) (6 . right)
         (9 . forward) (tab . forward)
         (backtab . backward) (iso-lefttab . backward)))
    (should
     (eq (emacsvox-terminal--navigation-direction (car case)) (cdr case))))
  (dolist
      (case
       `((,(aref (kbd "M-b") 0) backward word)
         (,(aref (kbd "M-f") 0) forward word)
         (,(aref (kbd "M-<left>") 0) backward word)
         (,(aref (kbd "C-<right>") 0) forward word)))
    (should (eq (emacsvox-terminal--navigation-direction (car case)) (cadr case)))
    (should (eq (emacsvox-terminal--navigation-unit (car case)) (caddr case))))
  (should-not (emacsvox-terminal--navigation-direction ?j))
  (should-not (emacsvox-terminal--navigation-direction 'return)))

(ert-deftest emacsvox-eat-navigation-parses-fresh-key-symbols ()
  "Navigation works before Emacs has cached a symbolic event's modifiers."
  (dolist (case '(("up" up nil) ("tab" forward nil)
                  ("backtab" backward nil) ("iso-lefttab" backward nil)
                  ("M-left" backward word) ("C-right" forward word)))
    (ert-info ((car case))
      ;; Uninterned symbols have no event parsing cache, even in GUI builds.
      (should (eq (emacsvox-terminal--navigation-direction (make-symbol (car case)))
                  (cadr case)))
      (should (eq (emacsvox-terminal--navigation-unit (make-symbol (car case)))
                  (caddr case))))))

(ert-deftest emacsvox-eat-meta-word-navigation-speaks-rendered-span ()
  "Meta-word motion is navigation and speaks its exact rendered span."
  (let* ((snapshot
          '(:generation 1 :text "$ git status" :rows ("$ git status")
            :cursor-offset 6 :cursor-row 0 :cursor-column 6
            :alternate-screen nil))
         (backward
          '(:cursor-moved t :old-rows ("$ git status")
            :navigation
            (:generation 1 :direction backward :unit word
             :cursor-offset 12 :cursor-row 0 :cursor-column 12))))
    (should
     (equal
      (emacsvox-terminal--main-screen-navigation-text backward snapshot)
      "status"))
    (setf (plist-get snapshot :cursor-offset) 12
          (plist-get snapshot :cursor-column) 12
          (plist-get (plist-get backward :navigation) :direction) 'forward
          (plist-get (plist-get backward :navigation) :cursor-offset) 6
          (plist-get (plist-get backward :navigation) :cursor-column) 6)
    (should
     (equal
      (emacsvox-terminal--main-screen-navigation-text backward snapshot)
      "status"))))

(ert-deftest emacsvox-eat-navigation-distinguishes-the-last-cell-from-row-end ()
  "The logical cursor can move while EAT keeps it on the last visible cell."
  (let ((prefix (concat (make-string 76 ?x) " ")))
    (dolist (case '(("las" ?\M-b "\e[1;78H" "las")
                    ("las\e[1;78H" ?\M-f "las" "las")
                    ("las" left "\b" "s")
                    ("las\b" right "s" "End of terminal row")
                    ("las\b" right "\e[C" nil)
                    ("a界" ?\M-b "\e[1;78H" "a界")))
      (pcase-let ((`(,row ,key ,response ,speech) case))
        (ert-info ((format "%S" case))
          (should (equal (cadr (emacsvox-eat-test--shell-edit
                                (concat prefix row) key response))
                         (and speech (list speech)))))))))

(ert-deftest emacsvox-eat-word-navigation-joins-only-soft-wraps ()
  "Word movement should cross a visual wrap without splitting the word."
  (let ((prefix (concat (make-string 75 ?x) "界 ")))
    (dolist (case '(("last" "last") ("la\r\nst" "la\nst")
                    ("l\e[8ma\e[mst" "l st")))
      (let ((input (concat prefix (car case)))
            (expected (list (cadr case))))
        (should (equal (cadr (emacsvox-eat-test--shell-edit
                              input ?\M-b "\e[1;79H"))
                       expected))
        (should (equal (cadr (emacsvox-eat-test--shell-edit
                              (concat input "\e[1;79H") ?\M-f "\e[2;3H"))
                       expected))))))

(ert-deftest emacsvox-eat-meta-word-input-bypasses-legacy-line-speech ()
  "Meta-word keys record navigation instead of legacy character input."
  (with-temp-buffer
    (let ((emacsvox-terminal--generation 3)
          (emacsvox-terminal--screen-snapshot
           '(:generation 3 :text "$ git status" :rows ("$ git status")
             :cursor-offset 12 :cursor-row 0 :cursor-column 12
             :alternate-screen nil)))
      (emacsvox--advice-eat-self-input-before 1 (aref (kbd "M-b") 0))
      (should-not emacsvox-terminal--recent-input)
      (should
       (equal
        (plist-get emacsvox-terminal--recent-navigation-intent :direction)
        'backward))
      (should
       (eq (plist-get emacsvox-terminal--recent-navigation-intent :unit) 'word)))))

(ert-deftest emacsvox-eat-main-screen-navigation-requires-rendered-change ()
  "Main-screen arrows report only a compatible rendered destination."
  (let* ((snapshot
          '(:generation 1 :text "$ abc" :rows ("$ abc")
            :cursor-offset 4 :cursor-row 0 :cursor-column 4
            :alternate-screen nil))
         (left
          '(:cursor-moved t :old-rows ("$ abc")
            :navigation
            (:generation 1 :direction left :cursor-row 0 :cursor-column 5))))
    (should
     (equal
      (string-trim
       (emacsvox-terminal--main-screen-navigation-text left snapshot))
      "c"))
    (setf (plist-get left :cursor-moved) nil)
    (should-not
     (emacsvox-terminal--main-screen-navigation-text left snapshot))
    (setf (plist-get left :cursor-moved) t
          (plist-get snapshot :alternate-screen) t)
    (should-not
     (emacsvox-terminal--main-screen-navigation-text left snapshot))))

(ert-deftest emacsvox-eat-alternate-history-in-active-region ()
  "Read only the command at the same prompt, with output turned off."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "%s second=%s" layout second))
        (cl-labels ((draw (command other)
                      (emacsvox-eat-test--pane
                       layout (list "prior" (concat "host$ " command)) other second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-h screen-h)) 12 6)
           (list (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
                 (concat "\e[?1049h" (draw "" "X")) '(:wait 100) '(:speech)
                 '(:key up) (draw "echo first" "Y") '(:wait 100) '(:speech "echo first")
                 '(:key up) (draw "echo prior" "Z") '(:wait 100) '(:speech "echo prior")
                 '(:key down) (draw "echo first" "A") '(:wait 100) '(:speech "echo first")
                 '(:key down) (draw "" "B") '(:wait 100) '(:speech "Empty terminal input")
                 '(:key down) (draw "" "C") '(:wait 100) '(:speech)
                 '(:sent "\e[A\e[A\e[B\e[B\e[B"))))))))

(ert-deftest emacsvox-eat-alternate-history-at-shell ()
  "Read the settled recall even with a clock change and unchanged cursor."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h\e[6;1H[0] 0:bash* 12:00\e[Hhost$ "
         '(:wait 100) '(:speech) '(:key up) "echo " '(:wait 12) "one | cat"
         '(:wait 100) '(:speech "echo one | cat")
         '(:key ?\C-p) "\e[6;1H[0] 0:bash* 12:01\e[1;12Htwo | cat"
         '(:wait 100) '(:speech "echo two | cat")
         '(:key ?\C-n) "\e[1;12Hone | cat" '(:wait 100) '(:speech "echo one | cat")
         '(:sent "\e[A\C-p\C-n"))))

(ert-deftest emacsvox-eat-alternate-history-needs-confirmed-edit ()
  "A changed prompt, application redraw or disabled editing stays quiet."
  (dolist (case '(disabled changed-prompt other-row no-shell unchanged))
    (ert-info ((format "Case %s" case))
      (emacsvox-eat-test--replay
       40 6
       (list (lambda () (setq emacsvox-terminal--alternate-screen-editing (not (eq case 'disabled))))
             (concat "\e[?1049h\e[6;1H[0] 0:bash*\e[H"
                     (if (eq case 'no-shell) "Search " "host$ "))
             '(:wait 100) '(:speech) '(:key up)
             (pcase case
               ('changed-prompt "\e[Hnew$ unrelated")
               ('other-row "\e[2;1Houtput\e[1;7Hunrelated")
               ('unchanged "\e[1;7H")
               (_ "unrelated"))
             '(:wait 100) '(:speech) '(:sent "\e[A"))))))

(ert-deftest emacsvox-eat-main-screen-history-speaks-resulting-row ()
  "Up and Down report redrawn input without repeating the observed prompt."
  (let ((diff
         '(:text-changed t :old-rows ("$ current")
           :navigation
           (:generation 1 :direction up :cursor-row 0 :cursor-column 9
            :input-row-offset 2 :input-start-row 0)))
        (snapshot
         '(:generation 1 :text "$ git status" :rows ("$ git status")
           :cursor-offset 12 :cursor-row 0 :cursor-column 12
           :alternate-screen nil)))
    (should
     (equal
      (emacsvox-terminal--main-screen-navigation-text diff snapshot)
      "git status"))
    (setf (plist-get snapshot :text) "$ "
          (plist-get snapshot :rows) '("$ ")
          (plist-get snapshot :cursor-offset) 2
          (plist-get snapshot :cursor-column) 2)
    (should
     (equal
      (emacsvox-terminal--main-screen-navigation-text diff snapshot)
      "Empty terminal input"))))

(ert-deftest emacsvox-eat-input-start-is-recorded-and-reset-at-submit ()
  "Typed input records the prompt boundary and Return starts a new input."
  (with-temp-buffer
    (let ((emacsvox-terminal--screen-snapshot
           '(:text "prompt> " :rows ("prompt> ")
             :cursor-offset 8 :cursor-row 0 :cursor-column 8
             :alternate-screen nil)))
      (emacsvox--advice-eat-self-input-before 1 ?g)
      (should (= emacsvox-terminal--input-row-offset 8))
      (should (= emacsvox-terminal--input-start-row 0))
      (emacsvox--advice-eat-self-input-before 1 'return)
      (should-not emacsvox-terminal--input-row-offset)
      (should-not emacsvox-terminal--input-start-row))))

(ert-deftest emacsvox-eat-real-main-screen-arrows-speak-rendered-result ()
  "Real EAT Left and shell-history Up speak after terminal redisplay."
  (let ((buffer (generate-new-buffer " *emacsvox-eat-main-arrows*"))
        terminal sent submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (eat-mode)
          (setq terminal (eat-term-make buffer (point-min))
                eat-terminal terminal)
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text sent)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ abc")
            (eat-term-redisplay terminal))
          (goto-char (eat-term-display-cursor terminal))
          (set-window-point (selected-window) (point))
          (setq emacsvox-terminal--screen-snapshot
                (emacsvox-terminal--capture-screen))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions))))
            (eat-self-input 1 'left)
            (should (equal sent '("\e[D")))
            (should-not submissions)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\e[D")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (equal (string-trim (caar submissions)) "c"))
            (should
             (equal
              (plist-get (cadar submissions) :facts)
              '(:role command-input
                :command-interaction-kind shell
                :events (focus-entered)
                :command-operation command-navigation
                :command-input-origin current)))
            (setq submissions nil sent nil)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\r\e[2K$ ")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (setq emacsvox-terminal--screen-snapshot
                  (emacsvox-terminal--capture-screen))
            (eat-self-input 1 'up)
            (should (equal sent '("\e[A")))
            (should-not submissions)
            (let ((inhibit-read-only t))
              (eat-term-process-output terminal "\r\e[2K$ git status")
              (eat-term-redisplay terminal))
            (goto-char (eat-term-display-cursor terminal))
            (set-window-point (selected-window) (point))
            (emacsvox-eat-update-hook)
            (emacsvox-eat-test--finish-screen-burst)
            (should (equal (mapcar #'car submissions) '("git status")))))
      (with-current-buffer buffer
        (emacsvox-terminal--cancel-quiescence)
        (emacsvox-terminal--cancel-deletion))
      (when (and terminal (eat-term-live-p terminal))
        (let ((inhibit-read-only t)) (eat-term-delete terminal)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-bash-navigation-and-kills-omit-prompt ()
  "A real semi-char Bash speaks navigation and kills without its prompt."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash-navigation*"))
        process submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list content arguments) submissions)))
                    ((symbol-function 'ding) #'ignore))
            (unwind-protect
                (progn
                  (eat-mode)
                  (let ((process-environment
                         (cons "INPUTRC=/dev/null" process-environment)))
                    (eat-exec
                     buffer "emacsvox-eat-bash-navigation"
                     (executable-find "bash") nil
                     '("--noprofile" "--norc" "-i")))
                  (setq process (get-buffer-process buffer))
                  (eat-semi-char-mode)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-match-p
                       "bash-[^ ]+[$#] "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-term-send-string
                   eat-terminal "PS1='EATNAV> '; PROMPT_COMMAND=\n")
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> " (emacsvox-eat-test--screen-text)))))
                  (dolist (character (string-to-list "echo alpha beta "))
                    (eat-self-input 1 character))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> echo alpha beta "
                       (emacsvox-eat-test--screen-text)))))
                  (setq submissions nil)
                  (eat-self-input 1 (aref (kbd "M-b") 0))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "beta"))
                       submissions))))
                  (setq submissions nil)
                  (eat-self-input 1 (aref (kbd "M-d") 0))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "beta"))
                       submissions))))
                  (dolist (character (string-to-list "beta"))
                    (eat-self-input 1 character))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> echo alpha beta "
                       (emacsvox-eat-test--screen-text)))))
                  (eat-self-input 1 1)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (= (plist-get (emacsvox-terminal--capture-screen)
                                    :cursor-column)
                         8))))
                  (setq submissions nil)
                  (eat-self-input 1 11)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "echo alpha beta"))
                       submissions))))
                  (dolist (character (string-to-list "echo alpha beta"))
                    (eat-self-input 1 character))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> echo alpha beta"
                       (emacsvox-eat-test--screen-text)))))
                  ;; Return to the end without creating another classified
                  ;; navigation transaction, then execute the command.
                  (eat-self-input 1 5)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (= (plist-get (emacsvox-terminal--capture-screen)
                                    :cursor-offset)
                         (length (emacsvox-eat-test--screen-text))))))
                  (eat-self-input 1 'return)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATNAV> " (emacsvox-eat-test--screen-text)))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process (lambda () (null emacsvox-terminal--quiescence-timer))))
                  (setq submissions nil)
                  (eat-self-input 1 'up)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (cl-find-if
                       (lambda (submission)
                         (equal (car submission) "echo alpha beta"))
                       submissions))))
                  (should-not
                   (cl-find-if
                    (lambda (submission)
                      (string-match-p "EATNAV>" (car submission)))
                    submissions)))
              (when (and eat-terminal (eat-term-live-p eat-terminal))
                (eat-term-send-string eat-terminal "\C-u"))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(provide 'emacsvox-terminal-editing-tests)
;;; emacsvox-terminal-editing-tests.el ends here
