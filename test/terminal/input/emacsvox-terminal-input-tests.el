;;; emacsvox-terminal-input-tests.el --- Input modes, paste and protected entry  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-yank-feedback-is-target-aware ()
  "A nested EAT yank cannot duplicate its interactive xterm paste feedback."
  (let ((ems--interactive-fn-name 'eat-xterm-paste)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
               (lambda (icon) (list 'icon icon)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (push (list content arguments) submissions))))
      ;; `eat-xterm-paste' can call `eat-yank' internally.  Only the outer
      ;; command owns the interactive marker and may announce the operation.
      (emacsvox--advice-eat-yank-after "never speak this secret")
      (should (eq ems--interactive-fn-name 'eat-xterm-paste))
      (emacsvox--advice-eat-xterm-paste-after
       '(xterm-paste "never speak this secret")))
    (should
     (equal
      submissions
      '(("Pasted clipboard input"
         (:facts
          (:role command-input
           :command-interaction-kind shell
           :events (object-changed)
           :command-input-origin copied)
          :module terminal
          :occasion edit
          :compatibility-actions ((icon yank-object)))))))
    (should-not
     (string-match-p "never speak this secret"
                     (format "%S" submissions)))))

(ert-deftest emacsvox-eat-keyboard-yank-speaks-yanked-content ()
  "An interactive EAT keyboard yank presents the text sent to EAT once."
  (let ((ems--interactive-fn-name 'eat-yank)
        (eat-terminal 'terminal)
        submission)
    (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
               (lambda (icon) (list 'icon icon)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (setq submission (list content arguments)))))
      (emacsvox--advice-eat-term-send-string-as-yank-after
       eat-terminal (propertize "echo first\necho second" 'face 'bold))
      (emacsvox--advice-eat-yank-after))
    (should
     (equal
      submission
      '("echo first\necho second"
        (:facts
         (:role command-input
          :command-interaction-kind shell
          :events (object-changed)
          :command-input-origin copied)
         :module terminal
         :occasion edit
         :compatibility-actions ((icon yank-object))))))))

(ert-deftest emacsvox-eat-line-bracketed-paste-confirms-only-an-insertion ()
  "Handle the actual line-mode binding without speaking or sending the draft."
  (dolist (keep '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (eat-mode)
        (setq-local buffer-read-only nil
                    eat-terminal (eat-term-make (current-buffer) (point-min)))
        (let ((xterm-store-paste-on-kill-ring keep)
              (kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil)
              (event '(xterm-paste "private\nlines")) sent spoken)
          (unwind-protect
              (progn
                (eat-line-mode)
                (eat-term-set-parameter eat-terminal 'input-function
                                        (lambda (_ data) (push data sent)))
                (goto-char (point-max))
                (insert "before after")
                (backward-char 5)
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (text &rest _) (push text spoken))))
                  (let ((target (key-binding [xterm-paste])))
                    (pcase target
                      ('ignore
                       (funcall-interactively target event)
                       (should (equal (buffer-string) "before after"))
                       (should-not spoken))
                      ('xterm-paste
                       (funcall-interactively target event)
                       (should (equal (buffer-string) "before private\nlinesafter"))
                       (should (equal spoken '("Pasted into terminal draft")))
                       (setq spoken nil)
                       (funcall target event)
                       (should-not spoken)
                       (let ((yank-transform-functions (list (lambda (_) ""))))
                         (funcall-interactively target event)
                         (should-not spoken))
                       (let ((buffer-read-only t))
                         (should-error (funcall-interactively target event))
                         (should-not spoken)))
                      (_ (ert-fail (format "Unexpected paste command %S" target)))))
                  (should-not sent)))
            (emacsvox-terminal--clear-transient-state)
            (let ((inhibit-read-only t)) (eat-term-delete eat-terminal))))))))

(ert-deftest emacsvox-eat-keyboard-yank-presents-only-transported-text ()
  "Match the text EAT sent after yank transformations, including bracketed paste."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let ((kill-ring (list "original clipboard"))
            (interprogram-paste-function nil)
            (yank-transform-functions (list (lambda (_) "public replacement")))
            sent speech)
        (unwind-protect
            (let ((kill-ring-yank-pointer kill-ring))
              (eat-term-set-parameter eat-terminal 'input-function
                                      (lambda (_ text) (push text sent)))
              (eat-term-process-output eat-terminal "\e[?2004h")
              (cl-letf (((symbol-function 'emacsvox-aural-submit)
                         (lambda (text &rest _) (push text speech))))
                (call-interactively #'eat-yank)
                (should (equal sent '("\e[200~public replacement\e[201~")))
                (should (equal speech '("public replacement")))
                ;; Xterm paste can call eat-yank.  Only the outer command speaks.
                (let ((xterm-store-paste-on-kill-ring t)
                      (ems--interactive-fn-name 'eat-xterm-paste))
                  (eat-xterm-paste '(xterm-paste "nested clipboard")))
                (should (equal speech '("Pasted clipboard input" "public replacement")))))
          (emacsvox-terminal--clear-transient-state)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-paste-feedback-covers-every-public-entry-point ()
  "Keyboard, kill-ring, xterm, and mouse paste paths have human labels."
  (dolist (target emacsvox-eat--yank-targets)
    (let ((expected (alist-get target emacsvox-eat--yank-labels))
          (ems--interactive-fn-name target)
          (kill-ring-yank-pointer nil)
          content)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (setq content text))))
        (funcall
         (intern (format "emacsvox--advice-%s-after" target))))
      (should (stringp expected))
      (should (equal content expected)))))

(ert-deftest emacsvox-eat-paste-echo-is-not-a-progress-update ()
  "Status words in echoed input stay quiet while real progress still speaks."
  (dolist (updates '(("sample 20%") ("sample" " failed")))
    (let* ((text (apply #'concat updates))
           (events (append updates '(return "\r\nProgress 40%" "\rProgress 100%"))))
      (dolist (keyboard '(nil t))
        (should (equal (emacsvox-eat-test--paste-output text events keyboard)
                       (list (if keyboard text "Pasted clipboard input")
                             "40 percent" "100 percent")))))))

(ert-deftest emacsvox-eat-multiline-paste-echo-stays-out-of-output ()
  "Only a visible match can exclude further pasted lines from output."
  (dolist (keyboard '(nil t))
    (dolist (text '("one\ntwo\nthree" "one\n\nthree" "界\ncafé\n語"
                    "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten"
                    "one\na long row that goes past the right edge\nthree"))
      (let ((echo (string-replace "\n" "\r\n" text)))
        (should (equal (emacsvox-eat-test--paste-output
                        text (list echo 'return "\r\ntwo\r\nthree\r\n") keyboard)
                       (list (if keyboard
                                 (emacsvox-terminal--bounded-output (split-string text "\n"))
                               "Pasted clipboard input")
                             "two\nthree"))))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '(("one\r\n" "two\r\nthr" "ee")))
                 '("Pasted clipboard input")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '("one\r\ntwo\r\nthree\r\nresult\r\n"))
                 '("Pasted clipboard input" "result")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '("one\r\ntwo\r\nother\r\n"))
                 '("Pasted clipboard input" "two\nother")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '(return "one\r\ntwo\r\nfirst\r\nsecond\r\n"))
                 '("Pasted clipboard input" "first\nsecond")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '(("one\r\ntwo\r\n" "three\r\nresult\r\n"))
                  nil "\r\nprevious\r\n")
                 '("Pasted clipboard input" "previous\nresult")))
  ;; A reply can begin with the exact last line of the paste.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '("one\r\ntwo commands remain\r\n"))
                 '("Pasted clipboard input" "two commands remain")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '("\r\ntwo\r\n"))
                 '("Pasted clipboard input" "two"))))

(ert-deftest emacsvox-eat-paste-partial-echo-stays-quiet-across-bursts ()
  "A pause at any cell of a matching multiline echo does not disclose input."
  (dolist (data '(("one\ntwo\nthree" "one\ntwo\nthree")
                  ("one\n\nthree\n" "one\n\nthree\n")
                  ("界\ncafé\n語" "界\ncafé\n語")
                  ("one\n\ttwo\n" "one\n        two\n")
                  ("one\na line that will wrap at the right margin\nlast"
                   "one\na line that will wrap at the right margin\nlast")))
    (let* ((input (car data))
           (echo (cadr data))
           (chunks (mapcar (lambda (ch) (if (eq ch ?\n) "\r\n" (string ch))) echo)))
      (dolist (keyboard '(nil t))
        (let ((confirmation (if keyboard (string-replace "\t" " " input)
                              "Pasted clipboard input")))
          (should (equal (emacsvox-eat-test--paste-output
                          input (append chunks '(return "\r\nanswer\r\n")) keyboard)
                         (list confirmation "answer")))))
      (dotimes (index (1- (length chunks)))
        (let ((cut (1+ index)))
          (ert-info ((format "Split at %d of %d" cut (length chunks)))
            (should
             (equal (emacsvox-eat-test--paste-output
                     input (list (apply #'concat (seq-take chunks cut))
                                 (concat (apply #'concat (nthcdr cut chunks)) "\r\nanswer\r\n")))
                    '("Pasted clipboard input" "answer")))))))))

(ert-deftest emacsvox-eat-paste-partial-echo-preserves-independent-output ()
  "Keep earlier replies, prompts, errors and confirmed results in order."
  (dolist (entry '((("one\r\ntw" "o\r\nthree\r\nresult\r\n") "result")
                   (("one\r\nt" "imeout: ") "timeout: ")
                   (("one\r\n" "Which? ") "Which? ")
                   (("one\r\ntw" "o\r\nother\r\n") "two\nother")
                   (("one\r\ntwo\r\n" "three" return "\r\nreply\r\n") "reply")
                   (("one\r\ntw" (away) "o\r\nthree\r\nreply\r\n") "reply")))
    (should (equal (emacsvox-eat-test--paste-output "one\ntwo\nthree" (car entry)
                                          nil "\r\nprevious\r\n")
                   (list "Pasted clipboard input" "previous" (cadr entry)))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '((away "one\r\nt") "w" "o\r\nthree\r\nreply\r\n"))
                 '("Pasted clipboard input" "reply"))))

(ert-deftest emacsvox-eat-paste-echo-is-not-a-question-or-menu ()
  "Never treat echoed prompts as questions, even across separate updates."
  (dolist (content '("? Private:" "Reading 44%"
                     "? Private › - Use arrow-keys. Return to submit.\n❯   First\n    Second\n"))
    (let* ((paste (concat "one\n" content))
           (echo (string-replace "\n" "\r\n" paste)))
      (should (equal (emacsvox-eat-test--paste-output paste (list echo))
                     '("Pasted clipboard input")))
      (should (equal (emacsvox-eat-test--paste-output
                      (concat paste "more")
                      (list echo "more" 'return "\r\n? Real question: "))
                     '("Pasted clipboard input" "Real question:"))))))

(ert-deftest emacsvox-eat-paste-echo-with-an-early-key ()
  "A key arriving during the paste must not expose its continuation."
  (dolist (updates '(("one\r\ntw" return "o\r\nthree\r\nanswer")
                     ("one\r\ntw" ?x "o\r\nth" "reex\r\nanswer")
                     ("one\r\ntw" ?\C-c "^C\r\nanswer")))
    (should (equal (emacsvox-eat-test--paste-output "one\ntwo\nthree" updates)
                   '("Pasted clipboard input" "answer")))))

(ert-deftest emacsvox-eat-paste-echo-survives-scrollback-trimming ()
  "Do not replay trimmed paste fragments or lose the following result."
  (let ((eat-term-scrollback-size 16))
    (dolist (last '("" "\n"))
      (let* ((line "wide 界 text that wraps in a narrow terminal")
             (paste (concat (string-join (make-list 15 line) "\n") last))
             (echo (mapcar (lambda (s) (string-replace "\n" "\r\n" s))
                           (seq-partition paste 17)))
             (reply (if (string-empty-p last) "\r\nresult\r\n" "result\r\n")))
        (should (equal (emacsvox-eat-test--paste-output paste (append echo (list 'return reply)))
                       '("Pasted clipboard input" "result")))))))

(ert-deftest emacsvox-eat-paste-echo-cannot-satisfy-a-completion ()
  "Tab during an echo stays quiet.  The next normal completion still speaks."
  (dolist (key '(tab 9 up backspace))
    (should (equal (emacsvox-eat-test--paste-output
                    "one\ntwo\nthree"
                    (list "one\r\ntw" key "o\r\nthree" 'return
                          "\r\n$ cd sr" 'tab "c/"))
                   '("Pasted clipboard input" "$ cd sr" "src/"))))
  ;; A navigation key adds no input to the blank row after a final newline.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\n" '("one\r\ntw" tab "o\r\n" return "answer\r\n"))
                 '("Pasted clipboard input" "answer"))))

(ert-deftest emacsvox-eat-overlapping-paste-echoes ()
  "Keep successive pastes private across a split echo and preserve the reply."
  (dolist (updates '(((paste "X\nY") "one\r\ntwo\r\nthreeX\r\nY" return "\r\nresult")
                     ("one\r\ntw" (paste "X\nY") "o\r\nthree" "X\r\nY" return "\r\nresult")
                     ("one\r\ntw" (paste "X\n? Private:")
                      "o\r\nth" "reeX\r\n" "? Pri" "vate:" return "\r\nresult")
                     ("one\r\ntw" (paste "X\nY\n") "o\r\nthreeX\r\nY\r\n" return "result")))
    (should (equal (emacsvox-eat-test--paste-output "one\ntwo\nthree" updates)
                   '("Pasted clipboard input" "Pasted clipboard input" "result"))))
  (should (equal
           (emacsvox-eat-test--paste-output
            "one\ntwo\nthree"
            '("one\r\ntw" (paste "X\nY") (paste "Z\nlast")
              "o\r\nthreeX\r\n" "YZ\r\nlast\r\nresult"))
           '("Pasted clipboard input" "Pasted clipboard input" "Pasted clipboard input" "result"))))

(ert-deftest emacsvox-eat-paste-echo-with-tab-stops ()
  "Recognise tabs expanded at the prompt and on subsequent rows."
  (dolist (keyboard '(nil t))
    (dolist (pair '(("\tone\ntwo\n" "      one\r\ntwo\r\n")
                    ("one\n\ttwo\n" "one\r\n        two\r\n")
                    ("echo\tone\necho\ttwo\n" "echo  one\r\necho    two\r\n")
                    ("a\t\tb\n界\tc\n" "a             b\r\n界      c\r\n")))
      (let* ((text (car pair))
             (echo (cadr pair))
             (expected (list (if keyboard
                                 (string-replace "\t" " " text)
                               "Pasted clipboard input")
                             "first\nlast")))
        (dolist (chunks (list echo (list (substring echo 0 -2) "\r\n")))
          (should (equal (emacsvox-eat-test--paste-output
                          text (list chunks 'return "first\r\nlast\r\n") keyboard)
                         expected))))))
  ;; Similar spacing alone does not prove this was an echo.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n\ttwo\n" '("one\r\n       two\r\n"))
                 '("Pasted clipboard input" "       two"))))

(ert-deftest emacsvox-eat-paste-echo-after-an-interruption ()
  "Keep only the verified paste out of speech when automatic feedback resumes."
  (dolist (pause '((away) mute (away "one\r\ntw") (away "one\r\n" "tw")))
    (let* ((echo (if (cdr-safe pause) "o\r\nthree" "one\r\ntwo\r\nthree"))
           (events (list pause (concat echo "\r\nreply\r\n"))))
      (ert-info ((format "Pause %S" pause))
        (should (equal (emacsvox-eat-test--paste-output
                        "one\ntwo\nthree" events)
                       (append '("Pasted clipboard input")
                               (when (eq pause 'mute)
                                 '("Terminal automatic feedback disabled"
                                   "Terminal automatic feedback enabled"))
                               '("reply")))))))
  ;; Do not restore a discarded line count when the paste matches.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '((away) "one\r\ntwo\r\nthree\r\nreply\r\n")
                  nil "\r\nolder\r\n")
                 '("Pasted clipboard input" "reply")))
  ;; A different reply and background results must keep their usual treatment.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\nthree" '((away) "one\r\ntwo\r\nother\r\n"))
                 '("Pasted clipboard input" "two\nother")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo" '((away "one\r\ntwo\r\nolder\r\n") "reply\r\n"))
                 '("Pasted clipboard input" "reply"))))

(ert-deftest emacsvox-eat-paste-result-after-an-interruption ()
  "Return can still start a reply on the empty row after switching terminals."
  (dolist (echo '(("one\r\ntwo\r\n" (away)) ((away "one\r\ntwo\r\n"))
                  ("one\r\ntwo\r\n" mute) ((away) "one\r\ntwo\r\n")))
    (ert-info ((format "Sequence %S" echo))
      (should (equal (car (last (emacsvox-eat-test--paste-output
                                 "one\ntwo\n"
                                 (append echo '(return "first\r\nlast\r\n")))))
                     "first\nlast"))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\ntwo\n" '("one\r\ntwo\r\n" (away "new> ")
                                 return "input\r\nreply\r\n"))
                 '("Pasted clipboard input" "reply"))))

(ert-deftest emacsvox-eat-paste-ending-in-newline-keeps-first-reply ()
  "Return after the empty final row of a paste can start a result there."
  (dolist (keyboard '(nil t))
    (dolist (text '("echo ok\n" "echo first\necho next\n" "echo ok\n\n"))
      (let ((result (if (string-match-p "next" text) "first\nnext" "ok")))
        (should (equal
                 (cdr (emacsvox-eat-test--paste-output
                       text (list (string-replace "\n" "\r\n" text) 'return
                                  (concat (string-replace "\n" "\r\n" result)
                                          "\r\n$ "))
                       keyboard))
                 (list (concat result "\n$ ")))))))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n" '("one\r\n" "\e]0;title\a" return "answer\r\n"))
                 '("Pasted clipboard input" "answer")))
  ;; New input on that row still belongs to the command.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n" '("one\r\n" ?x return "x\r\nanswer\r\n"))
                 '("Pasted clipboard input" "answer")))
  (should (equal (emacsvox-eat-test--paste-output
                  "one\n" '("one\r\n" "new prompt " return "input\r\nanswer\r\n"))
                 '("Pasted clipboard input" "new prompt " "answer"))))

(ert-deftest emacsvox-eat-paste-redraw-keeps-the-following-results ()
  "Bash can repaint a submitted paste in pieces before printing results."
  (dolist (text '("one\ntwo\nthree" "one\ntwo\n"))
    (let* ((echo (string-replace "\n" "\r\n" text))
           (redraw (concat "\e[2A\r$ " echo
                           (unless (string-suffix-p "\n" text) "\r\n")
                           "first\r\nlast\r\n$ ")))
      (dolist (split '(4 8 12 14 17))
        (ert-info ((format "Redraw of %S split at %d" text split))
          (should (equal (emacsvox-eat-test--paste-output
                          text (list echo 'return
                                     (list (substring redraw 0 split)
                                           (substring redraw split))))
                         '("Pasted clipboard input" "first\nlast\n$ ")))))
      ;; For a long paste Bash can clear the screen and move the prompt
      ;; before drawing the command again. The first result is still new.
      (should (equal (emacsvox-eat-test--paste-output
                      text (list (list "\e[2J$ one\r\n" (substring echo 5))
                                 'return (list (substring redraw 0 8)
                                               (substring redraw 8)))
                      nil "\r\nprevious\r\n$ ")
                     '("Pasted clipboard input" "first\nlast\n$ ")))
      ;; An unrelated replacement never proves that the input row is empty.
      (should (equal (emacsvox-eat-test--paste-output
                      text '("\e[2Jother\r\n" return "input\r\nanswer\r\n"))
                     '("Pasted clipboard input" "answer")))
      ;; Clearing or resetting the screen still loses the old boundary.
      (dolist (clear '("\e[2J\e[H" "\ec"))
        (should (equal (emacsvox-eat-test--paste-output
                        text (list echo 'return
                                   (list "\e[2A" clear "new\r\nmenu\r\n$ ")))
                       '("Pasted clipboard input")))))))

(ert-deftest emacsvox-eat-paste-redraw-pads-shorter-lines ()
  "Bash can move up through a blank row before repainting a paste."
  (dolist (example '(("one\n\nthree" "\e[A\e[A\r$ one\r\n\r\n\rthree\r\n")
                     ("one\nverylonglast" "\e[A\r$ one\r\nverylonglast\r\n")))
    (let* ((text (car example))
           (echo (string-replace "\n" "\r\n" text))
           (paint (concat (cadr example) "first\r\nlast\r\n$ ")))
      (dolist (split '(0 3 6 10 14))
        (ert-info ((format "Redraw of %S split at %d" text split))
          (let ((chunks (if (zerop split) paint
                          (list (substring paint 0 split) (substring paint split)))))
            (should (equal (emacsvox-eat-test--paste-output
                            text (list echo 'return chunks))
                           '("Pasted clipboard input" "first\nlast\n$ "))))))))
  ;; A new screen can also move the old boundary by inserting text.
  (should (equal (emacsvox-eat-test--paste-output
                  "one\nverylonglast"
                  '("one\r\nverylonglast" return
                    "\e[A\r$ changed\r\nverylonglast\r\nmenu\r\n$ "))
                 '("Pasted clipboard input"))))

(ert-deftest emacsvox-eat-mouse-paste-protects-the-clicked-terminal ()
  "Select the destination before excluding a mouse paste from output speech."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let* ((destination (current-buffer))
             (event (list 'mouse-2 (list (selected-window) 1 '(1 . 1) 0)))
             (other (split-window-below))
             sent speech)
        (unwind-protect
            (cl-letf (((symbol-function 'gui-get-primary-selection)
                       (lambda () "sample"))
                      ((symbol-function 'gui-get-selection)
                       (lambda (&rest _) "sample"))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech))))
              (eat-term-set-parameter eat-terminal 'input-function
                                      (lambda (_ text) (push text sent)))
              (eat-semi-char-mode)
              (emacsvox-eat-test--deliver-queued-output "$ ")
              (dolist (target '(eat-mouse-yank-primary eat-mouse-yank-secondary))
                (with-temp-buffer
                  (set-window-buffer other (current-buffer))
                  (select-window other)
                  (let ((origin (current-buffer)))
                    (setq sent nil speech nil)
                    (funcall-interactively target event)
                    (should (eq destination (current-buffer)))
                    (should (equal sent '("sample")))
                    (emacsvox-eat-test--deliver-queued-output "sample")
                    (should (equal speech
                                   (list (alist-get target emacsvox-eat--yank-labels))))
                    (should-not (buffer-local-value
                                 'emacsvox-terminal--output-skip-row-p origin))
                    (emacsvox-eat-test--deliver-queued-output "\r\nreply\r\n")
                    (should (equal (car speech) "reply"))))))
          (emacsvox-terminal--clear-transient-state)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-paste-invalidates-completion-before-content-is-sent ()
  "Any terminal paste clears stale completion and character echo state."
  (with-temp-buffer
    (let ((eat-terminal 'terminal)
          (emacsvox-terminal--completion-snapshot
           '(:screen (:text "private candidate")))
          (emacsvox-terminal--completion-timer (run-at-time 60 nil #'ignore))
          (emacsvox-terminal--recent-input '(0 ?x 9999999999.0)))
      (emacsvox-eat--before-terminal-paste eat-terminal "never speak this secret")
      (should-not emacsvox-terminal--completion-snapshot)
      (should-not emacsvox-terminal--completion-timer)
      (should-not emacsvox-terminal--recent-input))))

(ert-deftest emacsvox-eat-line-history-navigation-is-native-and-target-aware ()
  "Explicit EAT line-history movement presents bounded editable input once."
  (with-temp-buffer
    (insert "prompt> ")
    (let ((input-start (point))
          (eat-terminal 'terminal)
          (selected-p t)
          submissions)
      (insert "git status")
      (cl-letf (((symbol-function 'eat-term-end)
                 (lambda (_terminal) input-start))
                ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () selected-p))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox--advice-eat-line-previous-input-after)
        (should-not submissions)
        (setq ems--interactive-fn-name 'eat-line-previous-input)
        (emacsvox--advice-eat-line-previous-input-after)
        (should (= (length submissions) 1))
        (should (equal (caar submissions) "git status"))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-input
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation history-navigation
            :command-input-origin history)))
        (should (eq (plist-get (cadar submissions) :occasion) 'navigation))
        (should
         (eq (plist-get (cadar submissions) :delivery-policy) 'replaceable))
        (setq selected-p nil
              ems--interactive-fn-name 'eat-line-previous-input)
        (emacsvox--advice-eat-line-previous-input-after)
        (should (= (length submissions) 1))))))

(ert-deftest emacsvox-eat-history-counter-does-not-compete-with-input ()
  "Real history commands speak recalled input without a counter notification."
  (require 'emacsvox-advice)
  (with-temp-buffer
    (insert "prompt> ")
    (let ((input-start (point))
          (eat-terminal 'terminal)
          (eat--line-input-ring (make-ring 3))
          (eat--line-input-ring-index nil)
          (eat--line-stored-incomplete-input nil)
          (emacsvox-speak-messages t)
          (emacsvox-last-message nil)
          (ems--message-filter "\\`unrelated filtered message\\'")
          (inhibit-message nil)
          (last-command nil)
          message-text spoken notifications)
      (insert "unfinished command")
      (ring-insert eat--line-input-ring "older command")
      (ring-insert eat--line-input-ring "newer command")
      (cl-letf (((symbol-function 'eat-term-end)
                 (lambda (_terminal) input-start))
                ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'current-message)
                 (lambda () message-text))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (emacsvox--message-around
                    (lambda ()
                      (setq message-text
                            (apply #'format-message format-string arguments)))
                    nil)))
                ((symbol-function 'emacsvox-icon) #'ignore)
                ((symbol-function 'tts-notify)
                 (lambda (text &rest _) (push text notifications)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest options)
                   (if (eq (plist-get options :lane) 'notification)
                       (push content notifications)
                     (push content spoken)))))
        (dolist (command '(eat-line-previous-input eat-line-previous-input
                           eat-line-next-input eat-line-next-input))
          (let ((ems--interactive-fn-name command))
            (funcall command 1)))
        (should (equal (nreverse spoken)
                       '("newer command" "older command" "newer command"
                         "unfinished command")))
        (should-not notifications)
        ;; The counter remains visible, and ordinary messages are still spoken.
        (should (equal message-text "Input restored"))
        (message "Unrelated message")
        (should (equal notifications '("Unrelated message")))
        (setq eat--line-input-ring (make-ring 1))
        (should-error (eat-line-previous-matching-input "." 1)
                      :type 'user-error)))))

(ert-deftest emacsvox-eat-history-isearch-presents-only-when-it-ends ()
  "EAT input-history Isearch defers feedback until its public end hook."
  (with-temp-buffer
    (insert "prompt> ")
    (let ((input-start (point))
          (eat-terminal 'terminal)
          (ems--interactive-fn-name 'eat-line-history-isearch-backward)
          submissions)
      (insert "selected history")
      (cl-letf (((symbol-function 'eat-term-end)
                 (lambda (_terminal) input-start))
                ((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox--advice-eat-line-history-isearch-backward-after)
        (should-not submissions)
        (should (memq #'emacsvox-eat--history-isearch-ended
                      isearch-mode-end-hook))
        (emacsvox-eat--history-isearch-ended)
        (should (equal (mapcar #'car submissions) '("selected history")))
        (should-not
         (memq #'emacsvox-eat--history-isearch-ended
               isearch-mode-end-hook))))))

(ert-deftest emacsvox-eat-prompt-navigation-presents-reached-line-once ()
  "Explicit EAT prompt navigation presents its reached buffer line."
  (with-temp-buffer
    (insert "old prompt> command\nresult\nnew prompt> ")
    (goto-char (point-min))
    (let ((eat-terminal 'terminal)
          (ems--interactive-fn-name 'eat-previous-shell-prompt)
          (selected-p t)
          submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () selected-p))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (emacsvox--advice-eat-previous-shell-prompt-after)
        (should (equal (mapcar #'car submissions)
                       '("old prompt> command")))
        (should
         (equal
          (plist-get (cadar submissions) :facts)
          '(:role command-prompt
            :command-interaction-kind shell
            :events (focus-entered)
            :command-operation prompt-navigation)))
        (should (eq (plist-get (cadar submissions) :occasion) 'navigation))
        (emacsvox--advice-eat-previous-shell-prompt-after)
        (should (= (length submissions) 1))
        (setq selected-p nil
              ems--interactive-fn-name 'eat-previous-shell-prompt)
        (emacsvox--advice-eat-previous-shell-prompt-after)
        (should (= (length submissions) 1))))))

(ert-deftest emacsvox-eat-reset-and-reload-feedback-is-semantic ()
  "Successful explicit reset and reload feedback use native transactions."
  (dolist (case
           '((eat-reset emacsvox--advice-eat-reset-after "Reset EAT")
             (eat-reload emacsvox--advice-eat-reload-after "Reloaded EAT")))
    (pcase-let ((`(,target ,advice ,expected) case))
      (let ((ems--interactive-fn-name target)
            submissions)
        (cl-letf (((symbol-function 'emacsvox-eat--install-advice) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (content &rest arguments)
                     (push (list content arguments) submissions))))
          (funcall advice)
          (should (equal (mapcar #'car submissions) (list expected)))
          (should
           (equal
            (plist-get (cadar submissions) :facts)
            '(:role command-interaction
              :command-interaction-kind shell
              :events (operation-completed))))
          (should (eq (plist-get (cadar submissions) :occasion)
                      'state-change)))))))

(ert-deftest emacsvox-eat-password-command-never-presents-secret-content ()
  "Protected EAT input clears snapshots and reports only its outcome."
  (with-temp-buffer
    (let ((eat-terminal 'test-terminal)
          (ems--interactive-fn-name 'eat-send-password)
          (secret "terminal-secret-sentinel")
          (emacsvox-terminal--screen-snapshot
           '(:text "terminal-secret-sentinel"))
          (emacsvox-terminal--last-screen-diff
           '(:text-change "terminal-secret-sentinel"))
          (emacsvox-terminal--last-changed-screen
           '(:text "terminal-secret-sentinel"))
          (emacsvox-terminal--last-likely-focus
           '(:kind highlight :text "terminal-secret-sentinel"))
          (emacsvox-terminal--last-focus-presentation-identity
           '(highlight "terminal-secret-sentinel"))
          (emacsvox-terminal--completion-snapshot
           '(:screen (:text "terminal-secret-sentinel")))
          (emacsvox-terminal--deletion-intent
           '(:generation 0 :serial 1 :transported t
             :screen (:text "terminal-secret-sentinel")))
          (emacsvox-terminal--deletion-timer
           (run-at-time 60 nil #'ignore))
          (emacsvox-terminal--last-completion-output
           '(:rows ("terminal-secret-sentinel")))
          (emacsvox-terminal--last-status-text "terminal-secret-sentinel")
          transported
          return-input
          submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'read-passwd)
                 (lambda (&rest _)
                   (should emacsvox-terminal--secure-input-active-p)
                   (should-not emacsvox-terminal--screen-snapshot)
                   (should-not emacsvox-terminal--completion-snapshot)
                   (should-not emacsvox-terminal--deletion-intent)
                   (should-not emacsvox-terminal--deletion-timer)
                   secret))
                ((symbol-function 'eat-term-send-string)
                 (lambda (terminal content)
                   (setq transported (list terminal content))))
                ((symbol-function 'eat-self-input)
                 (lambda (count event)
                   (setq return-input (list count event))))
                ((symbol-function 'emacsvox-aural-compatibility-icon)
                 (lambda (icon) (list 'icon icon)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest arguments)
                   (push (list content arguments) submissions))))
        (eat-send-password))
      (should (equal transported (list 'test-terminal secret)))
      (should (equal return-input '(1 return)))
      (should-not emacsvox-terminal--secure-input-active-p)
      (should-not emacsvox-terminal--screen-snapshot)
      (should-not emacsvox-terminal--last-screen-diff)
      (should-not emacsvox-terminal--last-changed-screen)
      (should-not emacsvox-terminal--last-likely-focus)
      (should-not emacsvox-terminal--last-focus-presentation-identity)
      (should-not emacsvox-terminal--completion-snapshot)
      (should-not emacsvox-terminal--deletion-intent)
      (should-not emacsvox-terminal--deletion-timer)
      (should-not emacsvox-terminal--last-completion-output)
      (should-not emacsvox-terminal--last-status-text)
      (should
       (equal
        submissions
        '(("Secure terminal input sent"
           (:facts
            (:role command-interaction
             :command-interaction-kind shell
             :events (operation-completed))
            :module terminal
            :occasion state-change
            :compatibility-actions ((icon task-done)))))))
      (should-not (string-match-p secret (format "%S" submissions))))))

(ert-deftest emacsvox-eat-password-resumes-with-fresh-output-once ()
  "Only the reply below the protected input row is automatic output."
  (dolist (case '((("\r\naccepted\r\nNext? ") ("accepted\nNext? "))
                   (("\r\nAgain? ") ("Again? "))
                   (("sample" "-input" "\r\ntry again\r\n") ("try again"))
                   (("sample-input\r\naccepted\r\n") ("accepted"))
                   (("sample-input" "\r\nnext\r\n") ("next"))
                   (("1" " 2%" "\r\nreply\r\n") ("reply"))
                   (("1" left " 2%" " 3%" "\r\nreply\r\n") ("reply") 40)
                   (("1" tab " 2%" " 3%" "\r\nreply\r\n") ("reply"))
                   (("sample" backspace "-input" "\r\nretry\r\n") ("retry"))
                   (("1" away " 2%" back " 3%" "\r\nreply\r\n") ("reply"))
                   ((away "sample\r\nreply\r\n" back) nil)
                   (("\e]51;e;B\e\\home$ \e]51;e;C\e\\") ("home$ "))
                   (("\r\n\e[8mhidden\e[0m\r\nanswer\r\n") ("      \nanswer"))))
    (with-temp-buffer
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min)))
      (let ((ems--interactive-fn-name 'eat-send-password)
            (foreground t)
            speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () foreground))
                      ((symbol-function 'emacsvox-terminal--selected-buffer-p) #'always)
                      ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech)))
                      ((symbol-function 'read-passwd) (lambda (&rest _) "sample-input"))
                      ((symbol-function 'eat-term-send-string) #'ignore)
                      ((symbol-function 'tts-stop) #'ignore))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (setq-local emacsvox-eat-prompt-feedback 'text
                          eat-enable-shell-prompt-annotation nil
                          eat-enable-auto-line-mode nil
                          eat-query-before-killing-running-terminal nil)
              (setf (eat-term-parameter eat-terminal 'ui-command-function) #'eat--handle-uic)
              (emacsvox-eat--install-prompt-observer)
              (eat-term-resize eat-terminal (or (nth 2 case) 20) 5)
              ;; Use the queue so EAT applies the terminal field between
              ;; updates, including halfway through a wrapped echo.
              (emacsvox-eat-test--deliver-queued-output "Secure input> ")
              (setq speech nil)
              (eat-send-password)
              (should-not emacsvox-terminal--screen-snapshot)
              (should (equal speech '("Secure terminal input sent")))
              (setq speech nil)
              (dolist (chunk (car case))
                (pcase chunk
                  ('away (setq foreground nil) (emacsvox-terminal--check-foreground))
                  ('back (setq foreground t))
                  ((or 'left 'tab 'backspace)
                   (eat-self-input 1 chunk)
                   (should-not emacsvox-terminal--completion-snapshot)
                   (should-not emacsvox-terminal--deletion-intent))
                  (_ (emacsvox-eat-test--deliver-queued-output chunk))))
              (should (equal (nreverse speech) (cadr case)))
              (setq speech nil)
              (emacsvox-eat-test--deliver-queued-output "\r\nmore\r\n")
              (should (equal speech '("more"))))
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-protect-unfinished-input-on-alternate-screen ()
  "An editing key must not speak a protected echo inside a multiplexer."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (eat-mode)
      (setq-local buffer-read-only nil
                  eat-terminal (eat-term-make (current-buffer) (point-min))
                  emacsvox-terminal--alternate-screen-editing t
                  emacsvox-character-echo t)
      (let (speech)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text speech)))
                      ((symbol-function 'emacsvox-speak-this-char)
                       (lambda (char) (push char speech)))
                      ((symbol-function 'read-passwd) (lambda (&rest _) "sample"))
                      ((symbol-function 'tts-stop) #'ignore))
              (eat-term-set-parameter eat-terminal 'input-function #'ignore)
              (eat-semi-char-mode)
              (eat-term-resize eat-terminal 40 5)
              (emacsvox-eat-test--deliver-queued-output "\e[?1049hEnter: ")
              (call-interactively #'eat-send-password)
              (setq speech nil)
              (emacsvox-eat-test--deliver-queued-output "sample")
              (eat-self-input 1 ?\C-w)
              (emacsvox-eat-test--deliver-queued-output "\e[6D\e[K")
              (should-not speech)
              (should-not emacsvox-terminal--screen-snapshot)
              (emacsvox-eat-test--deliver-queued-output "\r\nnext> ")
              (eat-self-input 1 ?a)
              (emacsvox-eat-test--deliver-queued-output "a")
              (should (equal speech '(?a)))
              ;; Leaving the application is a boundary even without a newline.
              (call-interactively #'eat-send-password)
              (emacsvox-eat-test--deliver-queued-output "\e[?1049l")
              (should emacsvox-terminal--screen-snapshot)
              (should-not (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)))
          (emacsvox-terminal--clear-transient-state)
          (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-terminal-protected-send-cannot-clear-a-new-process ()
  "A child restarted during a protected send owns its own screen."
  (with-temp-buffer
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p) #'always)
                ((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest _) (setq spoken t))))
        (should (eq 'sent
                    (emacsvox-terminal--protect-input
                     (lambda ()
                       (should emacsvox-terminal--secure-input-active-p)
                       (emacsvox-terminal--advance-generation)
                       (emacsvox-terminal--publish-views '(:text "new session") nil)
                       'sent)
                     t))))
      (should-not spoken)
      (should-not (emacsvox-terminal--protected-row-p))
      (should (equal (plist-get emacsvox-terminal--screen-snapshot :text) "new session")))))

(ert-deftest emacsvox-eat-password-cancellation-clears-secure-state ()
  "A quit from protected input is re-signalled after content-free cleanup."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'eat-send-password)
          (emacsvox-terminal--screen-snapshot '(:text "stale secret"))
          submissions
          quit-seen)
      (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                 (lambda () t))
                ((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (condition-case nil
            (emacsvox--advice-eat-send-password-around
             (lambda ()
               (should emacsvox-terminal--secure-input-active-p)
               (signal 'quit nil)))
          (quit (setq quit-seen t))))
      (should quit-seen)
      (should-not emacsvox-terminal--secure-input-active-p)
      (should-not emacsvox-terminal--screen-snapshot)
      (should
       (equal
        submissions
        '(("Secure terminal input cancelled"
           (:role command-interaction
            :command-interaction-kind shell
            :events (state-changed))
           state-change close-object)))))))

(ert-deftest emacsvox-eat-secure-input-suppresses-screen-observation ()
  "Terminal updates during protected input cannot capture or speak content."
  (with-temp-buffer
    (let ((emacsvox-terminal--secure-input-active-p t)
          (emacsvox-terminal--screen-snapshot '(:text "stale secret"))
          (emacsvox-terminal--recent-input '(0 ?s 9999999999.0)))
      (cl-letf (((symbol-function 'emacsvox-eat--install-bell-observer)
                 #'ignore)
                ((symbol-function 'emacsvox-terminal--observe-screen)
                 (lambda () (ert-fail "secure update captured the screen")))
                ((symbol-function 'emacsvox-terminal--speak-input-correlated-update)
                 (lambda (&rest _)
                   (ert-fail "secure update reached input speech"))))
        (emacsvox-eat-update-hook))
      (should emacsvox-terminal--secure-input-active-p)
      (should-not emacsvox-terminal--screen-snapshot)
      (should-not emacsvox-terminal--recent-input))))

(ert-deftest emacsvox-eat-terminal-selection-policy-never-speaks-payloads ()
  "Real EAT OSC 52 policy stays independent from speech and screen retention."
  (skip-unless (executable-find "cat"))
  (should (default-value 'eat-enable-kill-from-terminal))
  (should-not (default-value 'eat-enable-yank-to-terminal))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-selection*"))
        (remote-text "emacsvox-remote-selection-sentinel")
        (local-text "emacsvox-local-kill-sentinel")
        process terminal outgoing submissions)
    (unwind-protect
        (with-current-buffer buffer
          (eat-mode)
          (eat-exec
           buffer "emacsvox-eat-selection" (executable-find "cat") nil nil)
          (setq process (get-buffer-process buffer)
                terminal eat-terminal)
          ;; Preserve EAT's configured selection callback while capturing only
          ;; bytes that a permitted OSC 52 read sends back to the peer.
          (eat-term-set-parameter
           terminal 'input-function
           (lambda (_terminal text) (push text outgoing)))
          (let ((inhibit-read-only t))
            (eat-term-process-output terminal "$ ready")
            (eat-term-redisplay terminal))
          (setq emacsvox-terminal--screen-snapshot
                (emacsvox-terminal--capture-screen))
          (let ((kill-ring '("original kill"))
                (kill-ring-yank-pointer nil))
            (setq kill-ring-yank-pointer kill-ring)
            (cl-labels
                ((deliver
                  (payload)
                  (let ((inhibit-read-only t))
                    (eat-term-process-output terminal payload)
                    (eat-term-redisplay terminal))
                  (emacsvox-eat-update-hook)))
              (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                         (lambda () t))
                        ((symbol-function 'emacsvox-terminal--following-live-p)
                         (lambda () t))
                        ((symbol-function 'emacsvox-aural-submit)
                         (lambda (content &rest arguments)
                           (push (list content arguments) submissions))))
                (let ((eat-enable-kill-from-terminal nil))
                  (deliver
                   (format
                    "\e]52;c;%s\e\\"
                    (base64-encode-string remote-text t)))
                  (should (equal kill-ring '("original kill"))))
                (let ((eat-enable-kill-from-terminal t))
                  (deliver
                   (format
                    "\e]52;c;%s\e\\"
                    (base64-encode-string remote-text t)))
                  (should (equal (car kill-ring) remote-text)))
                (setq outgoing nil)
                (let ((eat-enable-yank-to-terminal nil))
                  (deliver "\e]52;c;?\e\\")
                  (should (equal outgoing '("\e]52;c;\e\\"))))
                (kill-new local-text)
                (setq outgoing nil)
                (let ((eat-enable-yank-to-terminal t))
                  (deliver "\e]52;c;?\e\\")
                  (should
                   (equal
                    outgoing
                    (list
                     (format
                      "\e]52;c;%s\e\\"
                      (base64-encode-string local-text t))))))))
            (should-not submissions)
            (let ((retained
                   (format
                    "%S"
                    (list emacsvox-terminal--screen-snapshot
                          emacsvox-terminal--last-screen-diff
                          emacsvox-terminal--last-changed-screen
                          emacsvox-terminal--last-completion-output
                          emacsvox-terminal--last-status-text))))
              (should-not (string-match-p (regexp-quote remote-text) retained))
              (should-not (string-match-p (regexp-quote local-text) retained)))
            (should-not
             (string-match-p
              (regexp-opt (list remote-text local-text))
              (buffer-substring-no-properties (point-min) (point-max))))))
      (when (and process (process-live-p process))
        (delete-process process)
        (accept-process-output process 0.1))
      (when (and terminal (eat-term-live-p terminal))
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (eat-term-delete terminal))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-mode-feedback-is-human-and-semantic ()
  "Eat mode feedback describes the resulting input mode without Lisp names."
  (let ((ems--interactive-fn-name 'eat-line-mode)
        submission)
    (cl-letf (((symbol-function 'emacsvox-aural-compatibility-icon)
               (lambda (icon) (list 'icon icon)))
              ((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest arguments)
                 (setq submission (list content arguments)))))
      (emacsvox--advice-eat-line-mode-after))
    (should
     (equal
      submission
      '("Line input mode"
        (:facts
         (:role command-interaction
          :command-interaction-kind shell
          :events (state-changed))
         :module terminal
         :occasion state-change
         :compatibility-actions ((icon button))))))))

(ert-deftest emacsvox-eat-toggle-mode-feedback-includes-resulting-state ()
  "EAT feature toggles say whether their human-readable state is enabled."
  (let ((ems--interactive-fn-name 'eat-blink-mode)
        (eat-blink-mode t)
        submissions)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (content &rest _)
                 (push content submissions))))
      (emacsvox--advice-eat-blink-mode-after)
      (setq eat-blink-mode nil
            ems--interactive-fn-name 'eat-blink-mode)
      (emacsvox--advice-eat-blink-mode-after))
    (should
     (equal
      (nreverse submissions)
      '("Terminal blinking enabled" "Terminal blinking disabled")))))

(ert-deftest emacsvox-eat-failed-keys-do-not-claim-a-redraw ()
  "Ignore a matching later repaint if the terminal failed to send the key."
  (let ((emacsvox-character-echo t) (emacsvox-word-echo nil))
    (dolist (example '((?\t "c/") (?x "x") (left "\e[D")))
      (ert-info ((format "Key %S" (car example)))
        (emacsvox-eat-test--replay
         40 6
         (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ cd sr"
               '(:wait 100) '(:speech)
               (lambda ()
                 (eat-term-set-parameter
                  eat-terminal 'input-function (lambda (&rest _) (error "Failed send")))
                 (should-error (eat-self-input 1 (car example))))
               (cadr example) '(:wait 150) '(:speech) '(:sent "")))))))

(ert-deftest emacsvox-eat-failed-line-does-not-claim-a-reply ()
  "A failed line submission cannot identify a reply on a later redraw."
  (emacsvox-eat-test--replay
   40 6
   (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ " '(:wait 100) '(:speech)
         (lambda ()
           (eat-line-mode)
           (goto-char (point-max))
           (insert "clear")
           (let ((eat-line-input-send-function (lambda () (error "Failed send"))))
             (should-error (eat-line-send-input))))
         "\e[H\e[Khost$ " '(:wait 110) '(:speech) '(:sent ""))))

(provide 'emacsvox-terminal-input-tests)
;;; emacsvox-terminal-input-tests.el ends here
