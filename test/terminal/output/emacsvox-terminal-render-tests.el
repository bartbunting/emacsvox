;;; emacsvox-terminal-render-tests.el --- Rendered output, wrapping and scrollback  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-collector-revises-an-unfinished-wrap-once ()
  "Join a soft wrap to the final preview, even if the first preview was wrong."
  (with-temp-buffer
    (let ((emacsvox-eat-running-output 'latest))
      (insert "prefix-old")
      (emacsvox-terminal--retain-output-row "first" nil)
      (emacsvox-terminal--collect-output-row 1 8 t)
      (emacsvox-terminal--cache-row 8 (point-max))
      (should (equal (emacsvox-terminal--unfinished-text) "prefix-old"))
      (should (equal (emacsvox-terminal--rendered-rows) '(1 "first")))
      (emacsvox-terminal--clear-unfinished-output)
      (delete-region 8 (point-max))
      (insert "new")
      (emacsvox-terminal--cache-row 8 (point-max))
      (emacsvox-terminal--finish-preview nil)
      (emacsvox-terminal--finish-preview nil)
      (should (equal (emacsvox-terminal--rendered-rows) '(2 "first" "prefix-new")))
      (should (equal (emacsvox-terminal--latest-completed-row) "prefix-new"))
      (should-not (emacsvox-terminal--unfinished-end))
      (should-not (emacsvox-terminal--partial-output-p)))))

(ert-deftest emacsvox-eat-collector-question-has-its-own-budget ()
  "Preserve the question after a capped reply and start the next burst fresh."
  (with-temp-buffer
    (let ((emacsvox-eat-running-output 'latest))
      (dotimes (index (+ 2 emacsvox-terminal--maximum-output-lines))
        (emacsvox-terminal--retain-output-row (number-to-string index) nil))
      (insert "Continue? ")
      (emacsvox-terminal--cache-row (point-min) (point-max))
      (let ((question (emacsvox-terminal--unfinished-text)))
        (emacsvox-terminal--finish-preview 'separate)
        (should (string-suffix-p "2 additional lines not spoken\nContinue? "
                                 (emacsvox-terminal--collected-output-text question))))
      (should (equal (emacsvox-terminal--latest-completed-row)
                     (number-to-string (1+ emacsvox-terminal--maximum-output-lines))))
      (emacsvox-terminal--clear-collected-output)
      (should-not (emacsvox-terminal--output-pending-p))
      (should-not (emacsvox-terminal--latest-completed-row))
      (emacsvox-terminal--retain-output-row "next" nil)
      (should (equal (emacsvox-terminal--collected-output-text) "next")))))

(ert-deftest emacsvox-eat-collector-repaint-requires-identical-context ()
  "Only recover a displaced output boundary when the earlier cells match."
  (dolist (pair '(("old" . 4) ("new" . 1)))
    (with-temp-buffer
      (let ((emacsvox-terminal--adapter '(:replaces-rows t)))
        (insert "old")
        (emacsvox-terminal--anchor (point))
        (emacsvox-terminal--remember-boundary)
        (erase-buffer)
        (insert (car pair) "\nresult")
        (emacsvox-terminal--restore-boundary (point-max))
        (should (= emacsvox-terminal--output-frontier (cdr pair)))
        (emacsvox-terminal--clear-output-frontier)
        (should-not emacsvox-terminal--output-frontier)))))

(ert-deftest emacsvox-eat-rendered-output-survives-screen-and-scrollback ()
  "A multi-screen burst remains bounded and useful even with zero scrollback."
  (let ((output (concat "\r\n"
                        (mapconcat (lambda (n) (format "row-%02d" n))
                                   (number-sequence 1 40) "\r\n")
                        "\r\nremote$ ")))
    (dolist (scrollback '(nil 0 20 131072))
      (let ((spoken (emacsvox-eat-test--rendered-burst
                     (list output) scrollback)))
        (should (= (length spoken) 1))
        (should (string-prefix-p "row-01\nrow-02" (car spoken)))
        (should (string-match-p "33 additional lines not spoken" (car spoken)))
        (should-not (string-match-p "remote\\|command" (car spoken)))))))

(ert-deftest emacsvox-eat-rendered-output-repeated-lines-and-empty-tail ()
  "New rows speak even when the visible screen repeats or its empty tail fills."
  (should
   (equal (emacsvox-eat-test--rendered-burst
           '("five\r\n") nil "one\r\ntwo\r\nthree\r\nfour\r\n")
          '("five")))
  (should
   (equal (emacsvox-eat-test--rendered-burst
           '("same\r\nsame\r\n") nil
           "same\r\nsame\r\nsame\r\nsame\r\n")
          '("same\nsame"))))

(ert-deftest emacsvox-eat-rendered-output-assembles-chunks-and-redacts ()
  "Completed fragments assemble once and concealed content never reaches speech."
  (should
   (equal (emacsvox-eat-test--rendered-burst
           '("\r\nfir" "st\r\nvis" "ible \e[8mSECRET\e[0m\r\n$ "))
          '("first\nvisible       \n$ "))))

(ert-deftest emacsvox-eat-rendered-output-after-blank-screen-tail ()
  "Unused rows below the cursor do not suppress later ordinary output."
  (dolist (chunks '(("\r\nspeech probe\r\n$ ")
                    ("\r" "\nspeech " "probe\r\n$ ")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    chunks nil "\e[5;40H \e[H$ printf")
                   '("speech probe\n$ "))))
  ;; Actual content below the cursor is not unused padding, even concealed.
  (dolist (tail '("old content" "\e[8mSECRET\e[0m"))
    (should-not
     (emacsvox-eat-test--rendered-burst
      '("\r\nspeech probe\r\n$ ") nil
      (concat "\e[5;1H" tail "\e[H$ printf"))))
  (dolist (output '("\e[2J\e[Hnew\r\nbody\r\n$ "
                    "\ecnew\r\nbody\r\n$ "))
    (dotimes (split (length output))
      (should-not
       (emacsvox-eat-test--rendered-burst
        (list (substring output 0 split) (substring output split))
        nil "\e[5;40H \e[H$ printf")))))

(ert-deftest emacsvox-eat-question-menu-after-interruption ()
  "Speak only freshly drawn parts of Survey and Expo menus after returning."
  (dolist (expo '(nil t))
    (let* ((question
            (concat "? Earlier question"
                    (if expo " › - Use arrow-keys. Return to submit."
                      "  [Use arrows to move, type to filter]")))
           (first (if expo "❯   First" "> First"))
           (start (concat question "\r\n"))
           (finish (if expo "\r\n    Second\r\n" "\r\n  Second\r\n\e[2A\r"))
           (menu (concat start first finish)))
      (dolist (width '(96 36))
        (dolist (cut (list 0 11 (length question) (length start)
                           (+ (length start) (1- (length first)))
                           (+ (length start) (length first))))
          (ert-info ((format "Expo %S, width %s, split %d" expo width cut))
            (emacsvox-eat-test--replay
             width 12
             (list
              "$ setup\r\n" '(:wait 100) '(:speech "$ setup")
              (lambda ()
                (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () nil)))
                  (emacsvox-terminal--check-foreground)
                  (when (> cut 0)
                    (emacsvox-eat-test--deliver-queued-output (substring menu 0 cut))))
                (emacsvox-terminal--check-foreground))
              '(:speech) (substring menu cut) '(:wait 100)
              (cond ((zerop cut) '(:speech "Earlier question First"))
                    ((<= cut (length start)) '(:speech "First"))
                    (t '(:speech)))
              '(:key down)
              (concat "\e[H\e[J" start
                      (if expo "    First\r\n❯   Second\r\n" "  First\r\n> Second\r\n\e[A\r"))
              '(:wait 100) '(:speech "Second") '(:sent "\e[B")))))))))

(ert-deftest emacsvox-eat-question-menu-after-muted-heading ()
  "Keep an old heading quiet across several updates and read a fresh menu fully."
  (dolist (mode '(mute pause))
    (emacsvox-eat-test--replay
     88 12
     (list
      (if (eq mode 'mute) #'emacsvox-eat-toggle-autospeak #'emacsvox-eat-toggle-interpretation-pause)
      (if (eq mode 'mute) '(:speech "Terminal automatic feedback disabled")
        '(:speech "Terminal speech paused"))
      "? Earlier question  [Use arrows to move, type to filter]\r\n"
      '(:wait 100) '(:speech)
      (if (eq mode 'mute) #'emacsvox-eat-toggle-autospeak #'emacsvox-eat-toggle-interpretation-pause)
      (if (eq mode 'mute) '(:speech "Terminal automatic feedback enabled")
        '(:speech "Terminal speech resumed"))
      "> Fi" '(:wait 15) "rst\r\n  Second\r\n\e[2A\r"
      '(:wait 100) '(:speech "First")
      "\e[H\e[J? New question  [Use arrows to move, type to filter]\r\n> Third\r\n  Last\r\n\e[2A\r"
      '(:wait 100) '(:speech "New question Third")))))

(ert-deftest emacsvox-eat-question-menu-entry-and-arrows ()
  "The glab 1.53 Survey menu speaks its question and changed selection."
  ;; Captured from a disposable configuration, without starting authentication.
  (dolist (width '(100 40))
    (with-temp-buffer
      (let ((eat-terminal (emacsvox-eat-test--make-terminal)) spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () t))
                      ((symbol-function 'emacsvox-terminal--following-live-p) (lambda () t))
                      ((symbol-function 'emacsvox-terminal--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-term-resize eat-terminal width 24)
              (eat-term-process-output eat-terminal "$ glab auth login")
              (eat-term-redisplay eat-terminal)
              (setq-local emacsvox-terminal--generation 1
                          emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
              (emacsvox-terminal--output-input-boundary)
              (emacsvox-eat-test--deliver-screen
               eat-terminal
               (concat "\r\n- Logging into example.invalid\r\n"
                       "\e7\e[?25l\e8\e[0G\e[2K"
                       "? How would you like to sign in?  [Use arrows to move, type to filter]\r\n"
                       "> Token\r\n  Web\r\n\e7\e[1A\e[0G\e[1A\e[0G"))
              (should (equal spoken '("How would you like to sign in? Token")))
              (setq spoken nil)
              (emacsvox-eat-test--deliver-screen
               eat-terminal
               (concat "\e8\e[0G\e[2K\e[1A\e[0G\e[2K\e[1A\e[0G\e[2K"
                       (if (= width 40) "\e[1A\e[0G\e[2K" "")
                       "\e[1A\e[0G\e[2K"
                       "? How would you like to sign in?  [Use arrows to move, type to filter]\r\n"
                       "  Token\r\n> Web\r\n\e7\e[1A\e[0G")
               'down)
              (should (equal spoken '("Web"))))
          (emacsvox-terminal--cancel-quiescence)
          (emacsvox-terminal--clear-output-frontier)
          (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-expo-menu-entry-and-split-arrow-redraw ()
  "Speak the Expo choice once, even after an intermediate terminal resize."
  (dolist (width '(40 120))
    (with-temp-buffer
      (let ((eat-terminal (emacsvox-eat-test--make-terminal)) spoken)
        (unwind-protect
            (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () t))
                      ((symbol-function 'emacsvox-terminal--following-live-p) (lambda () t))
                      ((symbol-function 'emacsvox-terminal--submit)
                       (lambda (text &rest _) (push text spoken))))
              (eat-term-resize eat-terminal width 24)
              (setq-local emacsvox-terminal--generation 1
                          emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
              (cl-labels ((menu (second)
                            (concat "\e[H? Register your devices? › - Use arrow-keys. Return to submit.\r\n"
                                    (if second "    " "❯   ")
                                    "Website - generates a registration URL for your devices\r\n"
                                    (if second "❯   " "    ")
                                    "Developer Portal - imports registered devices\r\n"
                                    "    Exit\r\n")))
                (emacsvox-eat-test--deliver-screen eat-terminal (menu nil))
                (should (equal spoken '("Register your devices? Website")))
                (setq spoken nil)
                (emacsvox--advice-eat-self-input-before 1 'down)
                (eat-term-resize eat-terminal width 22)
                (emacsvox-eat-test--deliver-screen eat-terminal "")
                (should-not spoken)
                (emacsvox-eat-test--deliver-screen eat-terminal (menu t))
                (emacsvox-eat-test--deliver-screen eat-terminal (menu t))
                (should (equal spoken '("Developer Portal")))
                (setq spoken nil)
                (emacsvox--advice-eat-self-input-before 1 'up)
                (eat-term-resize eat-terminal width 24)
                (emacsvox-eat-test--deliver-screen eat-terminal (menu nil))
                (should (equal spoken '("Website")))))
          (emacsvox-terminal--cancel-quiescence)
          (emacsvox-terminal--clear-output-frontier)
          (when (eat-term-live-p eat-terminal) (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-expo-menu-requires-a-live-selection ()
  "A transcript, ambiguous marker or unsolicited redraw is insufficient."
  (let* ((heading "? Choose › - Use arrow-keys. Return to submit.")
         (rows (list heading "❯   One" "    Two" ""))
         (new (list heading "    One" "❯   Two" "")))
    (should-not (emacsvox-terminal--question-menu rows 1))
    (should-not (emacsvox-terminal--question-menu (cdr rows) 2))
    (should-not (emacsvox-terminal--question-menu (list heading "❯   One" "❯   Two" "") 3))
    (should-not (emacsvox-terminal--question-menu-feedback
                 (list :old-rows rows :old-cursor-row 3)
                 (list :rows new :cursor-row 3)))))

(ert-deftest emacsvox-eat-expo-menu-exit-resumes-shell-output ()
  "Read output after a submitted menu, including the returning shell prompt."
  (dolist (case '(joined wrapped split settled annotated wrong-answer no-submit))
    (let* ((width (if (eq case 'wrapped) 36 100))
           (question "How would you like to register your devices?")
           (heading (concat "? " question " › - Use arrow-keys. Return to submit."))
           (menu (concat heading "\r\n    Website\r\n❯   Exit\r\n"))
           (rows (+ 2 (ceiling (string-width heading) width)))
           (clear (concat (apply #'concat (make-list rows "\e[2K\e[1A")) "\e[2K\e[G"))
           (answer (if (eq case 'wrong-answer) "Website" "Exit"))
           (confirmation (concat "✔ " question " › " answer "\r\n"))
           (output "Bye!\r\n")
           (prompt (if (eq case 'annotated)
                       "\e]51;e;B\e\\shell$ \e]51;e;C\e\\" "shell$ "))
           (chunks (pcase case
                     ('settled (list (concat clear confirmation) nil output nil prompt))
                     ('split (list clear (substring confirmation 0 3)
                                   (substring confirmation 3) output prompt))
                     (_ (list (concat clear confirmation output prompt))))))
      (with-temp-buffer
        (let ((eat-terminal (emacsvox-eat-test--make-terminal))
              (emacsvox-eat-prompt-feedback 'earcon) spoken)
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () t))
                        ((symbol-function 'emacsvox-terminal--following-live-p) (lambda () t))
                        ((symbol-function 'emacsvox-terminal--submit)
                         (lambda (text &rest _) (push text spoken)))
                        ((symbol-function 'emacsvox-aural-submit-actions)
                         (lambda (&rest args)
                           (when (memq 'command-prompt-ready
                                       (plist-get (plist-get args :facts) :events))
                             (push "ready cue" spoken)))))
                (eat-term-resize eat-terminal width 24)
                (setq-local emacsvox-terminal--generation 1
                            emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
                (setf (eat-term-parameter eat-terminal 'ui-command-function) #'ignore)
                (emacsvox-eat--install-prompt-observer)
                (emacsvox-eat-test--deliver-screen eat-terminal menu)
                (should (equal spoken (list (concat question " Exit"))))
                (setq spoken nil)
                (unless (eq case 'no-submit)
                  (emacsvox--advice-eat-self-input-before 1 'return))
                (dolist (chunk chunks)
                  (if chunk
                      (progn
                        (eat-term-process-output eat-terminal chunk)
                        (eat-term-redisplay eat-terminal)
                        (emacsvox-eat-update-hook))
                    (emacsvox-eat-test--finish-screen-burst)))
                (emacsvox-eat-test--finish-screen-burst)
                (should (equal (string-trim-right (string-join (nreverse spoken) "\n"))
                               (pcase case
                                 ((or 'no-submit 'wrong-answer) "")
                                 ('annotated "Bye!\nready cue")
                                 (_ "Bye!\nshell$")))))
            (emacsvox-terminal--cancel-quiescence)
            (emacsvox-terminal--clear-prompt-state)
            (emacsvox-terminal--clear-output-frontier)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-question-menu-requires-evidence ()
  "Quoted rows, ambiguous markers and unrequested selection changes stay quiet."
  (let* ((rows '("? Choose  [Use arrows to move, type to filter]" "> One" "  Two"))
         (new '("? Choose  [Use arrows to move, type to filter]" "  One" "> Two"))
         (snapshot (list :rows new :cursor-row 2))
         (diff (list :old-rows rows :old-cursor-row 1)))
    (should-not (emacsvox-terminal--question-menu-feedback diff snapshot))
    (should-not (emacsvox-terminal--question-menu (cdr rows) 0))
    (should-not (emacsvox-terminal--question-menu rows 2))
    (should-not (emacsvox-terminal--question-menu (append rows '("> Three")) 3))
    ;; A question left in the transcript is not an active previous menu.
    (should (equal (emacsvox-terminal--question-menu-feedback
                    (list :old-rows rows :old-cursor-row 0) snapshot)
                   "Choose Two"))
    (setf (plist-get diff :navigation) '(:direction down :ambiguous t))
    (should-not (emacsvox-terminal--question-menu-feedback diff snapshot))
    (setf (plist-get diff :navigation) '(:direction down)
          (plist-get diff :size-changed) t)
    (should-not (emacsvox-terminal--question-menu-feedback diff snapshot))))

(ert-deftest emacsvox-eat-question-input-after-menu-redraw ()
  "Enter on Token announces the next prompt despite Survey clearing its menu."
  (should
   (equal
    (emacsvox-eat-test--rendered-burst
     (list (concat "\e8\e[?25h\e8\e[0G\e[2K"
                   "\e[1A\e[0G\e[2K\e[1A\e[0G\e[2K\e[1A\e[0G\e[2K"
                   "? How would you like to sign in? Token\r\n\r\n"
                   "The minimum required scopes are 'api' and 'write_repository'.\r\n"
                   "? Paste your authentication token: \e[?25l\e7\e[999;999f\e[6n\e8\e[?25h"))
     nil
     (concat "? Sign in?  [Use arrows to move, type to filter]\r\n"
             "> Token\r\n  Web\r\n\e7\e[1A\e[0G\e[1A\e[0G"))
    '("Paste your authentication token:"))))

(ert-deftest emacsvox-eat-question-input-never-reads-an-answer ()
  "Prompt feedback excludes entered text and respects automatic speech control."
  (let* ((prompt "? Paste your authentication token: ")
         (snapshot (list :rows (list prompt) :cursor-row 0)))
    (should-not (emacsvox-terminal--question-input-feedback
                 (list :old-rows (list prompt)) snapshot))
    (dolist (answer '("SECRET" "SECRET:"))
      (should-not (emacsvox-terminal--question-input-feedback
                   nil (list :rows (list (concat prompt answer)) :cursor-row 0))))
    (let ((emacsvox-eat-autospeak nil))
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest _) (ert-fail "Autospeak is disabled"))))
        (emacsvox-terminal--screen-quiesced '(:text-changed t) snapshot)))))

(ert-deftest emacsvox-eat-rendered-output-rejects-screen-replacement ()
  "Clear, reset and an entire alternate-screen round trip cannot replay rows."
  (dolist (output '("\e[2J\e[Hnew\r\nbody\r\n$ "
                    "\ecnew\r\nbody\r\n$ "
                    "\e[?1049hPRIVATE\e[?1049l\r\nresult\r\n$ "))
    (should-not (emacsvox-eat-test--rendered-burst
                 (list output) nil "old\r\nbody\r\n$ "))))

(ert-deftest emacsvox-eat-rendered-output-split-redraw-stays-quiet ()
  "A redraw's tail is silent at every chunk split; later output still speaks."
  (dolist (output '("\e[2J\e[Hnew\r\nbody\r\n$ "
                    "\ecnew\r\nbody\r\n$ "))
    (dotimes (split (1- (length output)))
      (let ((chunks (list (substring output 0 (1+ split))
                          (substring output (1+ split)))))
        (ert-info ((format "Redraw %S split at %d" output (1+ split)))
          (should-not (emacsvox-eat-test--rendered-burst
                       chunks nil "old\r\nbody\r\n$ "))
          (should (equal (emacsvox-eat-test--rendered-burst
                          (append chunks '(nil "\r\nfresh output\r\n"))
                          nil "old\r\nbody\r\n$ ")
                         '("fresh output"))))))))

(ert-deftest emacsvox-eat-rendered-output-wrap-boundary-is-chunk-independent ()
  "A chunk ending exactly at the right margin cannot lose completed output."
  (let ((row (make-string 40 ?x)))
    (should
     (equal (emacsvox-eat-test--rendered-burst
             (list (concat "\r\n" row "\r\nnext\r\n$ ")))
            (emacsvox-eat-test--rendered-burst
             (list (concat "\r\n" row) "\r\nnext\r\n$ "))))))

(ert-deftest emacsvox-eat-wrap-before-a-wide-character-preserves-input-privacy ()
  "When only one cell remains, a wide glyph can force an early wrap."
  ;; Build the rendered rows separately. Sending this glyph directly
  ;; into the final column can hang the stable EAT 0.9.4 renderer.
  (dolist (case '(("123456789" "界tail" t protected "reply")
                  ("123456789" "界tail" t nil "123456789界tail\nreply")
                  ("123456789" "界tail" nil protected "界tail\nreply")
                  ("12345678" "界tail" t protected "界tail\nreply")
                  ("123456789" "tail" t protected "tail\nreply")))
    (pcase-let ((`(,first ,second ,wrap ,skip ,expected) case))
      (with-temp-buffer
        (let ((eat-terminal (emacsvox-eat-test--make-terminal)))
          (unwind-protect
              (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) #'always))
                (eat-term-resize eat-terminal 10 5)
                (eat-term-process-output eat-terminal (concat first "\r\n" second))
                (when wrap
                  (let ((newline (+ (point-min) (length first))))
                    (put-text-property newline (1+ newline) 'eat--t-wrap-line t)))
                (setq-local emacsvox-terminal--generation 1
                            emacsvox-terminal--output-frontier (copy-marker (point-min))
                            emacsvox-terminal--output-skip-row-p skip)
                (eat-term-process-output eat-terminal "\r\nreply\r\n")
                (should (equal (emacsvox-terminal--collected-output-text) expected)))
            (emacsvox-terminal--clear-output-frontier)
            (eat-term-delete eat-terminal)))))))

(ert-deftest emacsvox-eat-rendered-output-removes-only-wide-padding ()
  "Keep real spaces and redaction across chunks, wraps and character limits."
  (let ((line (concat (make-string 38 ?a) "界")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" line) nil "next\r\n"))
                   (list line "next"))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\nA 世" "界B \e[8m密\e[0m C\r\n"))
                 '("A 世界B    C")))
  (let ((emacsvox-terminal--maximum-output-characters 4))
    (should (equal (emacsvox-eat-test--rendered-burst '("\r\nA世界B\r\n"))
                   '("A世界B")))
    (should (equal (emacsvox-eat-test--rendered-burst '("\r\nA世界B!\r\n"))
                   '("A世界B … output truncated")))))

(ert-deftest emacsvox-eat-rendered-output-settles-at-right-margin ()
  "An unfinished row can end exactly at the margin before a long pause."
  (let ((row (concat (make-string 39 ?a) "?")))
    (dolist (next '("\r\nnext\r\n" "next\r\n"))
      (should (equal (emacsvox-eat-test--rendered-burst
                      (list (concat "\r\n" row) nil next))
                     (list row "next"))))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" row))) (list row)))))

(ert-deftest emacsvox-eat-rendered-output-split-carriage-return ()
  "A carriage return delivered separately cannot discard the following output."
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r" "\none\r" "\ntwo\r" "\n$ "))
                 '("one\ntwo\n$ "))))

(ert-deftest emacsvox-eat-queued-output-split-carriage-return ()
  "A prompt field must not shorten a line extended during one redisplay."
  (dolist (prompt '("READY> " "\e[5;40H \e[HREADY> "))
    (dolist (chunks '(("echo ok\r" "\nok\r\nREADY> ")
                      ("echo ok\r\nok\r" "\nREADY> ")
                      ("echo ok" "\r" "\nok\r" "\nREADY> ")))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (eat-mode)
          (setq-local buffer-read-only nil
                      eat-terminal (eat-term-make (current-buffer) (point-min)))
          (let (spoken)
            (unwind-protect
                (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                           (lambda (text &rest _) (push text spoken))))
                  (eat-term-resize eat-terminal 40 5)
                  (emacsvox-eat-test--deliver-queued-output prompt)
                  (setq spoken nil)
                  (emacsvox-terminal--output-input-boundary)
                  ;; EAT queues the newest chunk first. It marks the terminal
                  ;; field only after processing every chunk in a batch.
                  (emacsvox-eat-test--process-chunks chunks)
                  (emacsvox-eat-test--finish-screen-burst)
                  (ert-info ((format "Prompt %S, chunks %S" prompt chunks))
                    (should (equal spoken '("ok\nREADY> ")))))
              (emacsvox-terminal--clear-transient-state)
              (let ((inhibit-read-only t)) (eat-term-delete eat-terminal)))))))))

(ert-deftest emacsvox-eat-rendered-output-wraps-preserve-logical-lines ()
  "Soft wraps join output words and never expose a wrapped command echo."
  (let ((line (make-string 110 ?x)))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" line "\r\n$ ")))
                   (list (concat line "\n$ "))))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list line "\r\nresult\r\n$ "))
                   '("result\n$ ")))))

(provide 'emacsvox-terminal-render-tests)
;;; emacsvox-terminal-render-tests.el ends here
