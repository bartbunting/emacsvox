;;; emacsvox-terminal-review-tests.el --- Live and frozen terminal review  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(defun emacsvox-eat-test--without-evidence (key)
  "Simulate an adapter unable to confirm KEY for the next redraws."
  (let ((evidence (copy-sequence (plist-get emacsvox-eat--adapter :capabilities))))
    (emacsvox-terminal--attach
     (plist-put (copy-sequence emacsvox-eat--adapter) :capabilities
                (plist-put evidence key 'unknown)))))

(defun emacsvox-eat-test--lose-display ()
  "Simulate an adapter unable to sample the grid after a redraw."
  (emacsvox-terminal--attach
   (plist-put (copy-sequence emacsvox-eat--adapter) :capture #'ignore)))

(ert-deftest emacsvox-eat-capabilities-review-and-recover ()
  "Keep visible rows reviewable and resume without replaying an uncertain interval."
  (emacsvox-eat-test--replay
   40 7
   (list "pending$ " '(:wait 10)
         (lambda () (emacsvox-eat-test--without-evidence :alternate-screen))
         "\r\nbackground\r\nvisible" '(:wait 1200) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Screen type unknown. Automatic reading suspended")
         #'emacsvox-eat-speak-current-row '(:speech "Current terminal row 3 of 3: visible")
         #'emacsvox-eat-describe-layout '(:speech "Layout uncertain")
         #'emacsvox-eat-speak-active-area
         '(:speech "Active area uncertain. Use row or frozen screen review")
         '(:key up) '(:sent "\e[A") '(:wait 200) '(:speech)
         (lambda ()
           (save-window-excursion (emacsvox-eat-review-screen))
           (emacsvox-terminal--attach emacsvox-eat--adapter))
         '(:speech "Frozen screen review opened. Terminal row 3 of 3, captured cursor: visible")
         "\r\nbase$ " '(:wait 150) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. Main screen. Terminal output. Resumed without replaying earlier updates")
         (lambda ()
           (with-current-buffer emacsvox-terminal--review-buffer
             (should (string-search "background" (buffer-string)))
             (emacsvox-eat-explain-speech)))
         '(:speech "Screen type unknown. Automatic reading suspended")
         '(:key ?\r) '(:sent "\r") "\r\nfresh\r\n" '(:wait 150) '(:speech "fresh"))))

(ert-deftest emacsvox-eat-capabilities-avoid-unconfirmed-layouts ()
  "Do not identify a pane, a program or a prompt from incomplete evidence."
  (dolist (case '((:cursor-visibility "Cursor visibility unknown")
                  (:protected-input "Input protection unknown")
                  (:redraw "Redraw completion unknown")))
    (emacsvox-eat-test--replay
     40 7
     (list (lambda () (emacsvox-eat-test--without-evidence (car case)))
           "\e[?1049h\e[Hhost$ \e[7;1H[0] 0:private*\e[H" '(:wait 200) '(:speech)
           #'emacsvox-eat-explain-speech
           (list :speech (concat (cadr case) ". Automatic reading suspended"))
           #'emacsvox-eat-describe-layout '(:speech "Layout uncertain")
           (lambda () (should (string-search "private" (emacsvox-eat-test--review-text))))
           '(:sent "")))))

(ert-deftest emacsvox-eat-capabilities-read-output-without-cursor-visibility ()
  "Reading ordinary command output does not depend on cursor visibility."
  (emacsvox-eat-test--replay
   40 7
   (list (lambda () (emacsvox-eat-test--without-evidence :cursor-visibility))
         "host$ " '(:wait 150) '(:speech "host$ ") '(:key ?\r) '(:sent "\r")
         "\r\nfresh\r\n" '(:wait 150) '(:speech "fresh"))))

(ert-deftest emacsvox-eat-capabilities-lost-capture ()
  "Keep the last complete rows when a finished redraw cannot be sampled."
  (emacsvox-eat-test--replay
   40 7
   (list "old$ " '(:wait 10)
         #'emacsvox-eat-test--lose-display
         "\r\nnext\r\n" '(:wait 1200) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Display unavailable. Review uses the last complete screen")
         #'emacsvox-eat-speak-current-row '(:speech "Current terminal row 1 of 1: old$ ")
         (lambda () (emacsvox-terminal--attach emacsvox-eat--adapter))
         "\r\e[Kbase$ " '(:wait 150) '(:speech)
         '(:key ?\r) '(:sent "\r") "\r\nfresh\r\n" '(:wait 150) '(:speech "fresh"))))

(ert-deftest emacsvox-eat-capabilities-lost-control ()
  "Keep the text of the last confirmation without treating it as a live question."
  (emacsvox-eat-test--replay
   41 6
   (list "\e[?1049h\e[6;1H[0] 0:shell*\e[K\e[1;7H" '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")
         '(:wait 100) '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
         #'emacsvox-eat-test--lose-display "\e[6;1H\e[K" '(:wait 1200) '(:speech)
         #'emacsvox-eat-describe-layout '(:speech "Layout uncertain")
         #'emacsvox-eat-speak-active-area
         '(:speech "Active area uncertain. Use row or frozen screen review")
         (lambda () (should (string-search "kill-pane 0?" (emacsvox-eat-test--review-text))))
         '(:sent "\C-bx"))))

(ert-deftest emacsvox-eat-active-area-review-uses-only-the-current-pane ()
  "Repeat the active text while keeping the redacted full screen for review."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (let ((view (lambda (rows) (emacsvox-eat-test--pane layout rows "NEIGHBOR" t))))
      (emacsvox-eat-test--replay
       41 (if (memq layout '(tmux-h screen-h)) 12 6)
       (list
        (lambda () (setq emacsvox-terminal--alternate-screen-output t))
        (concat "\e[?1049h" (funcall view '("host$ less file"))) '(:wait 100) '(:speech)
        #'emacsvox-eat-speak-active-area '(:speech "host$ less file")
        #'emacsvox-eat-speak-current-row '(:speech "Current terminal row 1 of 5: host$ less file")
        '(:key ?\r) (funcall view '("one" "two" "three" "four" ":"))
        '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
        #'emacsvox-eat-speak-active-area '(:speech "one\ntwo\nthree\nfour")
        (lambda ()
          (should (string-search "NEIGHBOR" (emacsvox-eat-test--review-text)))
          (save-window-excursion (emacsvox-eat-review-screen)))
        (funcall view '("five" "six" "seven" "eight" ":")) '(:wait 100)
        (lambda ()
          (with-current-buffer emacsvox-terminal--review-buffer
            (let (result)
              (cl-letf (((symbol-function 'emacsvox-terminal--submit-review)
                         (lambda (text &rest _) (setq result text))))
                (emacsvox-eat-speak-active-area)
                (should (equal result "one\ntwo\nthree\nfour"))))))
        '(:sent "\r"))))))

(ert-deftest emacsvox-eat-active-area-review-uses-the-focused-control ()
  "Repeat a finder choice or mixer value without a preview or another control."
  (emacsvox-eat-test--replay
   40 7
   (append (emacsvox-eat-test--finder-start 'direct "NEIGHBOR")
           (list #'emacsvox-eat-speak-active-area '(:speech "alpha, 3 matches") '(:sent "\r"))))
  (emacsvox-eat-test--replay
   56 12
   (append (emacsvox-eat-test--mixer-start)
           (list #'emacsvox-eat-speak-active-area '(:speech "Master, 60 percent, unmuted") '(:sent "\r")))))

(ert-deftest emacsvox-eat-active-area-review-requires-clear-bounds ()
  "Never widen an ambiguous caption to the entire screen."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "" " 0 bash 1 bash")
           (list #'emacsvox-eat-speak-active-area
                 '(:speech "Active area uncertain. Use row or frozen screen review")
                 #'emacsvox-eat-speak-current-row '(:speech "Current terminal row 1 of 6: host$ ")
                 '(:sent "")))))

(ert-deftest emacsvox-eat-active-area-vim-window ()
  "Use the cursor's split and keep pipes within file text."
  (emacsvox-eat-test--with-vim
    (send "\e[2J\e[Hleft  \e[7m|\e[0mRIGHT\e[2;1Hone|a \e[7m|\e[0mTWO\e[3;1Hthird \e[7m|\e[0mFOUR\e[H")
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("left\none|a\nthird")))
    (send "\e[2;8H")
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("RIGHT\nTWO\nFOUR")))
    (eat-term-resize eat-terminal 40 7)
    (send (concat "\e[2J\e[Halpha\e[2;1Hbeta\e[3;1H\e[7mfirst 1,1 All\e[0m"
                  "\e[4;1Hother\e[6;1H\e[7msecond 80,5 Bot\e[0m\e[H"))
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("alpha\nbeta")))
    (send "\e[4;1H")
    (setq speech nil)
    (emacsvox-eat-speak-active-area)
    (should (equal speech '("other")))))

(ert-deftest emacsvox-eat-pause-keeps-keys-and-review-live ()
  "Pause just this terminal, discard old input and restart on a new edit."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "cd sr" "[0] 0:bash*")
      (list (lambda () (setq emacsvox-terminal--alternate-screen-editing t))
            '(:key ?\t) #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
            "c/" '(:key ?x) "x" '(:key backspace) "\b\e[K" '(:wait 900) '(:speech)
            #'emacsvox-eat-speak-active-area '(:speech "host$ cd src/")
            #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech resumed")
            '(:wait 2400) '(:speech) '(:key ?z) "z" '(:wait 100) '(:speech ?z)
            (lambda ()
              (should (and emacsvox-eat-autospeak emacsvox-terminal--alternate-screen-editing emacsvox-terminal--alternate-screen-output)))
            '(:sent "\tx\177z"))))))

(ert-deftest emacsvox-eat-pause-does-not-replay-output ()
  "Pending and muted lines stay quiet. New output is still eligible."
  (emacsvox-eat-test--replay
   40 6
   (list "first\r\n" '(:wait 100) '(:speech "first") "before\r\n" '(:wait 10)
         #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
         "during\r\n" '(:wait 120) '(:speech)
         #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech resumed")
         '(:wait 1000) '(:speech) "after\r\n" '(:wait 120) '(:speech "after")
         '(:sent ""))))

(ert-deftest emacsvox-eat-pause-between-pager-chunks ()
  "Return to page reading after a pause in the middle of a redraw."
  (dolist (status '(nil "[0] 0:less*" "0 bash"))
    (emacsvox-eat-test--replay
     40 (if status 6 5)
     (append
      (emacsvox-eat-test--pager-start status)
      (list '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\e[5;2H" '(:wait 20)
            #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
            "\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H" '(:wait 120) '(:speech)
            #'emacsvox-eat-speak-active-area '(:speech "five\nsix\nseven\neight")
            #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech resumed")
            '(:wait 900) '(:speech)
            '(:key ?\s) "\e[Hnine\e[K\r\nten\e[K\r\neleven\e[K\r\ntwelve\e[K\r\n:"
            '(:wait 100) '(:speech "nine\nten\neleven\ntwelve") '(:sent "\r  "))))))

(ert-deftest emacsvox-eat-pause-late-application-entry ()
  "A late first repaint cannot restart speech after a pause, review or Stop."
  (dolist (interrupt '(pause review stop))
    (emacsvox-eat-test--replay
     40 7
     (append
      (emacsvox-eat-test--shell-start "pick" nil) '((:key ?\r))
      (pcase interrupt
        ('pause (list #'emacsvox-eat-toggle-interpretation-pause
                      #'emacsvox-eat-toggle-interpretation-pause
                      '(:speech "Terminal speech paused" "Terminal speech resumed")))
        ('review (list #'emacsvox-eat-speak-active-area '(:speech "host$ pick")))
        ('stop (list (lambda () (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command))))))
      (list (concat "\r\n\e[?1049h" (emacsvox-eat-test--finder "" '(alpha "beta") 2 "PREVIEW"))
            '(:wait 120) '(:speech)
            '(:key up) (emacsvox-eat-test--finder "" '("alpha" beta) 2 "PREVIEW")
            '(:wait 100) '(:speech "beta") '(:sent "\r\e[A"))))))

(ert-deftest emacsvox-eat-pause-and-stop-in-vim ()
  "Suppress pending and paused editor feedback without losing the profile."
  (emacsvox-eat-test--with-vim
    (key ?i)
    (let ((this-command 'tts-stop)) (emacsvox-terminal--before-command))
    (should-not (send "\e[4;1H-- INSERT --    1,1 Top\e[H"))
    (emacsvox-eat-toggle-interpretation-pause)
    (should-not (send "jalpha one\e[1;2H" ?j))
    (should-not (send "\e[4;1H1,2 Top\e[K\e[H" 'escape))
    (emacsvox-eat-toggle-interpretation-pause)
    (should (eq emacsvox-eat-application-profile 'vim))
    (should (equal (send "\e[4;1H2,1 Top\e[2;1H" ?j) '("beta two")))))

(ert-deftest emacsvox-eat-explain-page-and-timeout-without-terminal-text ()
  "Explain the choice, never the session name, command, document or query."
  (let (records)
    (cl-letf (((symbol-function 'emacsvox-aural-diagnostic-log-event)
               (lambda (event &rest fields)
                 (when (eq event 'terminal-output-decision) (push fields records)))))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start "[PRIVATE] 0:less*")
        (list
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Pager. Page selected for speech")
         '(:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nFIVE\e[K\r\n:"
         '(:wait 100) '(:speech "FIVE") #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Pager. New line selected for speech")
         '(:key ?\s) "\e[Hhidden\e[K\e[5;2H" '(:wait 2000) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Pager. Page incomplete at the deadline")
         '(:sent "\r\r ")))))
    (dolist (reason '(waiting-for-pager pager-page pager-line page-incomplete))
      (should (seq-some (lambda (record) (eq reason (plist-get record :reason))) records)))
    (dolist (record records)
      (should (equal (cl-loop for (key _) on record by #'cddr collect key)
                     '(:decision :reason :terminal-id :generation :update-serial))))
    (should-not (string-match-p "PRIVATE\\|FIVE\\|hidden\\|notes.org\\|host" (format "%S" records)))))

(ert-deftest emacsvox-eat-explain-ready-prompt ()
  "After clear, identify the chosen prompt feedback without naming the prompt."
  (dolist (mode '(earcon text silent))
    (let ((emacsvox-eat-prompt-feedback mode))
      (emacsvox-eat-test--replay
       40 6
       (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ clear" '(:wait 100) '(:speech)
             '(:key ?\r) "\e[Hhost$ \e[K" '(:wait 125)
             (pcase mode ('earcon '(:speech ready)) ('text '(:speech "host$ ")) (_ '(:speech)))
             #'emacsvox-eat-explain-speech
             (list :speech (concat "Terminal profile. tmux window 0. Shell. "
                                   (pcase mode
                                     ('earcon "Ready cue selected")
                                     ('text "Prompt text selected for speech")
                                     (_ "Prompt feedback is silent"))))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-explain-new-input ()
  "Keep the result through a clock refresh but never attribute it to a new key."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 6
     (list "\e[?1049h\e[6;1H[0] 0:bash* 12:00\e[Hhost$ " '(:wait 100) '(:speech)
           '(:key ?x) "x" '(:wait 100) '(:speech ?x)
           "\e[6;1H[0] 0:bash* 12:01\e[1;8H" '(:wait 100) '(:speech)
           #'emacsvox-eat-explain-speech '(:speech "Terminal profile. tmux window 0. Shell. Typing echo selected")
           '(:key left) "\b" '(:wait 100) '(:speech "x")
           #'emacsvox-eat-explain-speech
           '(:speech "Terminal profile. tmux window 0. Shell. Input movement selected for speech")
           '(:key ?\r) "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:" '(:wait 150) '(:speech)
           '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:"
           '(:wait 150) '(:speech)
           #'emacsvox-eat-explain-speech
           '(:speech "Terminal profile. tmux window 0. Interaction uncertain. No confirmed result to report")
           '(:sent "x\e[D\r ")))))

(ert-deftest emacsvox-eat-explain-unanswered-arrow ()
  "An intervening clock refresh cannot turn an expired arrow into a cancelled one."
  (dolist (refresh '(nil t))
    (dolist (late '(nil t))
      (let ((expected (list :speech
                            (concat "Terminal profile. tmux window 0. Shell. "
                                    (if late "Movement unconfirmed at the deadline"
                                      "Review cancelled pending movement feedback")))))
        (emacsvox-eat-test--replay
         40 6
         (append
          (list "\e[?1049h\e[6;1H[PRIVATE] 0:bash* 12:00\e[Hhost$ "
                '(:wait 100) '(:speech) '(:key up) (if late '(:wait 1200) '(:wait 10)))
          (when refresh '("\e[6;1H[PRIVATE] 0:bash* 12:01\e[1;7H" (:wait 100)))
          (list #'emacsvox-eat-explain-speech expected
                #'emacsvox-eat-explain-speech expected '(:sent "\e[A"))))))))

(ert-deftest emacsvox-eat-explain-interrupted-progress ()
  "One pending percentage gives the same explanation on both requests."
  (dolist (cause '(review status stop))
    (emacsvox-terminal-test--command
     #'emacsvox-eat-test--replay "build"
     (lambda (status)
       (let* ((where (cond ((not status) "Main screen. Terminal output")
                           ((string-prefix-p "[" status) "tmux window 0. Interaction uncertain")
                           (t "GNU Screen window 0. Interaction uncertain")))
              (message (concat "Terminal profile. " where ". "
                               (pcase cause ('stop "Stop") ('status "Status review") ('review "Review"))
                               " cancelled pending progress")))
         (list "\r\nProgress 10%" '(:wait 350) '(:speech "10 percent")
               "\rProgress 70%" '(:wait 120) '(:speech)
               (lambda ()
                 (execute-kbd-macro
                  (kbd (pcase cause ('review "C-e q e") ('status "C-e q t") ('stop "C-e s")))))
               (pcase cause ('review (list :speech message))
                      ('status '(:speech "Retained terminal status: 70 percent"))
                      ('stop '(:speech)))
               '(:wait 1900) '(:speech)
               #'emacsvox-eat-explain-speech (list :speech message)
               #'emacsvox-eat-explain-speech (list :speech message)
               '(:sent "")))))))

(ert-deftest emacsvox-eat-explain-interrupted-completion ()
  "Explain one Tab result until fresh input replaces it, without naming the draft."
  (dolist (cause '(stop review frozen timeout))
    (ert-info ((symbol-name cause))
      (emacsvox-eat-test--replay
       40 6
       (let ((expected (list :speech
                             (concat "Terminal profile. tmux window 0. Shell. Tab went to the program. "
                                     (pcase cause
                                       ('stop "Stop cancelled a pending completion")
                                       ((or 'review 'frozen) "Review cancelled a pending completion")
                                       ('timeout "Completion unconfirmed at the deadline"))))))
         (list (lambda () (emacsvox-terminal--set-alternate-policy 'editing t))
               "\e[?1049h\e[6;1H[PRIVATE] 0:bash*\e[Hhost$ cd sr"
               '(:wait 100) '(:speech) '(:key ?\t)
               (pcase cause
                 ('stop (lambda () (execute-kbd-macro (kbd "C-e s"))))
                 ('review #'ignore)
                 ('frozen (lambda () (save-window-excursion (emacsvox-eat-review-screen))))
                 ('timeout '(:wait 2200)))
               (if (eq cause 'frozen)
                   '(:speech "Frozen screen review opened. Terminal row 1 of 6, captured cursor: host$ cd sr")
                 '(:speech))
               (lambda () (execute-kbd-macro (kbd "C-e q e"))) expected
               #'emacsvox-eat-explain-speech expected
               '(:key ?\t) "c/" '(:wait 100) '(:speech "src/")
               #'emacsvox-eat-explain-speech
               '(:speech "Terminal profile. tmux window 0. Shell. Tab went to the program. Inline completion selected for speech")
               (lambda ()
                 (when (eq cause 'frozen)
                   (with-current-buffer emacsvox-terminal--review-buffer
                     (emacsvox-eat-explain-speech))))
               (if (eq cause 'frozen) expected '(:speech))
               '(:sent "\t\t")))))))

(ert-deftest emacsvox-eat-explain-interrupted-page ()
  "Identify the action lost when a page is still being drawn."
  (dolist (cause '(focus stop review))
    (ert-info ((symbol-name cause))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start "[PRIVATE] 0:less*")
        '((:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\e[5;2H" (:wait 100) (:speech))
        (list (pcase cause
                ('focus '(:away ""))
                ('stop (lambda () (execute-kbd-macro (kbd "C-e s"))))
                ('review #'emacsvox-eat-speak-current-row))
              (if (eq cause 'review) '(:speech "Current terminal row 5 of 6: :") '(:speech))
              "\e[3;1Hseven\e[K\r\neight\e[K\e[5;2H" '(:wait 100) '(:speech)
              #'emacsvox-eat-explain-speech
              (list :speech
                    (concat "Terminal profile. tmux window 0. Pager. "
                            (pcase cause ('focus "Focus loss") ('stop "Stop") ('review "Review"))
                            " cancelled a pending page"))
              '(:sent "\r ")))))))

(ert-deftest emacsvox-eat-explain-silent-tab ()
  "Explain the editing choice that prevented completion independently of output."
  (dolist (with-window '(nil t))
    (emacsvox-eat-test--replay
     40 6
     (list (lambda () (when with-window (emacsvox-terminal--set-alternate-policy 'editing nil)))
           (concat "\e[?1049h" (when with-window "\e[6;1H[0] 0:bash*\e[H") "host$ cd sr")
           '(:wait 100) '(:speech) '(:key ?\t) "c/" '(:wait 100) '(:speech)
           #'emacsvox-eat-explain-speech
           (list :speech
                 (if with-window
                     "Terminal profile. tmux window 0. Shell. Tab went to the program. Alternate editing is off"
                   (concat "Terminal profile. Unidentified alternate screen. Shell. "
                           "Tab went to the program. Automatic editing needs a recognised window")))
           '(:sent "\t")))))

(ert-deftest emacsvox-eat-explain-current-interaction-and-pause ()
  "Keep layout and decision explanations local to the current display."
  (emacsvox-eat-test--replay
   40 7
   (append
    (emacsvox-eat-test--finder-start " 0 shell" "PRIVATE")
    (list #'emacsvox-eat-explain-speech
          '(:speech "Terminal profile. GNU Screen window 0. Finder. Current match selected for speech")
          #'emacsvox-eat-toggle-interpretation-pause #'emacsvox-eat-explain-speech
          '(:speech "Terminal speech paused" "Terminal profile. GNU Screen window 0. Finder. Terminal speech is paused")
          '(:sent "\r"))))
  (emacsvox-eat-test--replay
   56 12
   (append
    (emacsvox-eat-test--mixer-start)
    (list #'emacsvox-eat-explain-speech
          '(:speech "Terminal profile. Direct EAT. Mixer. Control selected for speech")
          '(:sent "\r"))))
  (emacsvox-eat-test--replay
   40 6
   (list (lambda () (emacsvox-terminal--set-alternate-policy 'output nil))
         "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ clear" '(:wait 100) '(:speech)
         '(:key ?\r) "\e[Hhost$ \e[K" '(:wait 100) '(:speech)
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. tmux window 0. Shell. Alternate output is off")
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-explain-and-review-guarded-input ()
  "Do not inspect or report protected content, even with an old decision."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-terminal--secure-input-active-p t) (emacsvox-terminal--screen-snapshot '(:rows ("PRIVATE"))))
      (should (emacsvox-terminal--buffer-p))
      (should-error (emacsvox-eat-explain-speech) :type 'user-error)
      (should-error (emacsvox-eat-describe-layout t) :type 'user-error)
      (should-error (emacsvox-eat-speak-active-area) :type 'user-error))))

(ert-deftest emacsvox-eat-layout-visible-regions ()
  "Identify the selected pane or region without reading either shell."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (ert-info ((format "%s" layout))
      (let ((vertical (memq layout '(tmux-v screen-v))))
        (emacsvox-eat-test--replay
         41 (if vertical 6 12)
         (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("SECRET$ ") "PRIVATE" t))
               '(:wait 100) '(:speech)
               #'emacsvox-eat-describe-layout
               (list :speech
                     (pcase layout
                       ('tmux-h "tmux window 0, bash. 2 panes. Top pane. Bottom pane, selected.")
                       ('tmux-v "tmux window 0, bash. 2 panes. Left pane. Right pane, selected.")
                       ('screen-h "GNU Screen. 2 regions. Top region, window 0, shell. Bottom region, window 1, shell, selected.")
                       ('screen-v "GNU Screen. 2 regions. Left region, window 0, shell. Right region, window 1, shell, selected.")))
               '(:sent "")))))))

(ert-deftest emacsvox-eat-layout-repeated-positions ()
  "Distinguish two middle panes in display order when cycling and reviewing."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h\e[12;1H[0] 0:build*"
                 (cl-loop for row in '(3 6 9) concat (format "\e[%d;1H%s" row (make-string 41 ?─)))
                 "\e[Hhost$ ")
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?o) "\e[4;1H" '(:wait 100) '(:speech "Middle pane 1 of 2, build")
         '(:key ?\C-b) '(:key ?o) "\e[7;1H" '(:wait 100) '(:speech "Middle pane 2 of 2, build")
         #'emacsvox-eat-describe-layout
         '(:speech "tmux window 0, build. 4 panes. Top pane. Middle pane 1 of 2. Middle pane 2 of 2, selected. Bottom pane.")
         '(:sent "\C-bo\C-bo"))))

(ert-deftest emacsvox-eat-layout-zoom-and-frozen-review ()
  "Zoom hides the other panes.  A saved review keeps the old layout."
  (let (review)
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ ") "A"))
           '(:wait 100) '(:speech)
           (lambda () (setq review (save-window-excursion (emacsvox-eat-review-screen))))
           '(:speech "Frozen screen review opened. Terminal row 1 of 12, captured cursor: host$ ")
           "\e[2J\e[12;1H[0] 0:bash*Z 1:hidden-\e[Hhost$ "
           '(:wait 100) '(:speech "Zoomed, top pane, bash")
           #'emacsvox-eat-describe-layout '(:speech "tmux window 0, bash. Zoomed pane.")
           (lambda ()
             (with-current-buffer review
               (let ((before (point)) text)
                 (cl-letf (((symbol-function 'emacsvox-terminal--submit-review)
                            (lambda (s &rest _) (setq text s))))
                   (emacsvox-eat-describe-layout t))
                 (should (equal text "tmux window 0, bash. 2 panes. Top pane, selected, rows 1 through 5, columns 1 through 41. Bottom pane, rows 7 through 11, columns 1 through 41."))
                 (should (= before (point))))))
           '(:sent "")))))

(ert-deftest emacsvox-eat-layout-screen-empty-region ()
  "Read the caption for a neighbouring window and identify an empty region."
  (emacsvox-eat-test--replay
   41 6
   (list (concat "\e[?1049h"
                 (string-replace "1 shell" "--     "
                                 (emacsvox-eat-test--pane 'screen-v '("host$ ") "A")))
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-eat-describe-layout t))
         '(:speech "GNU Screen. 2 regions. Left region, window 0, shell, selected, rows 1 through 5, columns 1 through 20. Right region, empty, rows 1 through 5, columns 22 through 41.")
         '(:sent ""))))

(ert-deftest emacsvox-eat-layout-screen-hidden-neighbour ()
  "A concealed span breaks the inverse caption.  Omit both names."
  (emacsvox-eat-test--replay
   41 6
   (list (concat "\e[?1049h"
                 (string-replace "1 shell" "1 s\e[0;8mhel\e[0;7ml"
                                 (emacsvox-eat-test--pane 'screen-v '("host$ ") "A")))
         '(:wait 100) '(:speech)
         (lambda ()
           (should (string-match-p "1 s   l" (plist-get emacsvox-terminal--screen-snapshot :text))))
         #'emacsvox-eat-describe-layout
         '(:speech "Unidentified alternate screen.")
         '(:sent ""))))

(ert-deftest emacsvox-eat-layout-nested-coordinates ()
  "Translate an inner caption to full terminal coordinates."
  (emacsvox-eat-test--replay
   40 10
   (list (concat "\e[?1049h[outer] 0:ssh*\e[2;1HPRIVATE\e[4;1H" (make-string 40 ?─)
                 "\e[10;1H" (emacsvox-eat-test--status-row "1 build") "\e[5;1Hhost$ ")
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-eat-describe-layout t))
         '(:speech "tmux window 0, ssh. 2 panes. Top pane, rows 2 through 3, columns 1 through 40. Bottom pane, selected, rows 5 through 10, columns 1 through 40. Inside, GNU Screen window 1, build. One region, rows 5 through 9, columns 1 through 40.")
         '(:sent ""))))

(ert-deftest emacsvox-eat-layout-direct-or-unknown ()
  "A document that looks like a status line cannot supply a window title."
  (emacsvox-eat-test--replay
   40 5
   (append (emacsvox-eat-test--shell-start "less notes.org" nil)
           (list (lambda () (emacsvox-eat-describe-layout t))
                 '(:speech "EAT main screen, rows 1 through 5, columns 1 through 40.")
                 '(:key ?\r) "\r\n\e[?1049h\e[H[demo] 1:PRIVATE*\r\ntwo\r\nthree\r\nfour\r\n:"
                 '(:wait 100) '(:speech "[demo] 1:PRIVATE*\ntwo\nthree\nfour")
                 #'emacsvox-eat-describe-layout '(:speech "Direct EAT application.") '(:sent "\r"))))
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[HPRIVATE" '(:wait 100) '(:speech)
         #'emacsvox-eat-describe-layout '(:speech "Unidentified alternate screen.") '(:sent ""))))

(ert-deftest emacsvox-eat-explain-nested-review ()
  "Keep a captured explanation independent of source-terminal controls."
  (emacsvox-eat-test--replay
   40 7
   (list (lambda () (setq emacsvox-terminal--alternate-screen-output t))
         (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "1 shell")
                 "\e[7;1H[outer] 0:ssh*\e[Hhost$ less file")
         '(:wait 100) '(:speech) '(:key ?\r)
         "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:" '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
         #'emacsvox-eat-explain-speech
         '(:speech "Terminal profile. GNU Screen window 1 inside tmux window 0. Pager. Page selected for speech")
         #'emacsvox-eat-describe-layout
         '(:speech "tmux window 0, ssh. One pane. Inside, GNU Screen window 1, shell. One region.")
         (lambda ()
           (let* ((terminal (current-buffer))
                  (review (save-window-excursion (emacsvox-eat-review-screen))))
             (with-current-buffer review
               (emacsvox-eat-toggle-interpretation-pause)
               (should (buffer-local-value 'emacsvox-terminal--interpretation-paused terminal))
               (let (text)
                 (cl-letf (((symbol-function 'emacsvox-terminal--submit-review)
                            (lambda (s &rest _) (setq text s))))
                   (emacsvox-eat-explain-speech)
                   (should (equal text "Terminal profile. GNU Screen window 1 inside tmux window 0. Pager. Page selected for speech"))))
               (emacsvox-eat-toggle-interpretation-pause)
               (should-not (buffer-local-value 'emacsvox-terminal--interpretation-paused terminal)))))
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-active-area-frozen-focus-offset ()
  "Jump to the active pane's full-screen row without changing the live focus."
  (emacsvox-eat-test--replay
   41 12
   (list (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-h '("host$ " "selected") "A" t))
         '(:wait 100) '(:speech)
         (lambda ()
           (setq emacsvox-terminal--last-likely-focus '(:row-start 1 :row-end 1 :column-start 0))
           (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
             (with-current-buffer review
               (goto-char (point-min))
               (emacsvox-eat-review-goto-focus)
               (should (equal (thing-at-point 'line t) "selected\n")))
             (should (= (plist-get emacsvox-terminal--last-likely-focus :row-start) 1))))
         '(:sent ""))))

(ert-deftest emacsvox-eat-review-prefix-is-available-in-every-input-mode ()
  "Every EAT input map reaches the shared C-e q snapshot-review map."
  (with-temp-buffer
    (let (eat-terminal)
      (emacsvox-eat-mode-setup)))
  (should
   (eq (lookup-key emacsvox-keymap (kbd "q"))
       'emacsvox-eat-review-map))
  (dolist (map-symbol
           '(eat-line-mode-map eat-semi-char-mode-map
             eat-char-mode-map eat-mode-map
             eat-eshell-emacs-mode-map eat-eshell-semi-char-mode-map
             eat-eshell-char-mode-map))
    (let ((map (symbol-value map-symbol)))
      (should (keymapp map))
      (should
       (eq (lookup-key map emacsvox-prefix) 'emacsvox-keymap))))
  (dolist (binding
           '(("l" . emacsvox-eat-speak-current-row)
             ("b" . emacsvox-eat-speak-active-area)
             ("e" . emacsvox-eat-explain-speech)
             ("o" . emacsvox-terminal-review-output)
             ("w" . emacsvox-eat-describe-layout)
             ("z" . emacsvox-eat-toggle-interpretation-pause)
             ("d" . emacsvox-eat-speak-last-change)
             ("h" . emacsvox-eat-speak-likely-focus)
             ("c" . emacsvox-eat-speak-completion-output)
             ("s" . emacsvox-eat-speak-visible-screen)
             ("r" . emacsvox-eat-review-screen)
             ("t" . emacsvox-eat-speak-retained-status)
             ("i" . emacsvox-eat-speak-retained-metadata)
             ("v" . emacsvox-eat-cycle-verbosity)
             ("m" . emacsvox-eat-toggle-background-monitoring)))
    (should
     (eq (lookup-key emacsvox-eat-review-map (kbd (car binding)))
         (cdr binding)))))

(ert-deftest emacsvox-eat-current-row-review-uses-only-retained-snapshot ()
  "Current-row review cannot read later mutable terminal-buffer content."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (insert "LIVE-BUFFER-SECRET")
    (let ((emacsvox-terminal--screen-snapshot
           '(:text "First\nSnapshot row"
             :rows ("First" "Snapshot row")
             :cursor-row 1 :cursor-column 4))
          submission)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-eat-speak-current-row))
      (should
       (equal
        submission
        '("Current terminal row 2 of 2: Snapshot row"
          (:role command-output :command-interaction-kind shell
           :command-operation output-navigation)
          inspection)))
      (should-not
       (string-match-p "LIVE-BUFFER-SECRET" (format "%S" submission)))
      (should
       (emacsvox-aural-normalize-input
        (nth 1 submission) '(:module eat :mode eat-mode
                             :occasion inspection))))))

(ert-deftest emacsvox-eat-last-change-review-presents-retained-row-window ()
  "Last-change review presents all bounded new rows and their location."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-terminal--last-screen-diff
           '(:text-changed t :row-change
             (:start 1 :old-rows nil :new-rows ("first" "second"))))
          (emacsvox-terminal--last-changed-screen
           '(:text "$ \nfirst\nsecond\n$ "
             :rows ("$ " "first" "second" "$ ")
             :cursor-row 3 :cursor-column 2))
          content)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-last-change))
      (should
       (equal content
              "Last terminal text change, rows 2 through 3:\nfirst\nsecond")))))

(ert-deftest emacsvox-eat-last-change-review-locates-style-only-change ()
  "A retained style-only change is described by its rendered row range."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-terminal--last-screen-diff
           '(:style-changed t
             :style-change (:start 4 :old-end 7 :new-end 7)))
          (emacsvox-terminal--last-changed-screen
           '(:text "One\nTwo" :rows ("One" "Two")))
          content)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-last-change))
      (should
       (equal content
              "The last terminal change affected styling on row 2")))))

(ert-deftest emacsvox-eat-likely-focus-review-labels-uncertainty ()
  "Explicit focus review exposes kind, confidence, row, and retained text."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-terminal--last-likely-focus
           '(:kind highlight :text "Possible choice" :confidence medium
             :score 8 :row-start 2 :row-end 2))
          content)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-likely-focus))
      (should
       (equal
        content
        "Likely terminal highlight, medium confidence, row 3: Possible choice")))))

(ert-deftest emacsvox-eat-completion-review-preserves-retained-layout ()
  "Candidate review uses exact retained rows and an honest visible count."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-terminal--last-completion-output
           '(:layout items :items ("pull" "push") :item-count 2
             :row-count 1 :confidence unanchored :rows ("pull  push")))
          content
          facts)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text semantic &rest _)
                   (setq content text facts semantic))))
        (emacsvox-eat-speak-completion-output))
      (should
       (equal content
              "At least 2 visible candidates retained:\npull  push"))
      (should
       (equal facts
              '(:role command-output :command-interaction-kind shell
                :command-operation completion)))
      (should
       (emacsvox-aural-normalize-input
        facts '(:module eat :mode eat-mode :occasion inspection))))))

(ert-deftest emacsvox-eat-visible-screen-review-is-a-frozen-copy ()
  "Visible-screen review presents retained rows, never later live text."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (insert "UNRETAINED-LIVE-CONTENT")
    (let ((emacsvox-terminal--screen-snapshot
           '(:text "Menu\nSelected"
             :rows ("Menu" "Selected") :cursor-row 1
             :alternate-screen t))
          content)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (setq content text))))
        (emacsvox-eat-speak-visible-screen))
      (should
       (equal
        content
        "Frozen application terminal screen, 2 rows, cursor row 2:\nMenu\nSelected"))
      (should-not (string-match-p "UNRETAINED" content)))))

(ert-deftest emacsvox-eat-review-reports-absent-state-accessibly ()
  "Review commands submit an explicit no-data result instead of failing."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let (contents)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (content &rest _) (push content contents))))
        (emacsvox-eat-speak-current-row)
        (emacsvox-eat-speak-last-change)
        (emacsvox-eat-speak-likely-focus)
        (emacsvox-eat-speak-completion-output)
        (emacsvox-eat-speak-retained-status)
        (emacsvox-eat-speak-retained-metadata)
        (emacsvox-eat-speak-visible-screen))
      (should
       (equal
        (nreverse contents)
        '("No terminal screen snapshot is available"
          "No terminal screen change is retained"
          "No likely terminal focus is retained"
          "No terminal completion output is retained"
          "No terminal status is retained"
          "No terminal metadata change is retained"
          "No terminal screen snapshot is available"))))))

(ert-deftest emacsvox-eat-review-is-blocked-during-secure-input ()
  "No explicit review command can expose state inside a secure-input scope."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let ((emacsvox-terminal--secure-input-active-p t)
          (emacsvox-terminal--screen-snapshot
           '(:text "DO-NOT-SPEAK" :rows ("DO-NOT-SPEAK") :cursor-row 0))
          submitted)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest _) (setq submitted t))))
        (dolist (command
                 '(emacsvox-eat-speak-current-row
                   emacsvox-eat-speak-last-change
                   emacsvox-eat-speak-likely-focus
                   emacsvox-eat-speak-completion-output
                   emacsvox-eat-speak-retained-status
                   emacsvox-eat-speak-retained-metadata
                   emacsvox-eat-speak-visible-screen))
          (should-error (funcall command) :type 'user-error)))
      (should-not submitted))))

(ert-deftest emacsvox-eat-frozen-review-copies-screen-style-and-anchors ()
  "Opening review copies retained data and never follows later live mutation."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-source*"))
        review
        spoken
        source-point)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (insert "UNRETAINED-LIVE-CONTENT")
          (goto-char 7)
          (setq source-point (point)
                emacsvox-terminal--screen-snapshot
                '(:generation 4 :text "Menu\nSelected"
                  :rows ("Menu" "Selected")
                  :styles
                  ((0 4 (:face (:faces (eat-term-bold)) :traits (bold))))
                  :cursor-row 1 :cursor-column 2 :alternate-screen t)
                emacsvox-terminal--last-likely-focus
                '(:kind highlight :text "Selected" :confidence medium
                  :row-start 1 :row-end 1))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _) (setq spoken text))))
            (setq review (emacsvox-eat-review-screen)))
          (should (eq (current-buffer) review))
          (should (derived-mode-p 'emacsvox-eat-review-mode))
          (should buffer-read-only)
          (should truncate-lines)
          (should (eq buffer-undo-list t))
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "Menu\nSelected\n"))
          (should (= (emacsvox-terminal-review--row-at-point) 1))
          (should (= (get-text-property (point) 'emacsvox-eat-review-row) 1))
          (should (eq (get-text-property (point) 'emacsvox-terminal-review-view) 'screen))
          (should (get-text-property (point) 'emacsvox-eat-review-cursor))
          (should (get-text-property (point) 'emacsvox-eat-review-focus))
          (should (equal (get-text-property (point-min) 'emacsvox-terminal-style-traits) '(bold)))
          (should (eq (get-text-property (point-min) 'face) 'eat-term-bold))
          (should
           (equal (get-text-property (point-min) 'emacsvox-eat-style-traits)
                  '(bold)))
          (should
           (string-match-p
            "captured cursor, likely focus, medium confidence: Selected"
            spoken))
          (should-not (string-match-p "UNRETAINED" spoken))
          (with-current-buffer source
            (should (= (point) source-point))
            (aset (car (plist-get emacsvox-terminal--screen-snapshot :rows))
                  0 ?X)
            (setf (plist-get emacsvox-terminal--screen-snapshot :rows)
                  '("MUTATED-SOURCE"))
            (insert "MORE-LIVE-CONTENT"))
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "Menu\nSelected\n"))
          (should-not (string-match-p "MUTATED\|MORE-LIVE" (buffer-string))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-dense-colour-screen ()
  "A screen full of individual styles can be copied at ordinary Lisp depth."
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'eat-mode)
      (let ((eat-terminal (emacsvox-eat-test--make-terminal))
            review)
        (unwind-protect
            (progn
              (eat-term-resize eat-terminal 80 24)
              (eat-term-process-output
               eat-terminal (apply #'concat (make-list 960 "\e[31ma\e[32mb")))
              (eat-term-redisplay eat-terminal)
              (setq emacsvox-terminal--screen-snapshot (emacsvox-terminal--capture-screen))
              (let ((max-lisp-eval-depth 1600)
                    (styles (plist-get emacsvox-terminal--screen-snapshot :styles)))
                (should (= (length styles) 1920))
                (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
                  (setq review (save-current-buffer (emacsvox-eat-review-screen))))
                (setcar (car styles) 12)
                (with-current-buffer review
                  (should (equal (plist-get emacsvox-terminal-review--snapshot :size) '(80 . 24)))
                  (should (= (caar (plist-get emacsvox-terminal-review--snapshot :styles)) 0))
                  (should (get-text-property (- (point-max) 2) 'face))
                  (should (= (emacsvox-terminal-review--row-at-point) 23)))))
          (when (buffer-live-p review) (kill-buffer review))
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-frozen-review-navigation-is-row-bounded ()
  "Frozen navigation interrupts stale rows and reports explicit boundaries."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-nav*"))
        review
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq emacsvox-terminal--screen-snapshot
                '(:text "One\nTwo\n" :rows ("One" "Two" "")
                  :styles nil :cursor-row 1 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (&rest arguments)
                       (push arguments submissions))))
            (setq review (emacsvox-eat-review-screen))
            (emacsvox-eat-review-next-line)
            (emacsvox-eat-review-next-line)
            (emacsvox-eat-review-previous-line)
            (emacsvox-eat-review-previous-line)
            (emacsvox-eat-review-previous-line)
            (call-interactively (key-binding (kbd "."))))
          (should (equal (car (pop submissions)) "Terminal row 1 of 3: One"))
          (should (= (emacsvox-terminal-review--row-at-point) 0))
          (setq submissions (nreverse submissions))
          (should
           (equal
            (mapcar
             (lambda (submission)
               (substring-no-properties (car submission)))
             submissions)
            '("Frozen screen review opened. Terminal row 2 of 3, captured cursor: Two"
              "Blank"
              "Last retained row. Blank"
              "Two"
              "One"
              "First retained row. One")))
          (should (eq (nth 2 (car submissions)) 'state-change))
          (should (eq (nth 3 (car submissions)) 'open-object))
          (should (eq (nth 4 (car submissions)) 'urgent))
          (let ((navigation-key (nth 5 (cadr submissions))))
            (should (equal (list (car navigation-key) (cadr navigation-key))
                           '(terminal review-navigation)))
            (dolist (submission (cdr submissions))
              (should (eq (nth 2 submission) 'inspection))
              (should (eq (nth 4 submission) 'replaceable))
              (should (equal (nth 5 submission) navigation-key)))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-end-of-buffer ()
  "The position after the final newline belongs to the last captured row."
  (with-temp-buffer
    (emacsvox-eat-review-mode)
    (setq emacsvox-terminal-review--snapshot
          '(:rows ("Top" "Middle" "Last") :cursor-row 2)
          emacsvox-terminal-review--completion '(:rows ("one" "two" "")))
    (let (spoken)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (push (substring-no-properties text) spoken))))
        (emacsvox-terminal-review--render 'screen)
        (goto-char (point-max))
        (emacsvox-eat-review-speak-current-line)
        (should (eobp))
        (emacsvox-eat-review-previous-line)
        (goto-char (point-max))
        (emacsvox-eat-review-next-line)
        (emacsvox-terminal-review--render 'completion)
        (goto-char (point-max))
        (emacsvox-eat-review-speak-current-line)
        (emacsvox-eat-review-previous-line))
      (should (equal (nreverse spoken)
                     '("Terminal row 3 of 3, captured cursor: Last"
                       "Middle" "Last retained row. Last"
                       "Completion row 3 of 3 is blank" "two"))))))

(ert-deftest emacsvox-eat-frozen-review-quit-announces-close-boundary ()
  "Quitting frozen review immediately cues and announces its closure."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-quit*"))
        review
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq emacsvox-terminal--screen-snapshot
                '(:text "One" :rows ("One") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (&rest arguments)
                       (push arguments submissions))))
            (setq review (emacsvox-eat-review-screen)
                  submissions nil)
            (emacsvox-eat-review-quit))
          (should-not (buffer-live-p review))
          (should (= (length submissions) 1))
          (let ((submission (car submissions)))
            (should (equal (car submission) "Frozen screen review closed"))
            (should
             (equal
              (plist-get (nth 1 submission) :events)
              '(operation-completed)))
            (should (eq (nth 2 submission) 'state-change))
            (should (eq (nth 3 submission) 'close-object))
            (should (eq (nth 4 submission) 'urgent))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-navigates-selection-like-styles ()
  "Styled-region review reaches matches without asserting terminal focus."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-styles*"))
        review
        submissions)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq emacsvox-terminal--screen-snapshot
                '(:text "Header\nItem 42\nFooter"
                  :rows ("Header" "Item 42" "Footer")
                  :styles
                  ((0 6
                    (:face (:attributes ((:background . "selected")))
                     :traits (background-color)))
                   (12 14
                    (:face
                     (:attributes
                      ((:foreground . "unspecified-bg")
                       (:background . "unspecified-fg")))
                     :traits
                     (inverse-like foreground-color background-color))))
                  :cursor-row 2 :alternate-screen t))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _) (push text submissions))))
            (setq review (emacsvox-eat-review-screen))
            (setq submissions nil)
            (emacsvox-eat-review-previous-styled-region)
            (should (= (- (point) (point-min)) 12))
            (emacsvox-eat-review-previous-styled-region)
            (should (= (point) (point-min)))
            (emacsvox-eat-review-next-styled-region)
            (should (= (- (point) (point-min)) 12))
            (emacsvox-eat-review-next-styled-region))
          (setq submissions (nreverse submissions))
          (should
           (equal
            (mapcar #'substring-no-properties submissions)
            '("Selection-like styled region 2 of 2, row 2: 42"
              "Selection-like styled region 1 of 2, row 1: Header"
              "Selection-like styled region 2 of 2, row 2: 42"
              "No later selection-like styled region is frozen")))
          (let* ((first (car submissions))
                 (match (string-match "42" first)))
            (should match)
            (should
             (memq
              'inverse-like
              (get-text-property
               match 'emacsvox-eat-style-traits first)))))
          (with-current-buffer source
            (should (eq major-mode 'eat-mode))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source))))

(ert-deftest emacsvox-eat-frozen-review-keeps-exact-completion-copy ()
  "Completion view preserves frozen columns after source state changes."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-completion*"))
        review
        spoken)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq emacsvox-terminal--screen-snapshot
                '(:text "$ git pu" :rows ("$ git pu") :styles nil
                  :cursor-row 0 :alternate-screen nil)
                emacsvox-terminal--last-completion-output
                '(:layout rows :row-count 2 :confidence anchored
                  :rows ("pull  Update from remote"
                         "push  Upload to remote")))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _)
                       (setq spoken (substring-no-properties text)))))
            (setq review (emacsvox-eat-review-screen))
            (with-current-buffer source
              (setf (plist-get emacsvox-terminal--last-completion-output :rows)
                    '("MUTATED-CANDIDATE")))
            (with-current-buffer review
              (emacsvox-eat-review-show-completion)))
          (should (eq emacsvox-terminal-review--view 'completion))
          (should
           (equal
            (buffer-substring-no-properties (point-min) (point-max))
            "pull  Update from remote\npush  Upload to remote\n"))
          (should
           (equal
            spoken
            (concat
             "2 retained completion rows. Completion row 1 of 2: "
             "pull  Update from remote")))
          (should-not (string-match-p "MUTATED" (buffer-string))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-never-overwrites-name-collision ()
  "Opening an EAT review preserves an unrelated buffer with the target name."
  (let* ((source (generate-new-buffer " *emacsvox-eat-review-collision*"))
         (target-name (format "*EAT Review: %s*" (buffer-name source)))
         (collision (generate-new-buffer target-name))
         review)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer collision (insert "KEEP-THIS-CONTENT"))
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq emacsvox-terminal--screen-snapshot
                '(:text "SCREEN" :rows ("SCREEN") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (should-not (eq review collision))
          (with-current-buffer collision
            (should (equal (buffer-string) "KEEP-THIS-CONTENT")))
          (with-current-buffer review
            (should (equal (buffer-substring-no-properties
                            (point-min) (point-max))
                           "SCREEN\n"))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p collision) (kill-buffer collision))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-jumps-without-touching-terminal ()
  "Cursor and likely-focus commands navigate only the copied screen rows."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-jump*"))
        review
        source-point)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (insert "LIVE")
          (goto-char 3)
          (setq source-point (point)
                emacsvox-terminal--screen-snapshot
                '(:text "Top\nMiddle\nBottom"
                  :rows ("Top" "Middle" "Bottom") :styles nil
                  :cursor-row 0 :alternate-screen t)
                emacsvox-terminal--last-likely-focus
                '(:kind highlight :text "Bottom" :confidence high
                  :row-start 2 :row-end 2))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen))
            (emacsvox-eat-review-goto-focus)
            (should (= (emacsvox-terminal-review--row-at-point) 2))
            (emacsvox-eat-review-goto-cursor)
            (should (= (emacsvox-terminal-review--row-at-point) 0)))
          (with-current-buffer source
            (should (= (point) source-point))
            (should (equal (buffer-string) "LIVE"))))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-sensitive-boundary-kills-frozen-review ()
  "Secure and lifecycle clearing cannot leave copied terminal content alive."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-private*"))
        review)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq emacsvox-terminal--screen-snapshot
                '(:text "PRIVATE" :rows ("PRIVATE") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (with-current-buffer source
            (emacsvox-terminal--clear-sensitive-screen-state)
            (should-not emacsvox-terminal--review-buffer)
            (should-not emacsvox-terminal--screen-snapshot))
          (should-not (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-killing-source-kills-frozen-review ()
  "A source terminal cannot die while leaving its copied review buffer."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-death*"))
        review)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-terminal--screen-snapshot
                '(:text "COPY" :rows ("COPY") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (emacsvox-eat-mode-setup)
          (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (kill-buffer source)
          (should-not (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-verbosity-command-cycles-buffer-local-policy ()
  "The explicit control cycles all three policies with semantic feedback."
  (with-temp-buffer
    (emacsvox-eat-test--review-source)
    (let (submissions)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (&rest arguments) (push arguments submissions))))
        (should (eq (emacsvox-eat-cycle-verbosity) 'verbose))
        (should (eq emacsvox-eat-verbosity 'verbose))
        (should (eq (emacsvox-eat-cycle-verbosity) 'terse))
        (should (eq (emacsvox-eat-cycle-verbosity) 'normal)))
      (should (eq emacsvox-eat-verbosity 'normal))
      (setq submissions (nreverse submissions))
      (should
       (equal
        (mapcar #'car submissions)
        (list
         (concat
          "Terminal verbosity verbose; bounded output, status, title, and "
          "directory changes are spoken")
         "Terminal verbosity terse; routine output is retained for review"
         "Terminal verbosity normal; bounded output and status are spoken")))
      (dolist (submission submissions)
        (should
         (equal
          (nth 1 submission)
          '(:role command-interaction :command-interaction-kind shell
            :events (state-changed))))
        (should (eq (nth 2 submission) 'state-change))))))

(ert-deftest emacsvox-eat-frozen-review-controls-source-and-keeps-frozen-state ()
  "Review settings target the source while status and metadata stay frozen."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-controls*"))
        review
        submissions
        status
        title)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (emacsvox-eat-test--review-source)
          (setq status (copy-sequence "Progress 40%")
                title (copy-sequence "Router")
                emacsvox-terminal--screen-snapshot
                '(:text "Progress 40%" :rows ("Progress 40%") :styles nil
                  :cursor-row 0 :alternate-screen nil)
                emacsvox-terminal--last-status-text status
                emacsvox-terminal--last-metadata-change
                (list :title-changed t :title title
                      :cwd-changed t :cwd "/srv/router/"))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                     (lambda (text &rest _)
                       (push (substring-no-properties text) submissions))))
            (setq review (emacsvox-eat-review-screen))
            (setq submissions nil)
            (with-current-buffer source
              (aset status 0 ?X)
              (aset title 0 ?X)
              (setq emacsvox-terminal--last-status-text "Progress 90%"
                    emacsvox-terminal--last-metadata-change
                    '(:title-changed t :title "Changed")))
            (with-current-buffer review
              (emacsvox-eat-speak-retained-status)
              (emacsvox-eat-speak-retained-metadata)
              (should (eq (emacsvox-eat-cycle-verbosity) 'verbose))
              (should (emacsvox-eat-toggle-background-monitoring))))
          (should
           (equal
            (nreverse submissions)
            (list
             "Retained terminal status: Progress 40%"
             "Terminal title: Router\nWorking directory: /srv/router/"
             (concat
              "Terminal verbosity verbose; bounded output, status, title, and "
              "directory changes are spoken")
             "Background terminal monitoring enabled")))
          (with-current-buffer source
            (should (eq emacsvox-eat-verbosity 'verbose))
            (should emacsvox-eat-monitor-background-output))
          (should (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-major-mode-change-kills-frozen-review ()
  "Leaving EAT major mode clears its content-bearing frozen screen copy."
  (let ((source (generate-new-buffer " *emacsvox-eat-review-mode-change*"))
        review)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (setq major-mode 'eat-mode
                emacsvox-terminal--screen-snapshot
                '(:text "COPY" :rows ("COPY") :styles nil
                  :cursor-row 0 :alternate-screen nil))
          (emacsvox-eat-mode-setup)
          (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
            (setq review (emacsvox-eat-review-screen)))
          (with-current-buffer source (fundamental-mode))
          (should-not (buffer-live-p review)))
      (when (buffer-live-p review) (kill-buffer review))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest emacsvox-eat-frozen-review-mode-has-complete-navigation-map ()
  "The immutable review buffer exposes its row, view, anchor, and quit keys."
  (dolist
      (binding
       '(("n" . emacsvox-eat-review-next-line)
         ("p" . emacsvox-eat-review-previous-line)
         ("SPC" . emacsvox-eat-review-speak-current-line)
         ("RET" . emacsvox-eat-review-speak-current-line)
         ("a" . emacsvox-eat-review-speak-view)
         ("s" . emacsvox-eat-review-show-screen)
         ("c" . emacsvox-eat-review-show-completion)
         ("C" . emacsvox-eat-review-goto-cursor)
         ("h" . emacsvox-eat-review-goto-focus)
         ("]" . emacsvox-eat-review-next-styled-region)
         ("[" . emacsvox-eat-review-previous-styled-region)
         ("t" . emacsvox-eat-speak-retained-status)
         ("i" . emacsvox-eat-speak-retained-metadata)
         ("v" . emacsvox-eat-cycle-verbosity)
         ("m" . emacsvox-eat-toggle-background-monitoring)
         ("q" . emacsvox-eat-review-quit)))
    (should
     (eq (lookup-key emacsvox-eat-review-mode-map (kbd (car binding)))
         (cdr binding)))))

(provide 'emacsvox-terminal-review-tests)
;;; emacsvox-terminal-review-tests.el ends here
