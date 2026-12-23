;;; emacsvox-terminal-shell-tests.el --- Shell replies, questions and running output  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-alternate-output-needs-enter-and-the-returning-prompt ()
  "Read the reply followed by the prompt once, even on a split redraw."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ echo hello" 'return "\r\nhello\r\nhost$ ")
                 '("hello" "host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ " 'return "\r\nhost$ ")
                 '("host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ " 'return "echo fast\r\nfirst" "\r\nsecond\r\nho" "st$ "
                  "\e[6;1H[updated]\e[4;7H" "\r\nunrelated\r\nhost$ ")
                 '("first\nsecond" "host$ ")))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ echo hello" "\r\nhello\r\nhost$ "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ cat" 'return "\r\nwaiting for input\r\n"))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ vim" 'return "\r\nsome file\r\nother$ ")))

(ert-deftest emacsvox-eat-alternate-output-after-clear ()
  "Announce the returning prompt once, even when clear erases its own echo."
  (let ((emacsvox-terminal--alternate-screen-editing t)
        (submit-line (lambda ()
                       (eat-line-mode)
                       (goto-char (point-max))
                       (insert "clear")
                       (eat-line-send-input))))
    (dolist (history '("" "earlier\r\n"))
      (should (equal (emacsvox-eat-test--alternate-output
                      (concat history "host$ clear") 'return
                      "\e[H\e[2K\e[2;1H\e[K\e[H" "host$" " "
                      "\e[6;1H[updated]\e[1;7H")
                     '("host$ ")))
      (should (equal (emacsvox-eat-test--alternate-output
                      (concat history "host$ ") submit-line
                      "\e[H\e[2K\e[2;1H\e[K\e[Hhost$ ")
                     '("host$ ")))))
  (should (equal (emacsvox-eat-test--alternate-output
                  "$ clear" (lambda () (setq emacsvox-eat-prompt-feedback 'earcon))
                  'return "\e[H\e[J$ ")
                 '(cue)))
  (pcase-dolist (`(,input ,reply)
                 '(("host$ run" "host$ ")
                   ("host$ echo clear" "host$ ")
                   ("host$ clear" "other$ ")
                   ("host$ ask\r\nAmount> clear" "Amount> ")
                   ("host$ clear" "host$ \r\nother pane\e[1;7H")))
    (should-not (emacsvox-eat-test--alternate-output
                 input 'return (concat "\e[H\e[J" reply)))))

(ert-deftest emacsvox-eat-automatic-speech-follows-recognised-windows ()
  "Fresh terminals need no switch for editing, replies or document navigation."
  (dolist (status '("[0] 0:bash*" "1 shell"))
    (ert-info ((format "Status %s" status))
      (let ((emacsvox-character-echo t))
        (emacsvox-eat-test--replay
         40 6
         (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status) "\e[Hhost$ ")
               '(:wait 100) '(:speech)
               '(:key ?x) "x" '(:wait 100) '(:speech ?x)
               '(:key left) "\b" '(:wait 100) '(:speech "x")
               '(:key delete) "\e[K" '(:wait 100) '(:speech deletion ?x)
               "cd sr" '(:wait 100) '(:key ?\t) "c/" '(:wait 100) '(:speech "src/")
               "\rhost$ clear\e[K" '(:wait 100) '(:key ?\r) "\rhost$ \e[K" '(:wait 100) '(:speech "host$ ")
               "less file" '(:wait 100) '(:key ?\r) "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\n:"
               '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
               '(:key ?\r) "\e[Htwo\e[K\r\nthree\e[K\r\nfour\e[K\r\nfive\e[K\r\n:"
               '(:wait 100) '(:speech "five") '(:sent "x\e[D\e[3~\t\r\r\r")))))))

(ert-deftest emacsvox-eat-shell-padded-command-row ()
  "After a dialogue the shell may reuse a row of full-width spaces."
  (dolist (status '("0 work" "[0] 0:work*"))
    (let ((start (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status)
                         "\e[H" (make-string 40 ?\s) "\rhost$ ")))
      (ert-info ((format "Status %s" status))
        (emacsvox-eat-test--replay
         40 6
         (list (concat start "clear") '(:wait 100) '(:speech)
               '(:key ?\r) "\e[H\e[Khost$ " '(:wait 100) '(:speech "host$ ")
               '(:sent "\r")))
        (emacsvox-eat-test--replay
         40 6
         (list (concat start "cd sr") '(:wait 100) '(:speech)
               '(:key ?\t) "c/" '(:wait 100) '(:speech "src/") '(:sent "\t")))
        (emacsvox-eat-test--replay
         40 6
         (list (concat start "echo hi") '(:wait 100) '(:speech)
               '(:key ?\r) "\r\nhi\r\nhost$ " '(:wait 100) '(:speech "hi" "host$ ")
               '(:sent "\r")))))))

(ert-deftest emacsvox-eat-shell-padded-command-scrolls ()
  "Match the displayed column of a wide prompt after the command scrolls."
  (let ((padding (make-string 40 ?\s)))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 work")
                   "\e[Hone\r\ntwo\r\nthree\r\nfour\r\n" padding "\r本$ echo hi")
           '(:wait 100) '(:speech) '(:key ?\r)
           (concat "\e[Hthree\r\nfour\r\n" padding "\r本$ echo hi\r\nhi\e[K\r\n本$ \e[K")
           '(:wait 100) '(:speech "hi" "本$ ") '(:sent "\r")))))

(ert-deftest emacsvox-eat-shell-padded-output-budget ()
  "Display padding must not force a truncation notice for eight short lines."
  (let* ((lines '("  1" "2" "3" "4" "5" "6" "7" "8"))
         (padded (mapcar (lambda (line) (format "%-153s" line)) lines))
         (response (mapconcat (lambda (s) (concat "\r\n" s)) padded "")))
    (dolist (running '(nil t))
      (emacsvox-eat-test--replay
       153 12
       (append
        (list "\e[?1049h\e[12;1H[0] 0:work*\e[Hhost$ seq 8"
              '(:wait 110) '(:speech) '(:key ?\r))
        (if running
            (list (concat response "\r\n") '(:wait 300)
                  (list :speech (string-join lines "\n"))
                  "host$ " '(:wait 100) '(:speech "host$ "))
          (list (concat response "\r\nhost$ ") '(:wait 110)
                (list :speech (string-join lines "\n") "host$ ")))
        (list (lambda ()
                (should (equal (seq-subseq (plist-get emacsvox-terminal--screen-snapshot :rows) 1 9)
                               padded)))
              '(:sent "\r")))))))

(ert-deftest emacsvox-eat-shell-padded-command-boundary ()
  "Keep real input, a concealed tail and cells after the cursor significant."
  (dolist (extra '(" " " x\e[1;12H" "\e[8mx\e[0m\e[1;12H" " │\e[1;12H"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 work")
                   "\e[H" (make-string 40 ?\s) "\rhost$ clear" extra)
           '(:wait 100) '(:speech) '(:key ?\r) "\e[H\e[Khost$ "
           '(:wait 100) '(:speech) '(:sent "\r")))))

(ert-deftest emacsvox-eat-automatic-requires-a-window-and-an-editable-field ()
  "A clock, hidden caption or non-shell application cannot enable raw echo."
  (let ((emacsvox-character-echo t))
    (dolist (status '("" "[demo]" "[demo]  12:15 12-Mar-26"))
      (emacsvox-eat-test--replay
       40 6
       (list (concat "\e[?1049h\e[6;1H" status "\e[Hhost$ ")
             '(:wait 100) '(:speech)
             '(:key ?x) "x" '(:wait 100) '(:speech)
             '(:key ?\r) "\r\nhidden\r\nhost$ " '(:wait 100) '(:speech)
             '(:sent "x\r"))))
    (emacsvox-eat-test--replay
     40 6
     '("\e[?1049h\e[6;1H[demo] 0:vim*\e[Hfile text" (:wait 100) (:speech)
       (:key ?j) "j" (:wait 100) (:speech) (:sent "j")))))

(ert-deftest emacsvox-eat-automatic-overrides-are-independent ()
  "Change each policy separately. Recheck it on the next window."
  (let ((emacsvox-character-echo t))
    (emacsvox-eat-test--replay
     40 6
     (list "\e[?1049h\e[6;1H[0] 0:bash*\e[Hhost$ " '(:wait 100) '(:speech)
           (lambda () (emacsvox-terminal--set-alternate-policy 'editing nil))
           '(:key ?x) "x" '(:wait 100) '(:speech)
           '(:key ?\r) "\r\nreply\r\nhost$ " '(:wait 100) '(:speech "reply" "host$ ")
           (lambda () (emacsvox-terminal--set-alternate-policy 'editing 'automatic)
             (emacsvox-terminal--set-alternate-policy 'output nil))
           '(:key ?y) "y" '(:wait 100) '(:speech ?y)
           '(:key ?\r) "\r\nquiet\r\nhost$ " '(:wait 100) '(:speech)
           "\e[2J\e[Hhost$ " '(:wait 100)
           '(:key ?z) "z" '(:wait 100) '(:speech)
           (lambda () (emacsvox-terminal--set-alternate-policy 'editing t)
             (emacsvox-terminal--set-alternate-policy 'output t))
           '(:key ?a) "a" '(:wait 100) '(:speech ?a)
           '(:key ?\r) "\r\nreply\r\nhost$ " '(:wait 100) '(:speech "reply" "host$ ")
           '(:sent "x\ry\rza\r")))))

(ert-deftest emacsvox-eat-tmux-top-status-precedes-application ()
  "A status row can arrive before there is an application row to check."
  (emacsvox-eat-test--replay
   40 6
   '("\e[?1049h[0] 0:bash*" (:wait 100) (:speech)
     "\r\nhost$ echo done" (:wait 100)
     (:key ?\r) "\r\ndone\r\nhost$ " (:wait 100) (:speech "done" "host$ ")
     (:sent "\r"))))

(ert-deftest emacsvox-eat-alternate-shell-top-bar ()
  "Read the reply, clear and completion without a changing top status line."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "echo done" "[0] 0:bash* 12:00" t)
    '((:key ?\r) "\e[H[0] 0:bash* 12:01\e[3;1Hdone\r\nhost$ "
      (:wait 100) (:speech "done" "host$ ")
      "clear" (:wait 100) (:key ?\r) "\e[2;1H\e[Jhost$" (:wait 100) (:speech)
      " " (:wait 100) (:speech "host$ ") "cd sr" (:wait 100))
    (list (lambda () (setq emacsvox-terminal--alternate-screen-editing t)))
    '((:key ?\t) "\e[H[0] 0:bash* 12:02\e[2;12Hc/"
      (:wait 100) (:speech "src/") (:sent "\r\r\t")))))

(ert-deftest emacsvox-eat-alternate-shell-edit-refresh ()
  "A status refresh can arrive with the edit or ahead of it."
  (dolist (top '(t nil))
    (dolist (separate '(nil t))
      (ert-info ((format "Top %s, separate %s" top separate))
        (cl-labels
            ((edit (key time column reply expected)
               (let ((refresh (format "\e[%d;1H[0] 0:bash* %s\e[K\e[%d;%dH"
                                      (if top 1 6) time (if top 2 1) column)))
                 (append (list (list :key key))
                         (if separate (list refresh '(:wait 100) '(:speech) reply)
                           (list (concat refresh reply)))
                         (list '(:wait 100) expected)))))
          (emacsvox-eat-test--replay
           40 6
           (append
            (emacsvox-eat-test--shell-start "" "[0] 0:bash* 12:00" top)
            (list (lambda ()
                    (setq-local emacsvox-terminal--alternate-screen-editing t
                                emacsvox-character-echo t)))
            (edit ?x "12:01" 7 "x" '(:speech ?x))
            (edit 'left "12:02" 8 "\b" '(:speech "x"))
            (edit 'delete "12:03" 7 "\e[K" '(:speech deletion ?x))
            '((:sent "x\e[D\e[3~")))))))))

(ert-deftest emacsvox-eat-alternate-shell-edit-switch ()
  "Never treat the same character on a different window as a typing echo."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "" "[0] 0:bash*")
    (list (lambda ()
            (setq-local emacsvox-terminal--alternate-screen-editing t
                        emacsvox-character-echo t)))
    '((:key ?x) "\e[6;1H[0] 1:bash*\e[1;7Hx" (:wait 100) (:speech "Window 1, bash")
      (:key ?y) "y" (:wait 100) (:speech ?y)
      "\e[6;1H[0] 2:bash*\e[H$ \e[K" (:wait 100) (:speech "Window 2, bash")
      (:key ?z) "z" (:wait 100) (:speech ?z) (:sent "xyz")))))

(ert-deftest emacsvox-eat-alternate-shell-window-change ()
  "A different window cannot answer Return or Tab, even at the same prompt."
  (dolist (pair '(("[0] 0:bash*" "[0] 1:bash*" (:speech "Window 1, bash"))
                  ("0 bash" "1 bash" (:speech "Window 1, bash"))))
    (dolist (tab '(nil t))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--shell-start (if tab "cd sr" "run") (car pair))
        (list (lambda () (setq emacsvox-terminal--alternate-screen-editing t))
              (if tab '(:key ?\t) '(:key ?\r))
              (concat "\e[6;1H" (emacsvox-eat-test--status-row (cadr pair))
                      (if tab "\e[1;12Hc/" "\e[2;1Hother window\r\nhost$ "))
              '(:wait 100) (nth 2 pair) (if tab '(:sent "\t") '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-alternate-shell-clear-checks-last-row ()
  "A display with no outer status needs an empty final row after clear."
  (dolist (row '("other application" "0 downloads left"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" "")
      (list '(:key ?\r) (concat "\e[H\e[Jhost$ \e[6;1H" row "\e[1;7H")
            '(:wait 100) '(:speech) '(:sent "\r"))))))

(ert-deftest emacsvox-eat-direct-shell-clear ()
  "Read the prompt once after clear with or without EAT prompt markers."
  (dolist (prompt '("host$ " "\e]51;e;J\e\\\e]51;e;B\e\\host$ \e]51;e;C\e\\"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" nil)
      (list '(:key ?\r) (concat "\r\n\e[H\e[J" prompt)
            '(:wait 100) '(:speech "host$ ") '(:sent "\r"))))))

(ert-deftest emacsvox-eat-cancelled-draft-recognises-return ()
  "Recognise the prompt after an interrupt at the cursor, including a scroll."
  (dolist (status '(nil "[0] 0:lab*" "0 shell"))
    (dolist (change '(empty middle scroll unmarked))
      (ert-info ((format "Status %s, change %s" status change))
        (let ((draft (if (eq change 'empty) "" "draft")))
          (emacsvox-eat-test--replay
           40 6
           (append
            (emacsvox-eat-test--shell-start draft status)
            (when (eq change 'middle) '("\e[1D" (:wait 120) (:speech)))
            (when (eq change 'scroll)
              (list (concat (when status "\e[1;5r\e[1;12H") "\r\na\r\nb\r\nc\r\n"
                            (unless status "d\r\n") "host$ draft")
                    '(:wait 120) (if status '(:speech) '(:speech "a\nb\nc\nd\nhost$ draft"))))
            (list '(:key ?\C-c) (if (eq change 'unmarked) "" "^C")
                  '(:wait 120) '(:speech) "\r\nhost$ " '(:wait 120)
                  '(:speech "host$ ") '(:sent "\C-c")))))))))

(ert-deftest emacsvox-eat-cancelled-draft-early-redraw ()
  "A complete redraw during delivery can confirm a return to the same shell."
  (dolist (status '(nil "[0] 0:lab*" "0 shell"))
    (dolist (partial '(nil t))
      (let ((emacsvox-eat-prompt-feedback 'earcon))
        (emacsvox-eat-test--replay
         40 6
         (append (emacsvox-eat-test--shell-start "draft" status)
                 (if partial '((:key ?\C-c "^C") (:wait 150) (:speech) "\r\nhost$ ")
                   '((:key ?\C-c "^C\r\nhost$ ")))
                 '((:wait 130) (:speech ready) (:wait 500) (:speech) (:sent "\C-c"))))))))

(ert-deftest emacsvox-eat-cancelled-draft-guards ()
  "Cancel prompt tracking across later keys and respect the output setting."
  (dolist (case '(other-key off muted))
    (ert-info ((format "Case %s" case))
      (emacsvox-eat-test--replay
       40 6
       (append (emacsvox-eat-test--shell-start "draft" "[0] 0:lab*")
               (list (lambda ()
                       (pcase case
                         ('off (setq emacsvox-terminal--alternate-screen-output nil))
                         ('muted (setq-local emacsvox-eat-autospeak nil))))
                     '(:key ?\C-c))
               (when (eq case 'other-key) '((:key ?x)))
               (list "^C\r\nhost$ " '(:wait 250) '(:speech)
                     (list :sent (if (eq case 'other-key) "\C-cx" "\C-c"))))))))

(ert-deftest emacsvox-eat-cancelled-draft-needs-a-prompt ()
  "An ignored interrupt, a different field or unrelated output cannot claim a prompt."
  (dolist (change '("\e]0;title\a" "^C\r\nother$ " "^C\r\nerror\r\nhost$ "
                    "\r\e[Khost$ " "^C\r\nContinue? " "^C\r\nProgress 10%"))
    (ert-info ((format "Display %S" change))
      (emacsvox-eat-test--replay
       40 6
       (append (emacsvox-eat-test--shell-start "draft" "[0] 0:lab*")
               (list '(:key ?\C-c) change '(:wait 1000) '(:speech) '(:sent "\C-c"))))))
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "draft" nil)
           '((:key ?\C-c) "^C\r\nhos" (:wait 120) (:speech)
             "t unreachable" (:wait 150) (:speech "host unreachable") (:sent "\C-c")))))

(ert-deftest emacsvox-eat-direct-shell-clear-after-newline ()
  "Wait through separate newline, erase and prompt updates after clear."
  (pcase-dolist (`(,preference . ,result) '((text "host$ ") (earcon ready) (silent)))
    (let ((emacsvox-eat-prompt-feedback preference))
      (dolist (delay '(0 180))
        (emacsvox-eat-test--replay
         40 6
         (append
          (emacsvox-eat-test--shell-start "clear" nil)
          (list '(:key ?\r) "\r\n\e[?2004l\r" '(:wait 180) '(:speech)
                "\e[H\e[2J" (list :wait delay) '(:speech)
                "\e[?2004hhos" (list :wait delay) '(:speech)
                "t$" (list :wait delay) '(:speech)
                " " '(:wait 100) (cons :speech result)
                "\rhost$ " '(:wait 100) '(:speech) '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-direct-shell-clear-unrelated-prefix ()
  "Keep the prefix when a partial prompt turns out to be ordinary output."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "clear" nil)
    '((:key ?\r) "\r\n" (:wait 180) (:speech)
      "\e[H\e[2J" (:wait 100) (:speech)
      "host" (:wait 100) (:speech)
      " unreachable" (:wait 100) (:speech "host unreachable")
      "\r\n" (:wait 100) (:speech) (:sent "\r")))))

(ert-deftest emacsvox-eat-direct-shell-clear-abandons-unrelated-output ()
  "A command that reports an error cannot claim a later prompt redraw."
  (let ((emacsvox-eat-prompt-feedback 'earcon))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" nil)
      '((:key ?\r) "\r\n" (:wait 180) (:speech)
        "clear failed\r\n" (:wait 100) (:speech "clear failed")
        "\e[H\e[2Jhost$ " (:wait 100) (:speech) (:sent "\r"))))))

(ert-deftest emacsvox-eat-ssh-remote-prompt-after-local-command ()
  "Read completion, a reply and a cleared remote prompt with local history."
  (dolist (status '("[0] 0:ssh*" "0 shell"))
    (ert-info ((format "Status %s" status))
      (emacsvox-eat-test--replay
       40 8
       (list (concat "\e[?1049h\e[8;1H" (emacsvox-eat-test--status-row status)
                     "\e[Hlocal$ pwd\r\n/tmp\r\nlocal$ ssh -p 2222 demo\r\nWelcome\r\nremote$ cd sr")
             '(:wait 100) '(:speech)
             '(:key ?\t) '(:wait 175) "c/" '(:wait 100) '(:speech "src/")
             '(:key ?\r) "\r\nreply\r\nremote$ " '(:wait 100) '(:speech "reply" "remote$ ")
             "clear" '(:wait 100) '(:key ?\r)
             (concat "\e[2J\e[8;1H" (emacsvox-eat-test--status-row status) "\e[H")
             '(:wait 100) '(:speech) "remote$ " '(:wait 100)
             '(:speech "remote$ ") '(:sent "\t\r\r"))))))

(ert-deftest emacsvox-eat-ssh-main-clear-after-local-command ()
  "Give prompt feedback once after clearing an ordinary SSH terminal."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "ssh tester@demo" nil)
    (list (lambda () (setq-local emacsvox-character-echo t emacsvox-word-echo nil)))
    '((:key ?\r) "\r\nremote$ " (:wait 100) (:speech "remote$ ")
      (:key ?c) "c" (:key ?l) "l" (:key ?e) "e" (:key ?a) "a" (:key ?r) "r"
      (:wait 100) (:speech ?c ?l ?e ?a ?r) (:key ?\r) "\r\n\e[H\e[Jremote$ "
      (:wait 100) (:speech "remote$ ") (:sent "\rclear\r")))))

(ert-deftest emacsvox-eat-ssh-question-before-shell-return ()
  "Read the whole visible warning once while the connection awaits an answer."
  (let* ((warning '("The authenticity of host 'demo' can't be established."
                    "ED25519 key fingerprint is SHA256:DemoKey0123456789."
                    "This host key is known by the following other names/addresses:"
                    "    known_hosts:3: [hashed name]"
                    "    known_hosts:9: [hashed name]"))
         (question "Are you sure you want to continue connecting (yes/no/[fingerprint])?"))
    (dolist (status (list "[0] 0:bash*" (format "%-90s" "0 shell")))
      (ert-info ((format "Status %s" status))
        (emacsvox-eat-test--replay
         90 12
         (list (concat "\e[?1049h\e[12;1H" (emacsvox-eat-test--status-row status)
                       "\e[Hhost$ pwd\r\n/tmp\r\nhost$ ssh demo")
               '(:wait 100) '(:speech) '(:key ?\r)
               (concat "\r\n" (string-join (seq-take warning 3) "\r\n"))
               '(:wait 175) '(:speech)
               (concat "\r\n" (string-join (nthcdr 3 warning) "\r\n") "\r\n" question " ")
               '(:wait 175) (list :speech (string-join (append warning (list question)) "\n"))
               '(:icons ask-question)
               "\e[12;28H\e[7m12:45\e[m\e[9;70H" '(:wait 500) '(:speech) '(:icons) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-alternate-program-question ()
  "Ask about a pending command without requiring a particular program."
  (dolist (question '("Continue? " "Replace file? [y/N] " "Your name: "))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ check" 'return "\r\nReview the changes\r\n" question)
                   (list (concat "Review the changes\n" (string-trim-right question))))))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" 'return "\r\nReady? \r\nhost$ ")
                 '("Ready? " "host$ ")))
  (dolist (text '("Ready? answered" "Ready? \e[?25l" "Ready? \e[2D"
                  "Changes:" "Price$ " "Amount> " "…"))
    (should-not (emacsvox-eat-test--alternate-output
                 "host$ check" 'return (concat "\r\n" text))))
  (should-not (emacsvox-eat-test--alternate-output "host$ check" "\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output "Notes" 'return "\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
               'return "\r\nReady? ")))

(ert-deftest emacsvox-eat-alternate-question-review ()
  "Review a waiting question even when no automatic reply is pending."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 8
     (list (concat "\e[?1049h\e[8;1H" (emacsvox-eat-test--status-row status)
                   "\e[Hhost$ old\r\nProceed? earlier answer\r\nhost$ check"
                   "\r\nInformation\r\nContinue? ")
           '(:wait 150) '(:speech) #'emacsvox-eat-speak-active-area
           '(:speech "Information\nContinue?") '(:sent "")))))

(ert-deftest emacsvox-eat-alternate-question-follow-up ()
  "A second question and the final result each exclude the previous answer."
  (emacsvox-eat-test--replay
   40 8
   '("\e[?1049h\e[8;1H[0] 0:shell*\e[Hhost$ check" (:wait 100) (:speech)
      (:key ?\r) "\r\nReview\r\nContinue? [Y/n] " (:wait 150)
      (:speech "Review\nContinue? [Y/n]") (:icons ask-question)
      (:key ?y) "y" (:wait 130) (:key ?\r) "\r\nYour name: " (:wait 150)
      (:speech "Your name:") (:icons ask-question)
      (:key ?a) "a" (:wait 100) emacsvox-eat-speak-active-area (:speech "Your name:")
      (:key ?\r) "\r\nDone\r\nhost$ " (:wait 150)
      (:speech "Done" "host$ ") (:icons) (:sent "\ry\ra\r"))))

(defun emacsvox-eat-test--running-shell (height status mode steps)
  "Submit a command in a terminal of HEIGHT rows and replay STEPS.
Use the default output policy with a multiplexer STATUS or ordinary
EAT when nil.  MODE selects a running output choice, or nil for the default."
  (ert-info ((format "Status %s, running output %s" status mode))
    (emacsvox-eat-test--replay
     40 height
     (append
      (list (concat (when status
                      (concat (format "\e[?1049h\e[%d;1H" height)
                              (emacsvox-eat-test--status-row status) "\e[H"))
                    "host$ build")
            '(:wait 100) (if status '(:speech) '(:speech "host$ build"))
            (lambda () (when mode (setq-local emacsvox-eat-running-output mode)))
            '(:key ?\r))
      steps))))

(ert-deftest emacsvox-eat-running-question-review ()
  "Keep the unanswered field for inspection across a delayed redraw."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "build" status)
      (list '(:key ?\r) "\r\nChecking\r\n" '(:wait 440) '(:speech "Checking")
            "Continue? " '(:wait 150)
            (list :speech (concat "Continue?" (unless status " ")))
            (lambda () (should (equal (emacsvox-terminal--review-status) "Continue?")))
            '(:key ?\r) "\r\nDone\r\nhost$ " '(:wait 200)
            (if status '(:speech "Done" "host$ ") '(:speech "Done\nhost$ "))
            (lambda () (should-not (equal (emacsvox-terminal--review-status) "Continue?")))
            '(:sent "\r\r"))))))

(ert-deftest emacsvox-eat-running-output-after-answer ()
  "Read each finished group once during a job, even above a progress bar."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (emacsvox-eat-test--running-shell
     9 status nil
     (list "\r\nThree targets\r\nContinue? [Y/n] " '(:wait 150)
           (list :speech (concat "Three targets\nContinue? [Y/n]" (unless status " ")))
           '(:key ?\r) "\r\nPreparing\r\n" '(:wait 400) '(:speech "Preparing")
           "\e7\e[8;1HProgress: [ 12%] [##.........]\e8" '(:wait 400) '(:speech "12 percent")
           "Building a\r\nBuilding b\r\n\e7\e[8;1HProgress: [ 55%] [#####......]\e8"
           '(:wait 400) '(:speech "Building a\nBuilding b")
           "\e7\e[8;1HProgress: [ 74%] [########...]\e8" '(:wait 400) '(:speech)
           "\e7\e[8;1H\e[K\e8Done\r\nhost$ " '(:wait 200)
           (if status '(:speech "Done" "host$ ") '(:speech "Done\nhost$ ")) '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-running-output-choices ()
  "The same burst can be bounded, sampled or queued in every shell."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (dolist (mode '(groups latest all))
      (emacsvox-eat-test--running-shell
       18 status mode
       (list "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\n7\r\n8\r\n9\r\n10\r\n"
             '(:wait 400)
             (pcase mode
               ('groups '(:speech "1\n2\n3\n4\n5\n6\n7\n8\n2 additional lines not spoken"))
               ('latest '(:speech "10"))
               ('all '(:speech "1\n2\n3\n4\n5\n6\n7\n8" "9\n10")))
             "11\r\n" '(:wait 400) (if (eq mode 'latest) '(:speech) '(:speech "11"))
             '(:wait 1600) "12\r\n" '(:wait 400) '(:speech "12")
             "Finished\r\nhost$ " '(:wait 200)
             (if status '(:speech "Finished" "host$ ") '(:speech "Finished\nhost$ "))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-ninth-row-needs-prompt-evidence ()
  "Only an identified ready prompt has a budget separate from eight rows."
  (let ((rows "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\n7\r\n8\r\n")
        (spoken "1\n2\n3\n4\n5\n6\n7\n8"))
    (emacsvox-eat-test--running-shell
     14 nil 'groups
     (list (concat rows "host$ ") '(:wait 400)
           (list :speech (concat spoken "\n1 additional line not spoken"))
           '(:sent "\r")))
    (dolist (status '(nil "[0] 0:shell*" "0 shell"))
      (emacsvox-eat-test--running-shell
       14 status 'groups
       (list (concat rows (if status "host$ " "\e]51;e;B\e\\host$ \e]51;e;C\e\\"))
             '(:wait 400) (list :speech spoken "host$ ") '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-keeps-a-question-after-long-output ()
  "Omitting lines or sampling a burst must not displace a waiting question."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (dolist (mode '(groups latest))
      (emacsvox-eat-test--running-shell
       14 status mode
       (list "\r\n1\r\n2\r\n3\r\n4\r\n5\r\n6\r\n7\r\n8\r\n9\r\nContinue? "
             '(:wait 400)
             (list :speech (concat "1\n2\n3\n4\n5\n6\n7\n8\n1 additional line not spoken\nContinue?"
                                   (unless status " ")))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-question-with-meter ()
  "An update can finish with a question in the same burst as a bar."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (dolist (mode '(groups latest all))
      (emacsvox-eat-test--running-shell
       9 status mode
       (append
        (list "\r\nWorking\r\n" '(:wait 400) '(:speech "Working")
              "80% [####.]\r\n100% [#####]\r\nReboot needed\r\nRestart now? " '(:wait 400)
              (list :speech (concat "Reboot needed\nRestart now?" (unless status " ")))
              '(:sent "\r"))
        (when status
          '(emacsvox-eat-speak-active-area
            (:speech "80% [####.]\n100% [#####]\nReboot needed\nRestart now?"))))))))

(ert-deftest emacsvox-eat-running-output-respects-mute ()
  "Turning off alternate output also discards the pending group."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--running-shell
     9 status 'all
     (list "\r\nStarted\r\n" '(:wait 400) '(:speech "Started")
           "Pending\r\n" (lambda () (emacsvox-terminal--set-alternate-policy 'output nil))
           '(:wait 400) '(:speech) "Muted\r\n" '(:wait 400) '(:speech)
           (lambda () (emacsvox-terminal--set-alternate-policy 'output 'automatic))
           "host$ " '(:wait 300) '(:speech) '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-keeps-question-on-progress-row ()
  "A waiting question takes priority over a progress indicator."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" status)
             (list '(:key ?\r) "\r\n90% [###..] Resume? " '(:wait 400)
                   (list :speech (concat "90% [###..] Resume?" (unless status " ")))
                   '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-progress-and-question ()
  "Use the same milestones and question priority inside and outside a pane."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--running-shell
     8 status nil
     (list "\r\nProgress 10%" '(:wait 400) '(:speech "10 percent")
           "\rProgress 16%" '(:wait 400) '(:speech)
           'emacsvox-eat-speak-retained-status '(:speech "Retained terminal status: 16 percent")
           "\rProgress 25%" '(:wait 150) '(:speech)
           "\rProgress 40%" '(:wait 950) '(:speech "40 percent")
           "\rProgress 60%" '(:wait 100) '(:speech)
           "\r\e[KContinue? " '(:wait 1900)
           (list :speech (concat "Continue?" (unless status " ")))
           '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-progress-stages ()
  "Start a new count on a stage change and retain the latest reading."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--running-shell
     8 status nil
     '("\r\nDownloading 40%" (:wait 1800) (:speech "Downloading, 40 percent")
       "\r\e[KInstalling 40%" (:wait 400) (:speech "Installing, 40 percent")
       "\r\e[KInstalling 93%" (:wait 1800) (:speech "Installing, 93 percent")
       "\r\e[KInstalling 100%" (:wait 1800) (:speech "Installing, 100 percent")
       "\r\e[KInstalled\r\n" (:wait 400) (:speech "Installed")
       (:sent "\r")))))

(ert-deftest emacsvox-eat-running-progress-different-stage-in-reply ()
  "A new stage can finish on the same number as the last reading."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--running-shell
     8 status nil
     (list "\r\nDownloading 40%" '(:wait 600) '(:speech "Downloading, 40 percent")
           "\r\nInstalling 40%\r\nDone\r\nhost$ " '(:wait 400)
           (if status '(:speech "Installing 40%\nDone" "host$ ")
             '(:speech "Installing 40%\nDone\nhost$ "))
           '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-progress-off ()
  "Keep progress available on demand without suppressing ordinary output."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--running-shell
     8 status nil
     (list (lambda () (setq-local emacsvox-eat-progress-feedback 'off))
           "\r\nProgress 10%" '(:wait 2000) '(:speech)
           "\r\e[KProgress: [ 64%] [######....]" '(:wait 3000) '(:speech)
           'emacsvox-eat-speak-retained-status
           '(:speech "Retained terminal status: 64 percent")
           "\r\e[KReady\r\n" '(:wait 400) '(:speech "Ready")
           "Continue? " '(:wait 150) (list :speech (concat "Continue?" (unless status " ")))
           '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-progress-before-prompt ()
  "Exclude the last progress row from a finished command's output."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (dolist (mode '(milestones off))
      (emacsvox-eat-test--running-shell
       8 status nil
       (list (lambda () (setq-local emacsvox-eat-progress-feedback mode))
             "\r\n10%" '(:wait 400)
             (if (eq mode 'off) '(:speech) '(:speech "10 percent"))
             "\r45%" '(:wait 1800)
             (if (eq mode 'off) '(:speech) '(:speech "45 percent"))
             "\r\nDone\r\nhost$ " '(:wait 400)
             (if status '(:speech "Done" "host$ ") '(:speech "Done\nhost$ "))
             '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-progress-intervals ()
  "Read the first positive value, then the latest change at the selected rate."
  (dolist (status '(nil "[0] 0:shell*" "0 shell"))
    (dolist (mode '(periodic detailed))
      (emacsvox-eat-test--running-shell
       8 status 'latest
       (list (lambda () (setq-local emacsvox-eat-progress-feedback mode
                                    emacsvox-eat-progress-interval 2))
             "\r\n0%" '(:wait 200) '(:speech)
             "\r\e[K[###....] 2.5%" '(:wait 150) '(:speech "2.5 percent")
             "\r\e[K3%" '(:wait 100) '(:speech)
             "\r\e[K4%" '(:wait 400)
             (if (eq mode 'detailed) '(:speech "4 percent") '(:speech))
             (list :wait (if (eq mode 'periodic) 1500 0))
             (if (eq mode 'periodic) '(:speech "4 percent") '(:speech))
             "\r\e[K5%" '(:wait 120) '(:speech)
             "\r\e[KFinished\r\n" '(:wait 2200) '(:speech "Finished") '(:sent "\r"))))))

(ert-deftest emacsvox-eat-running-progress-needs-a-command ()
  "Never infer progress from another pane, a caption or a field on its own."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 8
     (list (concat "\e[?1049h\e[8;1H" (emacsvox-eat-test--status-row status) "\e[HProgress 20%")
           '(:wait 250) '(:speech) "\rProgress 50%" '(:wait 400) '(:speech)
           (lambda () (should-not emacsvox-terminal--program))))
    (emacsvox-eat-test--running-shell
     8 status nil
     (list "\r\n\e7\e[4;1H────────────────────────────────────────\e[5;1H70% [####...]\e8"
           '(:wait 500) (if (string-prefix-p "[" status) '(:speech "Split, top pane") '(:speech))
           (lambda () (should-not emacsvox-terminal--program))))))

(ert-deftest emacsvox-eat-running-output-meter-replacement ()
  "Read percentages without the bar and keep the text printed over it."
  (dolist (status '("[0] 0:shell*" "0 shell" nil))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" status)
             '((:key ?\r) "\r\n 10% [###        ]" (:wait 400) (:speech "10 percent")
               "\r 50% [######     ]" (:wait 1800) (:speech "50 percent")
               "\r\e[KDownloaded\r\n" (:wait 400) (:speech "Downloaded")
               "Compiled 100% [lib]\r\n" (:wait 400) (:speech "Compiled 100% [lib]") (:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-reserved-bottom-row ()
  "A program can reserve the bottom row in the first redraw of a full pane."
  (emacsvox-eat-test--replay
   40 6
   '("\e[?1049h\e[6;1H[0] 0:shell*\e[Ha\r\nb\r\nc\r\nd\r\nhost$ build"
     (:wait 100) (:speech) (:key ?\r)
     "\e[Hd\e[K\r\nhost$ build\e[K\r\nFirst\e[K\r\n\e[K\r\n50% [###...]\e[K\e[4;1H"
     (:wait 400) (:speech "First" "50 percent")
     "Second\r\nhost$ \e[K" (:wait 100) (:speech "Second" "host$ ") (:sent "\r"))))

(ert-deftest emacsvox-eat-reply-caption-in-middle ()
  "Keep a numbered output row and stop at identical text in a Screen caption."
  (let* ((rows '("lab$ job" "1 report" "1 report" "lab$ "))
         (screen (list :rows rows :text (string-join rows "\n") :size '(8 . 4)
                       :cursor-row 3 :cursor-column 5
                       :styles '((18 26 (:traits (inverse-like))))))
         (area '(:top 0 :bottom 4)))
    (should (equal (plist-get (emacsvox-terminal--reply-rows
                               screen area 1 2 "lab$ " 'aligned) :rows)
                   '("1 report")))
    (should-not (emacsvox-terminal--reply-rows screen area 1 3 "lab$ " 'aligned))
    (should-not (emacsvox-terminal--reply-rows screen area 2 3 "lab$ " 'aligned))
    ;; Excluding old dialogue cells shortens the preceding output row.
    (let ((view (emacsvox-terminal--uncovered-view screen '(1 1))))
      (should-not (emacsvox-terminal--reply-rows view area 1 3 "lab$ " 'aligned)))))

(ert-deftest emacsvox-eat-running-output-with-status-on-top ()
  "Follow new lines when a top caption leaves an unallocated tail."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*" t)
           '((:key ?\r) "\r\none\r\n" (:wait 300) (:speech "one")
             "two\r\nend\r\nhost$ " (:wait 150) (:speech "two\nend" "host$ ") (:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-restores-last-row ()
  "A final scroll can clear the meter and leave the cursor one row up."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row status)
                   "\e[Ha\r\nb\r\nc\r\nd\r\nhost$ build")
           '(:wait 100) '(:speech) '(:key ?\r)
           "\e[Hd\e[K\r\nhost$ build\e[K\r\nFirst\e[K\r\n\e[K\r\n50% [###...]\e[K\e[4;1H"
           '(:wait 400) '(:speech "First" "50 percent")
           "\e[Hhost$ build\e[K\r\nFirst\e[K\r\nLast\e[K\r\nhost$ \e[K\e7\e[5;1H\e[K\e8"
           '(:wait 300) '(:speech "Last" "host$ ") '(:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-fast-return ()
  "A short job can reserve and clear its last row in the same redraw."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 9
     (list (concat "\e[?1049h\e[9;1H" (emacsvox-eat-test--status-row status)
                   "\e[Ha\r\nb\r\nc\r\nd\r\ne\r\nf\r\nhost$ build")
           '(:wait 100) '(:speech) '(:key ?\r) "\r\nContinue? " '(:wait 300)
           '(:speech "Continue?") '(:key ?\r)
           (concat "\e[Hd\e[K\r\ne\e[K\r\nf\e[K\r\nhost$ build\e[K\r\n"
                   "Continue? \e[K\r\nDone\e[K\r\nhost$ \e[K\e[8;1H\e[K\e[7;7H")
           '(:wait 300) '(:speech "Done" "host$ ") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-running-output-verbosity-and-prompt ()
  "Terse skips the running lines, preserving questions and prompt preferences."
  (dolist (mode '(groups latest all))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*")
             (list (lambda () (setq-local emacsvox-eat-verbosity 'terse
                                          emacsvox-eat-prompt-feedback 'earcon
                                          emacsvox-eat-running-output mode)))
             '((:key ?\r) "\r\nChecking\r\n" (:wait 400) (:speech)
               "Continue? " (:wait 100) (:speech "Continue?") (:icons ask-question)
               (:key ?\r) "\r\nDone\r\nhost$ " (:wait 150) (:speech ready) (:sent "\r\r"))))))

(ert-deftest emacsvox-eat-running-output-no-echo-or-stale-rows ()
  "Leaked input, an old row and a hidden cursor cannot prove new output."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (dolist (change '("\r\n\e[?25lprivate\r\n" "\r\nhost$ secret\r\n"
                      "\e[Hother command\e[K\r\nprivate\r\n"))
      (emacsvox-eat-test--replay
       40 6
       (append (emacsvox-eat-test--shell-start "build" status)
               (list '(:key ?\r) change '(:wait 500) '(:speech) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-running-output-scrolls ()
  "Follow the same scrolling shell after the command has left its pane."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "watch-log" status)
      '((:key ?\r) "\e[1;4r\e[1;16H\r\none\r\ntwo\r\n\e7\e[5;1H[10%] [#.........]\e8"
        (:wait 400) (:speech "one\ntwo" "10 percent")
        "three\r\nfour\r\n" (:wait 400) (:speech "three\nfour")
        "five\r\n" (:wait 400) (:speech "five")
        "\e7\e[5;1H\e[K\e8\e[r\e[4;1Hsix\r\nhost$ " (:wait 200)
        (:speech "six" "host$ ") (:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-rapid-scroll ()
  "Read small groups before rapid scrolling erases the entire display."
  (dolist (status '("[0] 0:shell*" "0 shell"))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" status)
             '((:key ?\r) "\e[1;5r\e[1;12H\r\none\r\n" (:wait 15)
               "two\r\n" (:wait 15) "three\r\n" (:wait 15) "four\r\n" (:wait 15)
               "five\r\n" (:wait 15) "six\r\n" (:wait 15) "seven\r\n" (:wait 300)
               (:speech "one\ntwo" "three\nfour" "five\nsix" "seven")
               "host$ " (:wait 150) (:speech "host$ ") (:sent "\r"))))))

(ert-deftest emacsvox-eat-running-output-holds-the-cursor-row ()
  "Wait briefly for a question, then read only the completed lines."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*")
           '((:key ?\r) "\r\none\r\ntw" (:wait 300) (:speech "one")
             "o\r\nthree\r\nhost$ " (:wait 150) (:speech "two\nthree" "host$ ") (:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-before-another-question ()
  "A new question includes just its unspoken context, without losing its answer boundary."
  (emacsvox-eat-test--replay
   40 9
   '("\e[?1049h\e[9;1H[0] 0:shell*\e[Hhost$ build" (:wait 100) (:speech)
     (:key ?\r) "\r\nCompiling\r\n" (:wait 400) (:speech "Compiling")
     "Only two left\r\nContinue? " (:wait 200) (:speech "Only two left\nContinue?") (:icons ask-question)
     (:key ?y) "y" (:wait 100) (:key ?\r) "\r\nLinking\r\n" (:wait 400) (:speech "Linking")
     "host$ " (:wait 200) (:speech "host$ ") (:sent "\ry\r"))))

(ert-deftest emacsvox-eat-running-output-needs-continuity ()
  "A repaint, a switch or another key ends automatic tracking."
  (dolist (event '("\e[H\e[2Jprivate\r\ntext\r\nmore\r\n"
                   "\e[6;1H[0] 1:other*\e[3;1Hprivate\r\n"
                   (:key ?x)))
    (emacsvox-eat-test--replay
     40 6
     (append (emacsvox-eat-test--shell-start "build" "[0] 0:shell*")
             (list '(:key ?\r) "\r\nWorking\r\n" '(:wait 400) '(:speech "Working")
                   event '(:wait 400)
                   (if (and (stringp event) (string-match-p "other" event))
                       '(:speech "Window 1, other") '(:speech))
                   "private\r\nhost$ " '(:wait 200) '(:speech))))))

(ert-deftest emacsvox-eat-alternate-question-retry ()
  "A retry can follow an empty answer but a status update cannot repeat it."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" 'return "\r\nProceed? " 'return
                  "\r\nPlease type yes or no: "
                  "\e[6;1H[updated]\e[3;24H"
                  (lambda () (eat-self-input 1 ?n)) "n" 'return "\r\nCancelled\r\nhost$ ")
                 '("Proceed?" "Please type yes or no:" "Cancelled" "host$ "))))

(ert-deftest emacsvox-eat-alternate-question-wraps ()
  "Do not break a fingerprint or lose the question to the output limit."
  (let ((key (concat "SHA256:" (make-string 44 ?A)))
        (question "Do you want to keep working on this document?"))
    (should (equal (emacsvox-eat-test--alternate-output
                    "host$ check" 'return (concat "\r\n" key "\r\n" question " "))
                   (list (concat key "\n" question))))
    (emacsvox-eat-test--replay
     40 15
     (list "\e[?1049h\e[15;1H[0] 0:shell*\e[Hhost$ check"
           '(:wait 100) '(:speech) '(:key ?\r)
           (concat (apply #'concat (make-list 9 "\r\nNotice")) "\r\n" question " ")
           '(:wait 150)
           (list :speech (concat (apply #'concat (make-list 8 "Notice\n"))
                                 "1 additional line not spoken\n" question))
           '(:icons ask-question) '(:sent "\r")))))

(ert-deftest emacsvox-eat-alternate-question-at-right-margin ()
  "Keep the end of a question across a wrap at any point in a choice."
  (dolist (text '("Are you sure you want to continue connecting (yes/no/[fingerprint])?"
                  "Proceed to the next section? [Y/n]"))
    (cl-loop for width from (- (length text) 7) to (+ (length text) 2) do
             (ert-info ((format "Width %d" width))
               (emacsvox-eat-test--replay
                width 8
                (list "\e[?1049h\e[8;1H[0] 0:shell*\e[Hhost$ check"
                      '(:wait 100) '(:speech) '(:key ?\r)
                      (concat "\r\n" text " ") '(:wait 150)
                      (list :speech text) #'emacsvox-eat-speak-active-area (list :speech text)
                      '(:icons ask-question) '(:sent "\r")))))))

(ert-deftest emacsvox-eat-alternate-question-answer-wrap ()
  "Keep a wrapped answer out of review and follow the next question."
  (let ((question "Please confirm this change?"))
    (dolist (width (list (1+ (length question)) (+ 3 (length question))))
      (emacsvox-eat-test--replay
       width 8
       (list "\e[?1049h\e[8;1H[0] 0:shell*\e[Hhost$ check"
             '(:wait 100) '(:speech) '(:key ?\r)
             (concat "\r\n" question " ") '(:wait 150) (list :speech question)
             '(:key ?a) '(:key ?b) '(:key ?c) "abc" '(:wait 130) '(:speech)
             #'emacsvox-eat-speak-active-area (list :speech question)
             '(:key ?\r) "\r\nTry again? " '(:wait 150) '(:speech "Try again?")
             '(:sent "\rabc\r"))))))

(ert-deftest emacsvox-eat-alternate-question-scope ()
  "Respect output policy, interruption, concealment and the owning program."
  (dolist (mode (list (lambda () (setq emacsvox-eat-autospeak nil))
                      (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
                      (lambda () (setq emacsvox-terminal--secure-input-active-p t))
                      (lambda () (setq emacsvox-terminal--interpretation-paused t))))
    (should-not (emacsvox-eat-test--alternate-output "host$ check" mode 'return "\r\nReady? ")))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" 'return #'emacsvox-terminal--interrupt-interaction "\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" 'return "\r\nReady? \e[8mhidden\e[m"))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ check" 'return "\r\nhost$ second\r\nReady? "))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ less file" 'return "\r\nChapter\r\nReady? "))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" (lambda () (setq emacsvox-eat-prompt-feedback 'silent))
                  'return "\r\nReady? ")
                 '("Ready?"))))

(ert-deftest emacsvox-eat-alternate-question-timeout ()
  "A program can give up and report a result without waiting for a keystroke."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ check" 'return "\r\nContinue? " "\r\nTimed out\r\nhost$ ")
                 '("Continue?" "Timed out" "host$ "))))

(ert-deftest emacsvox-eat-main-question-stays-ordinary-output ()
  "The main-screen collector reads a question once without an extra cue."
  (emacsvox-eat-test--replay
   40 6
   (append (emacsvox-eat-test--shell-start "check" nil)
           '((:key ?\r) "\r\nContinue? " (:wait 250) (:speech "Continue? ")
             (:icons) (:sent "\r")))))

(ert-deftest emacsvox-eat-ssh-repeated-questions-are-not-prompts ()
  "A login command cannot turn a question into a ready cue."
  (dolist (history '("local$ ssh demo\r\nremote$ ask"
                     "local$ ssh demo ask" "local$ echo ssh demo"))
    (dolist (question '("Price$ " "Amount> " "> "))
      (should-not
       (emacsvox-eat-test--alternate-output
        (concat history "\r\n" question "12") 'return
        (concat "\r\n" question))))))

(ert-deftest emacsvox-eat-direct-shell-clear-waits-for-marker ()
  "If shell integration starts a prompt, wait for its end marker."
  (emacsvox-eat-test--replay
   40 6
   (append
    (emacsvox-eat-test--shell-start "clear" nil)
    '((:key ?\r) "\r\n\e[H\e[J\e]51;e;B\e\\host$ "
      (:wait 120) (:speech) "\e]51;e;C\e\\" (:wait 100) (:speech "host$ ")
      (:sent "\r")))))

(ert-deftest emacsvox-eat-running-output-scrolled-empty-answer ()
  "Screen can trim the space for an empty answer as the question scrolls."
  (cl-labels ((view (rows) (emacsvox-eat-test--pane 'screen-h rows "other" t)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (view '("1" "2" "3" "4" "host$ run")))
           '(:wait 100) '(:speech) '(:key ?\r)
           (view '("2" "3" "4" "host$ run" "Continue? ")) '(:wait 150) '(:speech "Continue?")
           '(:key ?\r) (view '("4" "host$ run" "Continue?" "Working" ""))
           '(:wait 400) '(:speech "Working")
           (view '("host$ run" "Continue?" "Working" "Done" "host$ "))
           '(:wait 150) '(:speech "Done" "host$ ") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-running-output-only-in-active-pane ()
  "Changing text next door cannot enter a running command's reply."
  (dolist (layout '(tmux-v tmux-h screen-v screen-h))
    (dolist (second '(nil t))
      (ert-info ((format "Layout %s, second %s" layout second))
        (cl-labels ((view (rows neighbor) (emacsvox-eat-test--pane layout rows neighbor second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-v screen-v)) 6 12)
           (list (concat "\e[?1049h" (view '("host$ run") "one"))
                 '(:wait 100) '(:speech) '(:key ?\r)
                 (view '("host$ run" "Started" "") "two") '(:wait 400) '(:speech "Started")
                 (view '("host$ run" "Started" "") "three") '(:wait 400) '(:speech)
                 (view '("host$ run" "Started" "Done" "host$ ") "four")
                 '(:wait 150) '(:speech "Done" "host$ ") '(:sent "\r"))))))))

(ert-deftest emacsvox-eat-alternate-output-distinguishes-questions-from-the-shell ()
  "Answering a repeated question must not announce that the shell is ready."
  (dolist (question '("Amount> " "Price$ " "> "))
    (should-not (emacsvox-eat-test--alternate-output
                 (concat "host$ ask\r\n" question "12") 'return
                 (concat "\r\n" question))))
  (should (equal (emacsvox-eat-test--alternate-output
                  "100% complete\r\nAmount> 12\r\nhost$ echo done"
                  'return "\r\ndone\r\nhost$ ")
                 '("done" "host$ ")))
  (dolist (prompt '("host$ " "device> " "user@host:~/new$ "))
    (let ((history (if (string-prefix-p "user@" prompt)
                       "user@host:~$ cd new\r\n"
                     (concat prompt "ask\r\nAmount> 12\r\n"))))
      (should (equal (emacsvox-eat-test--alternate-output
                      (concat history prompt "echo done") 'return
                      (concat "\r\ndone\r\n" prompt))
                     (list "done" prompt))))))

(ert-deftest emacsvox-eat-alternate-output-respects-prompt-and-output-preferences ()
  "Use the ordinary foreground speech, prompt and verbosity controls."
  (let ((reply "\r\nhello\r\n$ "))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ echo hello" (lambda () (setq emacsvox-eat-prompt-feedback 'text))
                    'return reply)
                   '("hello" "$ ")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ echo hello" (lambda () (setq emacsvox-eat-prompt-feedback 'silent))
                    'return reply)
                   '("hello")))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ echo hello" (lambda () (setq emacsvox-eat-verbosity 'terse))
                    'return reply)
                   '("$ ")))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ echo hello" (lambda () (setq emacsvox-eat-autospeak nil))
                 'return reply))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ echo hello" (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
                 'return reply))))

(ert-deftest emacsvox-eat-alternate-output-follows-one-scrolling-shell ()
  "A scrolled command still separates fresh results from visible history."
  (let ((before "one\r\ntwo\r\nthree\r\nfour\r\n$ echo fresh"))
    (should (equal (emacsvox-eat-test--alternate-output
                    before 'return "\e[Hthree\r\nfour\e[K\r\n$ echo fresh\r\nfresh\e[K\r\n$ \e[K")
                   '("fresh" "$ ")))
    (should-not (emacsvox-eat-test--alternate-output
                 before 'return "\e[Helsewhere\r\nfour\r\n$ echo fresh\r\nwrong\r\n$ \e[K"))
    (should (equal (emacsvox-eat-test--alternate-output
                    "one\r\ntwo\r\nthree\r\nfour\r\n$ " 'return
                    "\e[Htwo\r\nthree\r\nfour\e[K\r\n$ \e[K\r\n$ ")
                   '("$ ")))))

(ert-deftest emacsvox-eat-alternate-output-scroll-drops-text-padding ()
  "A right-hand Screen region can lose trailing spaces on an old editor line."
  (let ((before "one\r\ntwo\r\nsame\r\nold text  \r\n$ echo fresh")
        (after "\e[Hsame\e[K\r\nold text\e[K\r\n$ echo fresh\e[K\r\nfresh\e[K\r\n$ \e[K"))
    (should (equal (emacsvox-eat-test--alternate-output before 'return after) '("fresh" "$ ")))
    (dolist (old '("other\r\nold text  " "same\r\n old text  " "same\r\nold  text  " "same \r\nold text  "))
      (should-not (emacsvox-eat-test--alternate-output
                   (concat "one\r\ntwo\r\n" old "\r\n$ echo fresh") 'return after)))))

(ert-deftest emacsvox-eat-alternate-output-scroll-trims-only-text-row ()
  "A command and prompt can confirm a scroll after leaving a short file."
  (dolist (layout '(screen-h tmux-h))
    (cl-labels ((view (rows) (emacsvox-eat-test--pane layout rows "other" t))
                (reply (prior current echo prompt &rest speech)
                  (emacsvox-eat-test--replay
                   41 12
                   (list (concat "\e[?1049h"
                                 (view (list "title" "first" prior "" "host$ echo after")))
                         '(:wait 100) '(:speech) '(:key ?\r)
                         (view (list current "" echo "after" prompt))
                         '(:wait 400) (cons :speech speech) '(:sent "\r")))))
      (reply "peach grape " "peach grape" "host$ echo after" "host$ " "after" "host$ ")
      (reply "peach grape " "peach grape" "host$ echo after2" "host$ ")
      (reply "peach grape " "peach grape" "host$ echo after" "new$ ")
      (reply "peach grape " "peach  grape" "host$ echo after" "host$ ")
      (reply " " "" "host$ echo after" "host$ "))))

(ert-deftest emacsvox-eat-alternate-output-scroll-drops-blank-padding ()
  "A blank row can lose its last space when Screen scrolls a shell reply."
  (let ((before "one\r\ntwo\r\nhistory\r\n \r\n$ echo fresh")
        (after "\e[Hhistory\e[K\r\n\e[K\r\n$ echo fresh\e[K\r\nfresh\e[K\r\n$ \e[K"))
    (should (equal (emacsvox-eat-test--alternate-output before 'return after)
                   '("fresh" "$ ")))
    ;; Different nonblank rows and an overlap made only of padding
    ;; cannot establish that this is the same scrolling shell.
    (dolist (other '("one\r\ntwo\r\nother\r\n \r\n$ echo fresh"
                     "one\r\ntwo\r\nhistory \r\n \r\n$ echo fresh"))
      (should-not (emacsvox-eat-test--alternate-output other 'return after)))
    (should-not (emacsvox-eat-test--alternate-output
                 "one\r\ntwo\r\n \r\n \r\n$ echo fresh" 'return
                 "\e[H\e[K\r\n\e[K\r\n$ echo fresh\e[K\r\nfresh\e[K\r\n$ \e[K"))))

(ert-deftest emacsvox-eat-alternate-output-excludes-repainted-and-private-rows ()
  "Ignore other panes, overwritten rows, concealed cells and password echoes."
  (should-not (emacsvox-eat-test--alternate-output
               "$ run     │right" 'return "\r\nanswer    │private\r\n$         │right\e[3;3H"))
  (should-not (emacsvox-eat-test--alternate-output
               "left│$ run" 'return "\r\nprivate│answer\r\nleft│$ "))
  (should-not (emacsvox-eat-test--alternate-output
               "\e[2;1Hold value\e[H$ run" 'return "\r\nnew value\r\n$ "))
  (should-not (emacsvox-eat-test--alternate-output
               "$ run" 'return "\e[?25l\r\nhidden cursor\r\n$ "))
  (should (equal (emacsvox-eat-test--alternate-output
                  "$ run" 'return "\r\nshown\e[8msecret\e[28m!\r\n$ ")
                 '("shown      !" "$ ")))
  (should (equal
           (emacsvox-eat-test--alternate-output
            "$ run" 'return
            (lambda ()
              (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "sample")))
                (call-interactively #'eat-send-password)))
            "\r\nsample\r\n$ ")
           '("Secure terminal input sent"))))

(ert-deftest emacsvox-eat-alternate-output-cancels-stale-submissions ()
  "A new key, focus change, resize, profile switch or restart cancels the reply."
  (dolist (cancel
           (list (lambda () (eat-self-input 1 ?x))
                 (lambda () (eat-term-send-string-as-yank eat-terminal "next"))
                 (lambda () (let ((emacsvox-eat-autospeak nil))
                              (emacsvox-terminal--check-foreground)))
                 (lambda () (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p)
                                      (lambda () nil)))
                              (emacsvox-terminal--check-foreground)))
                 (lambda () (eat-term-resize eat-terminal 50 6))
                 (lambda () (emacsvox-terminal--set-application-profile 'vim)
                   (emacsvox-terminal--set-application-profile 'terminal))))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ run" 'return cancel "\r\nlate\r\n$ ")))
  (emacsvox-eat-test--alternate-output
   "$ run" 'return
   (lambda ()
     (should (emacsvox-eat-toggle-alternate-screen-output 1))
     (should-not (emacsvox-eat-toggle-alternate-screen-output 0))
     (should-not emacsvox-terminal--alternate-submission)
     (should (emacsvox-eat-toggle-alternate-screen-output))
     (emacsvox-terminal--advance-generation)
     (should (eq emacsvox-terminal--alternate-screen-output 'automatic)))))

(ert-deftest emacsvox-eat-direct-shell-clear-across-height-change ()
  "Another window can shrink the terminal while clear is answering."
  (dolist (resize '(after-newline after-prompt width))
    (emacsvox-eat-test--replay
     40 6
     (append
      (emacsvox-eat-test--shell-start "clear" nil)
      (list '(:key ?\r) "\r\n" '(:wait 100) '(:speech)
            (lambda ()
              (when (eq resize 'after-newline)
                (emacsvox-eat-test--alternate-resize 5)))
            "\e[H\e[2Jhost$ " '(:wait 20) '(:speech)
            (lambda ()
              (unless (eq resize 'after-newline)
                (emacsvox-eat-test--alternate-resize 5 (if (eq resize 'width) 41 40))))
            '(:wait 110) (if (eq resize 'width) '(:speech) '(:speech "host$ "))
            '(:sent "\r"))))))

(ert-deftest emacsvox-eat-alternate-output-matches-replies-after-height-changes ()
  "An extra window can change the height between Return and a verified reply."
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ " 'return
                  (lambda () (emacsvox-eat-test--alternate-resize 5))
                  "\e[2;1Hhost$ ")
                 '("host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "earlier\r\nhost$ echo result" 'return
                  (lambda () (emacsvox-eat-test--alternate-resize 8))
                  "\e[3;1Hresult\r\nhost$ ")
                 '("result" "host$ ")))
  (should (equal (emacsvox-eat-test--alternate-output
                  "host$ run" 'return "\r\nfirst"
                  (lambda () (emacsvox-eat-test--alternate-resize 8)
                    (emacsvox-eat-test--alternate-resize 6)
                    (emacsvox-eat-test--finish-screen-burst))
                  "\e[H\e[2Jhost$ run\r\nfirst\r\nsecond\r\nhost$ ")
                 '("first\nsecond" "host$ "))))

(ert-deftest emacsvox-eat-alternate-output-rejects-uncertain-resizes ()
  "Width changes, replaced rows and scrolling must still cancel the reply."
  (dolist (reply '("\e[Hchanged\e[3;1Hresult\r\nhost$ "
                   "\e[2;1Hhost$ different\e[3;1Hresult\r\nhost$ "
                   "\e[2;1Hhost$ run more\e[3;1Hresult\r\nhost$ "
                   "\e[3;1Hresult\r\nnew$ "))
    (should-not (emacsvox-eat-test--alternate-output
                 "earlier\r\nhost$ run" 'return
                 (lambda () (emacsvox-eat-test--alternate-resize 7))
                 reply)))
  (should-not (emacsvox-eat-test--alternate-output
               "host$ run" 'return
               (lambda () (emacsvox-eat-test--alternate-resize 7 50))
               "\r\nresult\r\nhost$ "))
  ;; Restoring the original height must not make a scroll look safe.
  (should-not (emacsvox-eat-test--alternate-output
               "one\r\ntwo\r\nthree\r\nfour\r\n$ echo fresh" 'return
               (lambda () (emacsvox-eat-test--alternate-resize 8)
                 (emacsvox-eat-test--alternate-resize 6))
               "\e[Hthree\r\nfour\e[K\r\n$ echo fresh\r\nfresh\e[K\r\n$ \e[K")))

(ert-deftest emacsvox-eat-alternate-output-keeps-duplicates-and-bounds-long-replies ()
  "Use the usual output limit and keep identical lines in the reply."
  (should (equal (emacsvox-eat-test--alternate-output
                  "desk$ run" 'return "\r\nsame\r\nsame\r\ndesk$ ")
                 '("same\nsame" "desk$ ")))
  (let ((emacsvox-terminal--maximum-output-lines 1))
    (should (equal (emacsvox-eat-test--alternate-output
                    "$ run" 'return "\r\nfirst\r\nsecond\r\nthird\r\n$ ")
                   '("first\n2 additional lines not spoken" "$ ")))))

(ert-deftest emacsvox-eat-alternate-output-does-not-speak-continued-input ()
  "A late multiline echo or two submissions can include another input row."
  (let ((draft "echo start\necho more")
        (reply "echo start\r\necho more\r\nresult\r\n$ "))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ " (lambda () (eat-term-send-string-as-yank eat-terminal draft))
                 'return reply))
    (should-not (emacsvox-eat-test--alternate-output
                 "$ " (lambda ()
                        (eat-line-mode)
                        (goto-char (point-max))
                        (insert draft)
                        (eat-line-send-input))
                 reply)))
  (should-not (emacsvox-eat-test--alternate-output
               "$ " 'return 'return "first\r\none\r\n$ second\r\ntwo\r\n$ ")))

(ert-deftest emacsvox-eat-alternate-output-waits-for-the-whole-prompt ()
  "A split redraw can pause at the prompt sign before the final space."
  (should (equal (emacsvox-eat-test--alternate-output
                  "$ run" (lambda () (setq emacsvox-eat-prompt-feedback 'text))
                  'return "\r\nresult\r\n$" " ")
                 '("result" "$ "))))

(ert-deftest emacsvox-eat-alternate-output-line-return-at-empty-live-prompt ()
  "Submit exactly one newline at a live shell prompt before the status row."
  (pcase-dolist (`(,before ,prompt)
                 '(("\e[6;1H[demo] 0:bash*\e[H" "host$ ")
                   ("\e[6;1H[demo] 0:tmux*\e[H" "host$ ")
                   ("\e[6;1H[demo] 0:bash*\e[HWelcome\r\n\r\n" "demo@host:~$ ")
                   ("host$ echo earlier\r\nearlier\r\n" "host$ ")))
    (let (sent)
      (should
       (equal
        (emacsvox-eat-test--alternate-output
         (concat before prompt)
         (lambda ()
           (eat-line-mode)
           (eat-term-set-parameter eat-terminal 'input-function
                                   (lambda (_ text) (push text sent)))
           (should (= (point) (eat-term-display-cursor eat-terminal)))
           (should (< (point) (eat-term-end eat-terminal)))
           (execute-kbd-macro (kbd "RET")))
         (concat "\r\n" prompt))
        (list prompt)))
      (should (equal sent '("\n"))))))

(ert-deftest emacsvox-eat-alternate-output-line-return-leaves-review-and-drafts-alone ()
  "Do not send input from a review position or an uncertain terminal."
  (dolist (case '(off automatic review draft hidden foreign command protected prefix
                      programmatic uncertain question continuation repeated
                      banner-question first-question other-content
                      repeated-question repeated-price after-ssh interpreter))
    (let (sent)
      (emacsvox-eat-test--alternate-output
       (concat "\e[6;1H[demo] 0:bash*\e[Hhost$ echo earlier\r\nearlier\r\n"
               (pcase case
                 ('hidden "\e[?25lhost$ ")
                 ('uncertain "\e[6;1H[demo] 0:editor*\e[3;1Hchoice> ")
                 ;; A Bash builtin leaves the tmux status bar saying bash.
                 ('question "Amount> ")
                 ('continuation "> ")
                 ('banner-question "\e[HWelcome\e[K\r\n\e[K\r\nAmount> ")
                 ('repeated "> next\r\n> ")
                 ('repeated-question "Amount> 12\r\nAmount> ")
                 ('repeated-price "Price$ 12\r\nPrice$ ")
                 ('interpreter "\e[H\e[Klab=> select 1;\r\n\e[K1\r\n\e[Klab=> ")
                 ('after-ssh "host$ ssh demo\r\nremote$ echo ok\r\nremote$ ")
                 ('first-question "\e[H\e[KAmount> \e[2;1H\e[K\e[1;9H")
                 ('other-content "\e[H\e[Khost# \e[1;7H")
                 ('foreign "Confirm? ")
                 ('command "host$ echo $ ")
                 (_ "host$ ")))
       (lambda ()
         (eat-line-mode)
         (eat-term-set-parameter eat-terminal 'input-function
                                 (lambda (_ text) (push text sent)))
         (pcase case
           ('off (setq emacsvox-terminal--alternate-screen-output nil))
           ('automatic (setq emacsvox-terminal--alternate-screen-output 'automatic))
           ('interpreter (emacsvox-terminal--refine-view :reader-field '(:kind repl :prefix "lab=> ")))
           ('review (goto-char (point-min)))
           ('draft (save-excursion (goto-char (point-max)) (insert "draft")))
           ('protected (setq emacsvox-terminal--output-skip-row-p 'protected)))
         (let ((start (point)))
           (condition-case nil
               (pcase case
                 ('prefix (execute-kbd-macro (kbd "C-u RET")))
                 ('programmatic (eat-line-send-input))
                 (_ (execute-kbd-macro (kbd "RET"))))
             (text-read-only nil))
           (should (= (point) start)))
         (when (eq case 'draft)
           (should (equal (buffer-substring-no-properties (eat-term-end eat-terminal) (point-max))
                          "draft")))))
      (should-not sent))))

(ert-deftest emacsvox-eat-bash-command-error-is-spoken ()
  "A real semi-char Bash command error is presented before its next prompt."
  (skip-unless (executable-find "bash"))
  (let ((buffer (generate-new-buffer " *emacsvox-eat-bash-error*"))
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
                     buffer "emacsvox-eat-bash-error"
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
                   eat-terminal "PS1='EATERR> '; PROMPT_COMMAND=\n")
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATERR> " (emacsvox-eat-test--screen-text)))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () (null emacsvox-terminal--quiescence-timer))))
                  (setq submissions nil)
                  (let ((typed ""))
                    (dolist
                        (character
                         (string-to-list "emacsvox-no-such-comman"))
                      (setq typed (concat typed (string character)))
                      (eat-self-input 1 character)
                      (should
                       (emacsvox-eat-test--wait-until
                        process
                        (lambda ()
                          (string-suffix-p
                           (concat "EATERR> " typed)
                           (emacsvox-eat-test--screen-text)))))))
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda () (null emacsvox-terminal--quiescence-timer))))
                  (setq submissions nil)
                  ;; Submit immediately after the final echoed character, as a
                  ;; person normally does when finishing a command.
                  (eat-self-input 1 ?d)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (string-suffix-p
                       "EATERR> emacsvox-no-such-command"
                       (emacsvox-eat-test--screen-text)))))
                  (eat-self-input 1 'return)
                  (should
                   (emacsvox-eat-test--wait-until
                    process
                    (lambda ()
                      (and
                       (string-suffix-p
                        "EATERR> " (emacsvox-eat-test--screen-text))
                       (null emacsvox-terminal--quiescence-timer)))))
                  (should (emacsvox-terminal--following-live-p))
                  (should
                   (equal
                    (mapcar #'car submissions)
                    '("bash: emacsvox-no-such-command: command not found\nEATERR> "))))
              (emacsvox-eat-test--stop-process process))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-eat-running-output-reserved-row-in-chunks ()
  "A meter can take the bottom row after the cursor arrives there."
  (let ((start "\r\n\r\n\e7\e[0;5r\e8\e[1A\e7\e[6;1HProgress: [  0%] [..................] \e8"))
    (dolist (split '(2 4 18 26 41))
      (ert-info ((format "Split at %d" split))
        (emacsvox-eat-test--replay
         40 6
         (list "a\r\nb\r\nc\r\nd\r\ne\r\nContinue? [Y/n] " '(:wait 400)
               '(:speech "a\nb\nc\nd\ne\nContinue? [Y/n] ") '(:key ?\r)
               (substring start 0 split) (substring start split) '(:wait 400) '(:speech)
               "Preparing\r\nUnpacking sample-1\r\n" '(:wait 300)
               '(:speech "Preparing\nUnpacking sample-1") '(:sent "\r")))))))

(ert-deftest emacsvox-eat-running-output-meter-and-lines-in-same-burst ()
  "Either the preceding or following chunk can confirm a meter overwrite."
  (let* ((bar "\e7\e[6;0f\e[42mProgress: [  0%]\e[49m [..................] \e8")
         (start (concat "\r\n\r\n\e7\e[0;5r\e8\e[1A" bar))
         (lines "Preparing sample-1\r\nUnpacking sample-1\r\n")
         (burst (concat start lines (replace-regexp-in-string " 0%" "12%" bar))))
    ;; Split on the blank row, in the bar, in the overlapping text,
    ;; before the next bar and just before the bar's final space.
    (dolist (split (list 4 26 (- (length start) 3) (+ (length start) 22)
                         (+ (length start) (length lines)) (- (length burst) 3)))
      (ert-info ((format "Split at %d" split))
        (emacsvox-eat-test--replay
         40 6
         (list "a\r\nb\r\nc\r\nd\r\ne\r\nContinue? [Y/n] " '(:wait 400)
               '(:speech "a\nb\nc\nd\ne\nContinue? [Y/n] ") '(:key ?\r)
               (substring burst 0 split) (substring burst split) '(:wait 400)
               '(:speech "Preparing sample-1\nUnpacking sample-1" "12 percent")
               '(:sent "\r")))))))

(ert-deftest emacsvox-eat-running-output-overwrites-meter ()
  "Read the exact replacement across chunks, excluding leftover meter cells."
  (let ((bar "Progress: [ 40%] [########............] ")
        (line "Setting up sample-1##.."))
    (dotimes (split (1+ (length line)))
      (ert-info ((format "Split at %d" split))
        (should (equal (emacsvox-eat-test--rendered-burst
                        (list (concat "\r\n" bar "\r") nil
                              (substring line 0 split)
                              (concat (substring line split) "\r\n")))
                       (list "40 percent" line)))))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n\e7\e[3;1H" bar "\e8") nil
                          "Preparing\r\nUnpacking sample-1\r\n"))
                   '("40 percent" "Preparing\nUnpacking sample-1")))))

(ert-deftest emacsvox-eat-running-output-replaces-percentage ()
  "Keep the line that replaces a recognised percentage across split writes."
  (let ((status "Progress: [100%]"))
    ;; Clearing an extra cell or writing a longer replacement moves
    ;; the old right edge.  A write can straddle the last old cell.
    (pcase-dolist (`(,erase ,line) '(("\e[K" "Installing third")
                                     ("                \r" "Installing third")
                                     ("                 \r" "Installing third")
                                     ("\r\n" "Installing third")
                                     ("" "Installing third item")))
      (let ((update (concat erase line "\r\n")))
        (dotimes (split (1+ (length update)))
          (ert-info ((format "Update %S, split at %d" update split))
            (let ((spoken (emacsvox-eat-test--rendered-burst
                           (list "\r\nPreparing\r\n" nil "Progress: [ 12%]\r" nil
                                 (concat status "\r") nil (substring update 0 split)
                                 (substring update split) nil "Ready\r\n"))))
              (should (equal (mapcar #'string-trim-right spoken)
                             (list "Preparing" "12 percent" "100 percent" line "Ready")))))))))
  (dolist (chunks '(("100%\r" nil "100%\r" nil "ok\r\n")
                    ("100%" nil "\rok\r\n")
                    ("100%\r" nil "o" "k\r\n")
                    ("100%" nil "\r\e[Kok\r\n")
                    ("100%\r" nil "\e[K" nil "ok\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (append '("\r\nPreparing\r\n" nil) chunks))
                   '("Preparing" "100 percent" "ok")))))

(ert-deftest emacsvox-eat-running-output-first-percentage ()
  "A command can append its first percentage and then reuse that row."
  (pcase-dolist (`(,first ,replacement ,expected)
                 '(("\r\n12%\r" "Done" ("12 percent" "Done"))
                   ("\r\n12%\r" "" ("12 percent"))
                   ("\r\n12%\r" "\r\nDone" ("12 percent" "Done"))
                   ("\r\n12%" "\rDone" ("12 percent" "Done"))
                   ("\r\n100%\r" "OK" ("100 percent" "OK"))
                   ("\r\nPreparing\r\n15%\r" "\e[KDone" ("Preparing" "15 percent" "Done"))
                   ("\r\n1\r\n2\r\n3\r\n4\r\n5\r\n12%\r" "Done" ("1\n2\n3\n4\n5" "12 percent" "Done"))))
    (dotimes (split (1+ (length replacement)))
      (ert-info ((format "First row %S, split at %d" first split))
        (should (equal (emacsvox-eat-test--rendered-burst
                        (list first nil (substring replacement 0 split)
                              (concat (substring replacement split) "\r\n")))
                       expected)))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\n12%\r" nil "Continue? "))
                 '("12 percent" "Continue? ")))
  (should-not (emacsvox-eat-test--rendered-burst
               '("\r\n\e[8m12%\e[0m\r" nil "Done\r\n")))
  (dolist (start '("\r\n12%\r" "\r\n\e[8m12%\e[0m\r"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list start nil "\e[2J\e[Hchanged\r\nmore\r\n"))
                   (unless (string-search "\e[8m" start) '("12 percent"))))))

(ert-deftest emacsvox-eat-running-output-percentage-boundary ()
  "Only a confirmed numeric status can establish the replacement row."
  (dolist (row '("Save 50%" "Save 50%? " "100% completed"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list "\r\nPreparing\r\n" nil row nil "\r\e[Kchanged\r\nmore\r\n"))
                   (list "Preparing" row))))
  (dolist (chunks '(("100%\r" nil "\e[2J\e[Hchanged\r\nmore\r\n")
                    ("100%\r" nil "\e[1A\e[Kchanged\r\nmore\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (append '("\r\nPreparing\r\n" nil) chunks))
                   '("Preparing" "100 percent"))))
  (dolist (chunks '(("100%\r" "\e[Kchanged\r\nmore\r\n")
                    ("\e[8m100%\e[0m\r" nil "\e[Kchanged\r\nmore\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (append '("\r\nPreparing\r\n" nil) chunks))
                   '("Preparing"))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\nPreparing\r\n" nil "100%\r" nil
                    "\e[Ksaved \e[8mSECRET\e[0m\r\nContinue? "))
                 '("Preparing" "100 percent" "saved       \nContinue? ")))
  (should (equal (emacsvox-eat-test--paste-output
                  "100%" '("100%" return "\r\nSave 50% today\r\n"))
                 '("Pasted clipboard input" "Save 50% today"))))

(ert-deftest emacsvox-eat-running-output-several-overwrites ()
  "Several completed lines can each overwrite a meter in a single update."
  (let* ((bar "\e[42m35%\e[49m [########......................] ")
         (first (concat "\r\n\e7\e[3;1H" bar "\e8"))
         (lines (concat "Preparing\r\nOne.##\r\n\e7\e[4;1H" bar "\e8Two##..\r\n\e7\e[5;1H"))
         (last-bar (concat bar "\e8"))
         (more (concat lines last-bar)))
    (dolist (chunks (list (list first nil more) (list (concat first more))
                          (list (concat first lines) last-bar)))
      (dolist (emacsvox-eat-running-output '(groups latest))
        (let ((lines (if (eq emacsvox-eat-running-output 'latest) "Two##.." "Preparing\nOne.##\nTwo##..")))
          (should (equal (emacsvox-eat-test--rendered-burst chunks)
                         (if (memq nil chunks) (list "35 percent" lines) (list lines "35 percent")))))))))

(ert-deftest emacsvox-eat-running-output-meter-cleared-before-redisplay ()
  "A whole job can finish in one update, leaving only changing fill."
  (let* ((first "\r\n\e7\e[3;1H\e[42m10%\e[49m [##............................] \e8")
         (next "\e7\e[4;1H\e[42m50%\e[49m [###############...............] \e8")
         (burst (concat first "Preparing\r\nOne.##\r\n" next "Two##..\r\n")))
    (should (equal (emacsvox-eat-test--rendered-burst (list burst))
                   '("Preparing\nOne.##\nTwo##..")))
    (let ((emacsvox-eat-running-output 'latest))
      (should (equal (emacsvox-eat-test--rendered-burst (list burst)) '("Two##.."))))))

(ert-deftest emacsvox-eat-running-output-fast-meter-in-chunks ()
  "Do not lose completed output when a chunk ends inside a temporary bar."
  (let* ((draw "\e7\e[5;1H\e[42m")
         (first (concat "\r\n\r\n\e7\e[0;4r\e8\e[1A" draw "10%\e[49m [##..................] \e8"))
         (next (concat first "Preparing\r\nFirst row\r\n" draw "50%\e[49m [##########..........] \e8"))
         (last (concat next "Later row\r\n" draw "100%\e[49m [####################] \e8\r\n"))
         (burst (concat last "\e7\e[0;5r\e8\e[1A\e[JFinished\r\n")))
    ;; Stop after allocating the row, during a partial draw, or
    ;; while freeing that row before the last message.
    (dolist (cuts (list '(4) (list 4 (string-search draw first))
                        (list 4 (string-search draw next (length first)))
                        (list (- (length first) 9)) (list (- (length next) 29))
                        (list (- (length last) 7)) (list (length last))))
      (ert-info ((format "Split at %S" cuts))
        (emacsvox-eat-test--replay
         40 5 (append '("a\r\nb\r\nc\r\nd\r\nContinue? " (:wait 400)
                        (:speech "a\nb\nc\nd\nContinue? ") (:key ?\r))
                      (cl-loop for (a b) on (cons 0 cuts) collect (substring burst a b))
                      '((:wait 400) (:speech "Preparing\nFirst row\nLater row\nFinished")
                        (:sent "\r"))))))))

(ert-deftest emacsvox-eat-running-output-preserves-styled-punctuation ()
  "Keep ordinary punctuation and bracketed text even next to a meter."
  (dolist (bar '("" "\e7\e[5;1H35% [######]\e8"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n" bar) nil
                          "File \e[33m...]\e[0m\r\nData[\e[33m######]\e[0m\r\n"))
                   (append (unless (string-empty-p bar) '("35 percent")) '("File ...]\nData[######]")))))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\nOne\e[33m.......]\e[0m\r\nTwo\e[33m.......]\e[0m\r\n"
                    "New\e[33m#####..]\e[0m\r\nLonger\e[33m###....]\e[0m\r\n"))
                 '("One.......]\nTwo.......]\nNew#####..]\nLonger###....]"))))

(ert-deftest emacsvox-eat-running-output-needs-a-visible-meter ()
  "A partial redraw or concealed text cannot establish a progress bar."
  (dolist (chunks '(("\r\n\r\n" "\e[1Achanged\r\nmore\r\n")
                    ("\r\npartial" "\r\e[Kchanged\r\nmore\e[33m###.....]\e[0m\r\n")))
    (should-not (emacsvox-eat-test--rendered-burst chunks)))
  (should (equal (emacsvox-eat-test--rendered-burst
                  '("\r\npartial" "\r\e[Kchanged\r\nmore" nil "\r\nfresh\r\n"))
                 '("fresh")))
  (let ((bar "35% [###.......]"))
    (should (equal (emacsvox-eat-test--rendered-burst
                    (list (concat "\r\n\e7\e[5;1H" bar "\e8") nil "Update\r\n"))
                   '("35 percent" "Update")))
    (should-not (emacsvox-eat-test--rendered-burst
                 (list (concat "\r\n\e7\e[5;1H\e[8m" bar "\e[0m\e8") nil "Update\r\n")))))

(ert-deftest emacsvox-eat-running-output-ordered-limits ()
  "Preserve duplicate lines and long words across groups, bounding floods."
  (let ((emacsvox-eat-running-output 'all)
        (emacsvox-terminal--maximum-output-lines 2)
        (emacsvox-terminal--maximum-output-characters 6))
    (should (equal (emacsvox-eat-test--rendered-burst
                    '("\r\none\r\naa\r\naa\r\nabcdefgh\r\nend\r\n"))
                   '("one\naa" "aa" "abcdef" "gh\nend"))))
  (let* ((emacsvox-eat-running-output 'all)
         (rows (make-list 260 "same"))
         (spoken (emacsvox-eat-test--rendered-burst
                  (list (concat "\r\n" (string-join rows "\r\n") "\r\n")))))
    (should (equal (split-string (string-join spoken "\n") "\n")
                   (append (make-list 256 "same") '("4 additional lines not spoken"))))))

(provide 'emacsvox-terminal-shell-tests)
;;; emacsvox-terminal-shell-tests.el ends here
