;;; emacsvox-terminal-layout-tests.el --- Active panes and nested multiplexers  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-layout-reusable-geometry ()
  "Review and movement can label the same rectangles without changing them."
  (let* ((screen '(:rows ("one" "───" "two" "───" "tri" "───" "end")))
         (id '(tmux "test" "0"))
         (window '(0 0 7 3))
         (focus '(4 0 5 3))
         (regions (emacsvox-terminal--visible-regions screen nil id window focus))
         (location (list id window focus '(3 . 0) nil regions))
         (origin (list id window '(0 0 1 3) '(3 . 0) nil nil)))
    (should (string-search "Middle pane 1 of 2. Middle pane 2 of 2, selected."
                           (emacsvox-terminal--layout-window location nil 0 0)))
    (should (equal (cadr (emacsvox-terminal--window-change (list origin) (list location) nil))
                   "Middle pane 2 of 2"))
    (should (equal regions '(((0 0 1 3)) ((2 0 3 3)) ((4 0 5 3)) ((6 0 7 3)))))))

(ert-deftest emacsvox-eat-screen-highlighted-table-row ()
  "Two aligned measurement columns identify a highlighted table row."
  (dolist (number '("     17" "1234567"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[?25l\e[H     ID user   sz   dt CPU% MEM% Name\r\n"
                   (emacsvox-eat-test--status-row (concat number " sample  20   0  0.1  3.2  job"))
                   "\e[3;1Hother\r\nfour\r\ncontrols\e[6;1H"
                   (emacsvox-eat-test--status-row "   0 work") "\e[5;1H")
           '(:wait 140)
           (lambda ()
             (should-not (plist-get emacsvox-terminal--screen-snapshot :layout))
             (should (string-search "CPU%" (car (plist-get emacsvox-terminal--screen-snapshot :rows)))))))))

(ert-deftest emacsvox-eat-screen-keep-numbered-region-boundaries ()
  "Even a caption containing figures can separate two real regions."
  (dolist (title '("   1 build 20 0 200" "   1 build 0.1 3.2 test" "1234567 build 20 0 200"
                   "   10 build 0.1 3.2 test" "1234567 build 0.1 3.2 test"))
    (emacsvox-eat-test--replay
     40 6
     (list (concat "\e[?1049h\e[?25l\e[HPRIVATE    CPU%   MEM%\r\n"
                   (emacsvox-eat-test--status-row title)
                   "\e[3;1Hactive\r\nfour\r\ncontrols\e[6;1H"
                   (emacsvox-eat-test--status-row "   0 work") "\e[5;1H")
           '(:wait 140)
           (lambda ()
             (should (equal (car (plist-get emacsvox-terminal--screen-snapshot :rows)) "active"))
             (should-not (string-search "PRIVATE" (emacsvox-terminal--active-review-text))))))))

(ert-deftest emacsvox-eat-screen-table-heading-stays-in-its-region ()
  "A heading in another region cannot turn an aligned caption into data."
  (emacsvox-eat-test--replay
   40 7
   (list (concat "\e[?1049h\e[?25l\e[H     ID user   sz   dt CPU% MEM% Name\r\n"
                 (emacsvox-eat-test--status-row "   1 table")
                 "\e[3;1HPRIVATE\r\n"
                 (emacsvox-eat-test--status-row "1234567 sample  20   0  0.1  3.2  job")
                 "\e[5;1Hactive\e[7;1H"
                 (emacsvox-eat-test--status-row "   0 work") "\e[5;1H")
         '(:wait 140)
         (lambda ()
           (should (equal (car (plist-get emacsvox-terminal--screen-snapshot :rows)) "active"))
           (should (equal (emacsvox-terminal--active-review-text) "active"))))))

(ert-deftest emacsvox-eat-panes-read-just-the-active-document ()
  "A busy neighbour cannot delay a page, become document text or own a key."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "%s second=%S" layout second))
        (cl-labels ((view (rows counter)
                      (emacsvox-eat-test--pane layout rows counter second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-h screen-h)) 12 6)
           (list
            (lambda () (setq emacsvox-terminal--alternate-screen-output t))
            (concat "\e[?1049h" (view '("host$ less file") "A")) '(:wait 100) '(:speech)
            '(:key ?\r) (view '("one" "two" "three" "four" ":") "B")
            '(:wait 35) (view '("one" "two" "three" "four" ":") "B2")
            '(:wait 35) '(:speech "one\ntwo\nthree\nfour")
            '(:key ?\s) (view '("one" "two" "three" "four" ":") "C")
            '(:wait 100) '(:speech)
            (view '("five" "six" "seven" "eight" ":") "D")
            '(:wait 100) '(:speech "five\nsix\nseven\neight")
            '(:key ?\r) (view '("six" "seven" "eight" "nine" ":") "E")
            '(:wait 100) '(:speech "nine")
            '(:key up) (view '("five" "six" "seven" "eight" ":") "F")
            '(:wait 100) '(:speech "five") '(:sent "\r \r\e[A")
            (lambda ()
              (should-not (string-match-p "INACTIVE" (prin1-to-string emacsvox-terminal--last-screen-diff)))
              (should (string-match-p "INACTIVE F" (emacsvox-eat-test--review-text)))))))))))

(ert-deftest emacsvox-eat-panes-read-shell-results ()
  "Read completion, command output and the prompt from the active region."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "%s second=%S" layout second))
        (cl-labels ((view (rows counter)
                      (emacsvox-eat-test--pane layout rows counter second)))
          (emacsvox-eat-test--replay
           41 (if (memq layout '(tmux-h screen-h)) 12 6)
           (list
            (lambda () (setq emacsvox-terminal--alternate-screen-editing t
                             emacsvox-terminal--alternate-screen-output t))
            (concat "\e[?1049h" (view '("host$ cd sr") "A")) '(:wait 100) '(:speech)
            '(:key ?\t) (view '("host$ cd sr") "B") '(:wait 100) '(:speech)
            (view '("host$ cd src/") "C") '(:wait 100) '(:speech "src/")
            (view '("host$ echo hi") "D") '(:wait 100) '(:speech)
            '(:key ?\r) (view '("host$ echo hi" "hi" "host$ ") "E") '(:wait 100)
            '(:speech "hi" "host$ ")
            (view '("host$ echo hi" "hi" "host$ clear") "F") '(:wait 100) '(:speech)
            '(:key ?\r) (view '("host$ ") "G") '(:wait 100)
            '(:speech "host$ ") '(:sent "\t\r\r"))))))))

(ert-deftest emacsvox-eat-tmux-nested-screen-questions ()
  "Use Screen's own reader under tmux, including a field, copy mode and an outer switch."
  (let* ((outer "\e[7;1H[outer] 0:ssh*")
         (caption (concat "\e[6;1H" (emacsvox-eat-test--status-row "0 work")))
         (home (concat caption "\e[5;1H\e[K\e[3;7H")))
    (emacsvox-eat-test--replay
     40 7
     (list (concat "\e[?1049h" outer caption "\e[Hfirst row\r\nsecond row\r\nwork$ ")
           '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?k) "\e[5;1H\e[7mReally kill this window [y/n]\e[m"
           '(:wait 110) '(:speech "Screen. Kill this window? y for yes, n for no.") '(:icons ask-question)
           '(:key ?\C-b) '(:key ?o) '(:wait 110) '(:speech "Only one pane, ssh") '(:icons select-object)
           '(:key ?n) home '(:wait 110) '(:speech "Cancelled") '(:icons n-answer)
           '(:key ?\C-a) '(:key ?A) "\e[5;1H\e[7mSet window's title to: work"
           '(:wait 110) '(:speech "Screen. Window title, work")
           '(:key ?s) "s" '(:wait 110) '(:speech ?s)
           '(:key ?\C-g) (concat "\e[m" home) '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-a) '(:key ?\[) (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+100)")
           '(:wait 110) '(:speech "Screen. Copy mode. Row 3, column 7")
           '(:key up) (concat caption "\e[2;7H") '(:wait 110) '(:speech "second row")
           '(:key ?\C-b) '(:key ?\C-b) "\e[Hprevious page\e[1;7H"
           '(:wait 110) '(:speech "previous page")
           '(:key down) "\e[2;7H" '(:wait 110) '(:speech "second row")
           '(:key ?\C-b) '(:key ?n) "\e[2J\e[7;1H[outer] 1:local*\e[HPRIVATE$ "
           '(:wait 110) '(:speech "tmux. Window 1, local")
           '(:sent "\C-ak\C-bon\C-aAs\C-g\C-a[\e[A\C-b\C-b\e[B\C-bn")))))

(ert-deftest emacsvox-eat-gnu-screen-nested-tmux ()
  "A covered inner bar keeps its identity through a confirmation and a prompt."
  (let ((bar "\e[6;1H[lab] 0:logs*\e[K\e[1;7H")
        (caption (format "\e[7;1H\e[7m%-41s\e[m" "  0 outer")))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h" caption "\e[Hwork$ " bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")
           '(:wait 110) '(:speech "tmux. Kill pane 0? Lowercase y for yes, n for no.") '(:icons ask-short-question)
           '(:key ?\C-a) '(:key ?\t) '(:wait 110) '(:speech "Only one region") '(:icons warn-user)
           '(:key ?n) bar '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?$) (emacsvox-eat-test--tmux-field "(rename-session) lab")
           '(:wait 110) '(:speech "tmux. Rename session, lab")
           '(:key ?\C-a) '(:key ?a) (emacsvox-eat-test--tmux-field "(rename-session) lab" 17)
           '(:wait 110) '(:speech ?l)
           '(:key end) (emacsvox-eat-test--tmux-field "(rename-session) lab")
           '(:wait 110) '(:speech "End of field")
           '(:key ?s) (emacsvox-eat-test--tmux-field "(rename-session) labs")
           '(:wait 110) '(:speech ?s)
           '(:key ?\C-g) bar '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?n)
           "\e[6;1H[lab] 0:logs- 1:build*\e[K\e[1;7H" '(:wait 120) '(:speech "tmux. Window 1, build")
           '(:key ?\C-b) '(:key ?o) '(:wait 120) '(:speech "Only one pane, build")
           '(:sent "\C-bx\C-a\tn\C-b$\C-aa\e[Fs\C-g\C-bn\C-bo")))))

(ert-deftest emacsvox-eat-tmux-nested-screen-split ()
  "Bound inner input to the active pane, including a title next to private text."
  (let* ((neighbour "PRIVATE")
         (body (emacsvox-eat-test--pane 'tmux-h '("work$ ") neighbour t))
         (caption (format "\e[11;1H\e[7m%-41s\e[m\e[7;7H" "  0 build"))
         (prompt "\e[10;1H\e[7mSet window's title to: build\e[m"))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" body caption) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?A) prompt '(:wait 110) '(:speech "Screen. Window title, build")
           (lambda () (should (equal (emacsvox-terminal--active-review-text) "Window title, build")))
           '(:key ?\C-g) (concat body caption) '(:wait 100) '(:speech "Cancelled")
           '(:key ?\C-a) '(:key ?A) (concat prompt "\e[1;4H")
           '(:wait 110) '(:speech "Top pane, bash")
           "\e[1;1H\e[7mSet window's title to: PRIVATE\e[m" '(:wait 110) '(:speech)))))

(ert-deftest emacsvox-eat-tmux-nested-screen-empty ()
  "A numbered Screen caption confirms the neighbouring empty region under tmux."
  (let ((blank (emacsvox-eat-test--status-row "  --"))
        (shell (emacsvox-eat-test--status-row "  0 work")))
    (emacsvox-eat-test--replay
     40 9
     (list (concat "\e[?1049h\e[9;1H[lab] 0:outer*\e[8;1H" shell "\e[Hwork$ ")
           '(:wait 110) '(:speech)
           '(:key ?\C-a) '(:key ?S) (concat "\e[4;1H" shell "\e[8;1H" blank "\e[1;7H")
           '(:wait 110) '(:speech "Split, top region")
           '(:key ?\C-a) '(:key ?\t) "\e[5;1H" '(:wait 110) '(:speech "Bottom region, empty")
           '(:key ?\C-a) '(:key ?c) '(:wait 130) '(:speech)
           (concat "\e[8;1H" (emacsvox-eat-test--status-row "  1 logs") "\e[5;1Hwork$ ")
           '(:wait 110) '(:speech "Screen. Window 1, logs, bottom region")
           '(:key ?\C-b) '(:key ?n) "\e[2J\e[9;1H[lab] 1:local*\e[Hwork$ "
           '(:wait 110) '(:speech "tmux. Window 1, local")
           '(:key ?\C-b) '(:key ?p) (concat "\e[9;1H[lab] 0:outer*\e[8;1H" shell "\e[1;7H")
           '(:wait 110) '(:speech "tmux. Window 0, outer")))))

(ert-deftest emacsvox-eat-tmux-nested-screen-blank-review ()
  "Keep the verified outer window and describe only the inner empty region."
  (let ((shell (emacsvox-eat-test--status-row "  0 work")))
    (emacsvox-eat-test--replay
     40 7
     (list (concat "\e[?1049h\e[7;1H[lab] 0:outer*\e[6;1H" shell "\e[Hwork$ ")
           '(:wait 110) '(:speech)
           '(:key ?\C-a) '(:key ?-) (concat "\e[2J\e[7;1H[lab] 0:outer*\e[6;1H"
                                            (emacsvox-eat-test--status-row "  --") "\e[H")
           '(:wait 110) '(:speech "Screen. Empty region")
           (lambda ()
             (let ((text (emacsvox-terminal--layout-description emacsvox-terminal--outer-screen t)))
               (should (string-match-p "tmux window 0, outer" text))
               (should (string-match-p "Inside, GNU Screen" text))
               (should (string-match-p "empty" (downcase text)))))
           '(:key ?\C-a) '(:key ?c)
           (concat "\e[6;1H" (emacsvox-eat-test--status-row "  1 logs") "\e[Hwork$ ")
           '(:wait 110) '(:speech "Screen. Window 1, logs")))))

(ert-deftest emacsvox-eat-gnu-screen-nested-tmux-opposite-bars ()
  "Distinguish the two nesting orders when the final display is identical."
  (let* ((tmux "\e[H[lab] 0:logs*\e[K")
         (caption (format "\e[7;1H\e[7m%-41s\e[m" "  0 outer"))
         (both (concat tmux caption "\e[2;1Hwork$ ")))
    (dolist (inside '(screen tmux))
      (let ((screen (eq inside 'screen)))
        (emacsvox-eat-test--replay
         41 7
         (list (concat "\e[?1049h" (if screen tmux caption) "\e[2;1Hwork$ ")
               '(:wait 110) '(:speech)
               both '(:wait 110) '(:speech)
               (lambda ()
                 (should (equal (mapcar #'caar (emacsvox-terminal--window-locations
                                                  emacsvox-terminal--screen-snapshot emacsvox-terminal--outer-screen))
                                (if screen '(tmux screen) '(screen tmux)))))
               '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)" 1)
               '(:wait 110) (list :speech (concat (unless screen "tmux. ")
                                                   "Kill pane 0? Lowercase y for yes, n for no."))
               '(:key ?n) both '(:wait 110) '(:speech "Cancelled")
               '(:key ?\C-a) '(:key ?k) "\e[6;1H\e[7mReally kill this window [y/n]\e[m"
               '(:wait 110) (list :speech (concat (when screen "Screen. ")
                                                   "Kill this window? y for yes, n for no."))
               '(:key ?n) (concat "\e[6;1H\e[K" both) '(:wait 110) '(:speech "Cancelled")))))))

(ert-deftest emacsvox-eat-tmux-nested-forward-prefix ()
  "Route a repeated prefix once, and forget it when the outer window changes."
  (let* ((inner "\e[6;1H[remote] 0:work*\e[K\e[1;7H")
         (outer "\e[7;1H[lab] 0:ssh*\e[K")
         (both (concat outer inner)))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h\e[Hwork$ " both) '(:wait 110) '(:speech)
           '(:key ?\C-b) '(:key ?\C-b) '(:wait 110) '(:speech)
           '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")
           '(:wait 110) '(:speech "tmux. Kill pane 0? Lowercase y for yes, n for no.")
           '(:key ?n) inner '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 1? (y/n)" 7)
           '(:wait 110) '(:speech "Kill pane 1? Lowercase y for yes, n for no.")
           '(:key ?n) both '(:wait 110) '(:speech "Cancelled")
           '(:key ?\C-b) '(:key ?\C-b)
           "\e[7;1H[lab] 1:other*\e[K\e[1;7H" '(:wait 110) '(:speech "tmux. Window 1, other")
           '(:key ?x) '(:wait 110) '(:speech)
           '(:sent "\C-b\C-bxn\C-bxn\C-b\C-bx")))))

(ert-deftest emacsvox-eat-tmux-nested-screen-redraw ()
  "A redraw preserves the inner field. An outer question can cover it temporarily."
  (let* ((outer "\e[7;1H[lab] 0:ssh*\e[K")
         (caption (format "\e[6;1H\e[7m%-41s\e[m" "  0 work"))
         (field "\e[5;1H\e[7mSet window's title to: work")
         (redraw (concat outer caption field)))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h" outer caption "\e[Hwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?A) field '(:wait 110) '(:speech "Screen. Window title, work")
           '(:key ?\C-b) '(:key ?r) (concat "\e[m" redraw)
           '(:wait 110) '(:speech "Refresh requested")
           '(:key ?s) "s" '(:wait 110) '(:speech ?s)
           '(:key ?\C-b) '(:key ?x) (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)" 7)
           '(:wait 110) '(:speech "Kill pane 0? Lowercase y for yes, n for no.")
           (lambda ()
             (should-not (string-match-p "works" (prin1-to-string emacsvox-terminal--screen-snapshot))))
           '(:key ?n) (concat redraw "s") '(:wait 110) '(:speech "Cancelled")
           '(:key ?x) "x" '(:wait 110) '(:speech ?x)
           '(:key ?\C-g) (concat "\e[m\e[5;1H\e[K" caption "\e[Hwork$ ")
           '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-gnu-screen-nested-tmux-redraw ()
  "Read the response to each question at its own level after Screen redraws."
  (let* ((caption (format "\e[7;1H\e[7m%-41s\e[m" "  0 outer"))
         (bar "\e[6;1H[lab] 0:logs*\e[K\e[1;7H")
         (question (emacsvox-eat-test--tmux-question "kill-pane 0? (y/n)")))
    (emacsvox-eat-test--replay
     41 7
     (list (concat "\e[?1049h" caption "\e[Hwork$ " bar) '(:wait 100) '(:speech)
           '(:key ?\C-b) '(:key ?x) question '(:wait 110)
           '(:speech "tmux. Kill pane 0? Lowercase y for yes, n for no.")
           '(:key ?\C-a) '(:key ?l) (concat caption question)
           '(:wait 110) '(:speech "Redisplay requested")
           '(:key ?\C-a) '(:key ?k) "\e[6;1H\e[7mReally kill this window [y/n]\e[m"
           '(:wait 110) '(:speech "Kill this window? y for yes, n for no.")
           '(:key ?n) question '(:wait 110) '(:speech "Cancelled") '(:icons ask-short-question ask-question n-answer)
           '(:key ?n) bar '(:wait 110) '(:speech "Cancelled") '(:icons n-answer)))))

(ert-deftest emacsvox-eat-panes-quick-next-key ()
  "A key can arrive after the opening redraw but before speech is due.
Keep the new page and never announce the superseded opening page."
  (dolist (key '(?\s ?\r))
    (emacsvox-eat-test--replay
     41 6
     (list (lambda () (setq emacsvox-terminal--alternate-screen-output t))
           (concat "\e[?1049h" (emacsvox-eat-test--pane 'tmux-v '("host$ less file") "A"))
           '(:wait 100) '(:speech) '(:key ?\r)
           (emacsvox-eat-test--pane 'tmux-v '("one" "two" "three" "four" "file") "B")
           '(:wait 15) '(:speech) (list :key key)
           (emacsvox-eat-test--pane
            'tmux-v (if (eq key ?\s) '("five" "six" "seven" "eight" ":")
                      '("two" "three" "four" "five" ":")) "C")
           '(:wait 100) (if (eq key ?\s) '(:speech "five\nsix\nseven\neight") '(:speech "five"))
           (list :sent (string ?\r key))))))

(ert-deftest emacsvox-eat-panes-echo-in-bottom-region ()
  "A new typed character is in the active pane, below the physical divider."
  (let ((emacsvox-character-echo t))
    (dolist (layout '(tmux-h screen-h))
      (emacsvox-eat-test--replay
       41 12
       (list (lambda () (setq emacsvox-terminal--alternate-screen-editing t))
             (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ ") "A" t))
             '(:wait 100) '(:speech) '(:key ?x)
             (emacsvox-eat-test--pane layout '("host$ x") "B" t)
             '(:wait 100) '(:speech ?x) '(:sent "x"))))))

(ert-deftest emacsvox-eat-panes-stacked-status-lines ()
  "A second status line can belong to a nested terminal or to Screen."
  (dolist (pair '(("   1 bash" "[outer] 0:ssh*")
                  ("[inner] 3:bash*" "   0 shell")
                  ("   0 shell" "[server]")
                  ("[inner] host 12:03 04-Jan-26" "   0 shell")
                  ("[inner] 3:bash*" "[outer] 0:ssh*")))
    (ert-info ((format "%S" pair))
      (emacsvox-eat-test--replay
       40 7
       (list (lambda () (setq emacsvox-terminal--alternate-screen-output t))
             (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row (car pair))
                     "\e[7;1H" (emacsvox-eat-test--status-row (cadr pair)) "\e[Hhost$ less file")
             '(:wait 100) '(:speech) '(:key ?\r)
             "\e[Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfile" '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
             '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:\e[K"
             '(:wait 100) '(:speech "five\nsix\nseven\neight") '(:sent "\r "))))))

(ert-deftest emacsvox-eat-panes-above-caption ()
  "Match a lower pane while the trailing empty rows are still implicit."
  (dolist (gnu '(nil t))
    (emacsvox-eat-test--replay
     40 9
     (list (lambda () (setq emacsvox-terminal--alternate-screen-output t))
           (concat "\e[?1049h" (emacsvox-eat-test--status-row (if gnu "0 bash" "[demo] 0:ssh*"))
                   "\e[2;1HINACTIVE\e[4;1H"
                   (if gnu (emacsvox-eat-test--status-row "1 bash") (make-string 40 ?─))
                   "\e[5;1Hhost$ less file")
           '(:wait 100) '(:speech) '(:key ?\r)
           "\e[5;1Hone\e[K\r\ntwo\r\nthree\r\nfour\r\nfile"
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
           '(:key ?\r) "\e[5;1Htwo\e[K\r\nthree\r\nfour\e[K\r\nfive\r\n:\e[K"
           '(:wait 100) '(:speech "five") '(:sent "\r\r")))))

(ert-deftest emacsvox-eat-panes-nested-switch ()
  "A remote Screen window and its outer tmux window have independent lifetimes."
  (dolist (which '(inner outer))
    (cl-labels ((view (inside outside text cursor)
                  (concat "\e[H" text "\e[6;1H"
                          (emacsvox-eat-test--status-row (format "%d shell" inside))
                          (format "\e[7;1H[outer] %d:ssh*" outside) cursor)))
      (let ((page "one\e[K\r\ntwo\r\nthree\r\nfour\r\n:")
            (query "\e[5;1H/q"))
        (emacsvox-eat-test--replay
         40 7
         (list (lambda () (setq emacsvox-terminal--alternate-screen-output t))
               (concat "\e[?1049h" (view 0 0 "host$ less file" "\e[1;16H"))
               '(:wait 100) '(:speech) '(:key ?\r)
               (view 0 0 page "\e[5;2H") '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
               '(:key ?/) '(:key ?q) query '(:wait 100) '(:speech) '(:key ?\r)
               (view (if (eq which 'inner) 1 0) (if (eq which 'outer) 1 0) page query)
               (view 0 0 page "\e[5;2H") "\e[K" '(:wait 100) '(:speech)
               '(:key ?\s) "\e[Hlate\e[K\r\nwrong\r\npane\e[K\r\ntext\r\n:"
               '(:wait 100) '(:speech) '(:sent "\r/q\r ")))))))

(ert-deftest emacsvox-eat-panes-direct-rule ()
  "A document rule in direct less is text even when it fills the screen."
  (let ((rule (make-string 40 ?─)))
    (emacsvox-eat-test--replay
     40 5
     (append (emacsvox-eat-test--shell-start "less file" nil)
             (list '(:key ?\r) (concat "\r\n\e[?1049hone\r\n" rule "\r\nthree\r\nfour\r\nfile")
                   '(:wait 100) '(:speech "one\nseparator\nthree\nfour")
                   '(:key ?\s) "\e[Hfive\e[K\r\nsix\e[K\r\nseven\e[K\r\neight\e[K\r\n:\e[K"
                   '(:wait 100) '(:speech "five\nsix\nseven\neight") '(:sent "\r "))))))

(ert-deftest emacsvox-eat-panes-multiplexer-owns-input ()
  "Multiplexer prompts and choosers must not operate an underlying pager."
  (dolist (overlay
           (list (concat "\e[6;1H\e[7m:" (make-string 39 ?\s) "\e[m\e[6;2H")
                 "\e[H(0) - demo: 1 windows (attached)\e[6;1H[0] 0:[tmux]*\e[2;1H"
                 "\e[5;1H\e[7m:\e[m"
                 (concat "\e[H Num Name Flags\e[3;1H" (emacsvox-eat-test--status-row "  0 bash")
                         "\e[6;1H\e[2K-\e[3;1H")))
    (let ((status (if (string-match-p "5;1H\\|Flags" overlay) "0 bash" "[0] 0:bash*")))
      (emacsvox-eat-test--replay
       40 6
       (append
        (emacsvox-eat-test--pager-start status)
        (list '(:key ?\s) overlay '(:wait 100) '(:speech)
              (lambda ()
                (should-not (plist-get emacsvox-terminal--screen-snapshot :activity))
                (should-not (emacsvox-terminal--tracked-action)))
              '(:key ?\s)
              (concat "\e[Hnew\e[K\r\nselection\e[K\r\nmust\e[K\r\nwait\e[K\r\n:\e[K"
                      "\e[6;1H" (emacsvox-eat-test--status-row status) "\e[5;2H")
              '(:wait 100) '(:speech) '(:sent "\r  ")))))))

(ert-deftest emacsvox-eat-panes-hidden-cursor-on-divider ()
  "A hidden cursor needs a numbered window and the last row of the pane."
  (dolist (position '("\e[4;21H" "\e[6;1H\e[2K[0] 12:34 20-Dec-26\e[5;21H"))
    (emacsvox-eat-test--replay
     41 6
     (list (concat "\e[?1049h\e[?25l"
                   (emacsvox-eat-test--pane 'tmux-v '("first" "second" "" "other" "last") "private")
                   position)
           '(:wait 120) '(:speech)
           #'emacsvox-eat-speak-active-area
           '(:speech "Active area uncertain. Use row or frozen screen review")))))

(ert-deftest emacsvox-eat-panes-ambiguous-inner-display ()
  "A broken inner border never widens reviewable text into automatic speech."
  (emacsvox-eat-test--replay
   40 7
   (list (lambda () (setq emacsvox-terminal--alternate-screen-output t
                          emacsvox-terminal--alternate-screen-editing t))
         (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 bash             1 bash")
                 "\e[7;1H[outer] 0:ssh*\e[Hhost$ pwd\e[1;19H\e[7m \e[mprivate\e[1;10H")
         '(:wait 100) '(:speech) '(:key ?\r)
         "\e[2;1Hpublic            hidden\r\nhost$ " '(:wait 100) '(:speech)
         (lambda ()
           (should-not (string-match-p "hidden" (plist-get emacsvox-terminal--screen-snapshot :text)))
           (should (string-match-p "hidden" (emacsvox-eat-test--review-text))))
         #'emacsvox-eat-describe-layout '(:speech "Layout uncertain.")
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-panes-cancel-turn-on-switch ()
  "A pending Space cannot move to a different pane with an identical prompt."
  (dolist (layout '(tmux-h tmux-v screen-h screen-v))
    (emacsvox-eat-test--replay
     41 (if (memq layout '(tmux-h screen-h)) 12 6)
     (list (lambda () (setq emacsvox-terminal--alternate-screen-output t))
           (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ less file") "A"))
           '(:wait 100) '(:speech) '(:key ?\r)
           (emacsvox-eat-test--pane layout '("one" "two" "three" "four" ":") "B")
           '(:wait 100) '(:speech "one\ntwo\nthree\nfour")
           '(:key ?\s) (emacsvox-eat-test--pane layout '("new" "pane" "private" "row" ":") "A" t)
           '(:wait 100)
           (pcase layout ('tmux-h '(:speech "Bottom pane, bash")) ('tmux-v '(:speech "Right pane, bash"))
                  ('screen-h '(:speech "Window 1, shell, bottom region"))
                  ('screen-v '(:speech "Window 1, shell, right region")))
           '(:key ?\s)
           (emacsvox-eat-test--pane layout '("five" "six" "seven" "eight" ":") "B")
           '(:wait 100)
           (pcase layout ('tmux-h '(:speech "Top pane, bash")) ('tmux-v '(:speech "Left pane, bash"))
                  ('screen-h '(:speech "Window 0, shell, top region"))
                  ('screen-v '(:speech "Window 0, shell, left region")))
           '(:sent "\r  ")))))

(provide 'emacsvox-terminal-layout-tests)
;;; emacsvox-terminal-layout-tests.el ends here
