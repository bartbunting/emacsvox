;;; emacsvox-terminal-vim-tests.el --- Editor profiles and Vim commands  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-vim-reset-separates-command-and-session-history ()
  "An interrupted key keeps display evidence. Leaving Vim removes it."
  (require 'emacsvox-terminal-vim)
  (with-temp-buffer
    (let ((tabs '(:rows ("one | two_____X")))
          (visual '(:mode "Visual" :text "-- VISUAL --")))
      (emacsvox-terminal--vim-observe-keywords "setlocal iskeyword+=-" nil '(:text "") nil nil)
      (emacsvox-terminal--vim-update-selection '(?v) nil nil visual '(:row 1 :column 1))
      (should (equal (emacsvox-terminal--vim-tab-name tabs "one" nil nil) "one"))
      (emacsvox-terminal--vim-clear-input)
      (should (equal (emacsvox-terminal--vim-word "left-right" 2 nil) "left-right"))
      (should (equal (emacsvox-terminal--vim-selection "Visual" '(screen 1 3) nil visual)
                     "3 columns selected"))
      (should (equal (emacsvox-terminal--vim-tab-name tabs nil '(?g ?t) t) "two"))
      (emacsvox-terminal--vim-clear-state)
      (should (equal (emacsvox-terminal--vim-word "left-right" 2 nil) "left"))
      (should-not (emacsvox-terminal--vim-selection "Visual" '(screen 1 3) nil visual))
      (should-not (emacsvox-terminal--vim-tab-name tabs nil '(?g ?t) t)))))

(ert-deftest emacsvox-eat-editor-fixture-speaks-cursor-and-retains-status ()
  "A Vim-shaped cursor move speaks its row and retains a status rewrite."
  (with-temp-buffer
    (setq major-mode 'eat-mode)
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          submissions)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-terminal--following-live-p)
                     (lambda () t))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (push (list (substring-no-properties content)
                                   arguments)
                             submissions))))
            (eat-term-resize eat-terminal 30 4)
            (emacsvox-eat-test--deliver-screen eat-terminal "shell$ ")
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             (concat
              "\e[?1049h\e[2J\e[Halpha\e[2;1Hbeta\e[3;1Hgamma"
              "\e[4;1H\e[7mNORMAL\e[0m\e[1;1H"))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[2;1H" 'down)
            (should
             (equal (mapcar #'car submissions)
                    '("Terminal row: beta")))
            (setq submissions nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal
             "\e[4;1H\e[7m-- INSERT --\e[K\e[0m\e[2;1H")
            (should-not submissions)
            (should (equal emacsvox-terminal--last-status-text "-- INSERT --"))
            (emacsvox-eat-speak-retained-status)
            (should (= (length submissions) 1))
            (should
             (equal (caar submissions)
                    "Retained terminal status: -- INSERT --")))
        (emacsvox-terminal--cancel-quiescence)
        (when (eat-term-live-p eat-terminal)
          (eat-term-delete eat-terminal))))))

(ert-deftest emacsvox-eat-vim-profile-reads-motion-and-echoes-visible-insert ()
  "The same key reads a destination or echoes an insertion with a live ruler."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p) #'always)
                    ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char) (push char speech))))
            (eat-term-resize eat-terminal 30 4)
            (cl-flet ((send (bytes &optional key)
                        (setq speech nil)
                        (emacsvox-eat-test--deliver-screen eat-terminal bytes key)
                        (reverse speech)))
              (send "shell$ ")
              (send "\e[?1049h\e[2J\e[Halpha\e[2;1Hbeta\e[3;1H}\e[4;1H1,1\e[H")
              (emacsvox-terminal--set-application-profile 'vim)
              (should-not (send "\e[4;1H2,1\e[1;1H" ?j))
              (should (equal (send "\e[2;1H") '("beta")))
              (should (equal (send "\e[4;1H3,1\e[3;1H" 'down) '("}")))
              (should (eq t (plist-get emacsvox-terminal--last-screen-diff :user-input)))
              (should-not (plist-get (plist-get emacsvox-terminal--last-screen-diff :navigation)
                                     :screen))
              (should (equal (send "\e[4;1H2,1\e[2;1H" ?k) '("beta")))
              (should (equal (send "\e[4;1H-- INSERT --\e[2;1H" ?i) '("Insert mode")))
              ;; Remote status and the eventual insert can arrive separately.
              (should-not (send "\e[4;16H2,2\e[2;1H" ?j))
              (should (equal (send "\e[2;1Hjbeta\e[2;2H") '(?j)))
              (emacsvox--advice-eat-self-input-before 1 ?x)
              (should (equal (send "\e[2;2Hxjbeta\e[2;4H" ?j) '("xj")))
              (should (equal (send "\e[2;4HJbeta\e[2;5H" ?J) '(?J)))
              ;; A repaint replacing both source and destination is ambiguous.
              (should-not (send "\e[2;1Hother\e[3;1Hchanged\e[3;2H" ?j))
              (should (equal (send "\e[?1049l") '("Terminal application screen exited")))
              (should (eq emacsvox-eat-application-profile 'terminal))))
        (emacsvox-terminal--cancel-quiescence)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-vim-profile-works-on-an-ordinary-ssh-screen ()
  "A Vim drawing on the main screen only gets row speech in the selected profile."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal)) speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--selected-buffer-p) #'always)
                    ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                    ((symbol-function 'emacsvox-speak-this-char) #'ignore)
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech))))
            (eat-term-resize eat-terminal 30 4)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "alpha\e[2;1Hbeta\e[4;1H1,1\e[H")
            (setq speech nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[4;1H2,1\e[2;1H" ?j)
            (should-not (member "beta" speech))
            (emacsvox-terminal--set-application-profile 'vim)
            (setq speech nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[4;1H1,1\e[1;1H" ?k)
            (should (equal speech '("alpha")))
            (emacsvox--advice-eat-reset-before)
            (should (eq emacsvox-eat-application-profile 'terminal)))
        (emacsvox-terminal--cancel-quiescence)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-vim-profile-scroll-and-background-exit ()
  "Read a scrolling destination and restore ordinary speech on an unseen exit."
  (with-temp-buffer
    (let ((eat-terminal (emacsvox-eat-test--make-terminal))
          (foreground t) speech)
      (unwind-protect
          (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) (lambda () foreground))
                    ((symbol-function 'emacsvox-terminal--selected-buffer-p) (lambda () foreground))
                    ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text speech)))
                    ((symbol-function 'emacsvox-speak-this-char)
                     (lambda (char) (push char speech))))
            (eat-term-resize eat-terminal 20 4)
            (emacsvox-eat-test--deliver-screen eat-terminal "prompt")
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[?1049h\e[Hone\e[2;1Htwo\e[3;1Hthree\e[3;1H")
            (emacsvox-terminal--set-application-profile 'vim)
            (setq speech nil)
            (emacsvox-eat-test--deliver-screen
             eat-terminal "\e[Htwo\e[2;1Hthree\e[3;1Hfour\e[K\e[3;1H" ?j)
            (should (equal speech '("four")))
            (setq foreground nil speech nil)
            (emacsvox-eat-test--deliver-screen eat-terminal "\e[?1049l")
            (should (eq emacsvox-eat-application-profile 'terminal))
            (should-not speech))
        (emacsvox-terminal--cancel-quiescence)
        (eat-term-delete eat-terminal)))))

(ert-deftest emacsvox-eat-automatic-vim-launch-and-quit ()
  "A settled ruler enables the first movement and does not repeat on redraw."
  (emacsvox-eat-test--replay
   40 5
   (list "host$ vim notes" '(:wait 100) '(:speech "host$ vim notes")
         '(:key ?\r) "\e[?1049h\e[2J\e[Halpha\r\nbeta\r\n~\r\n~"
         '(:wait 15) "\e[5;1H\"notes\" 2L, 11B\e[5;23H1,1           All\e[H"
         '(:wait 110) '(:speech "Vim")
         '(:key ?j) "\e[5;23H2,1\e[2;1H" '(:wait 110) '(:speech "beta")
         "\e[5;1H\e[2K:quit" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'vim)))
         '(:key ?\r) "\e[?1049l\r\nhost$ " '(:wait 100)
         (lambda ()
           (should (eq emacsvox-eat-application-profile 'terminal))
           (should (eq emacsvox-terminal--profile-choice 'automatic)))
         '(:sent "\rj\r"))))

(ert-deftest emacsvox-eat-automatic-vim-panes ()
  "Use only the active pane and hand shell history back on the first key."
  (dolist (layout '(tmux-h screen-h))
    (let ((initial (concat "\e[?1049h"
                           (emacsvox-eat-test--pane layout '("host$ ") "file")
                           "\e[7;1Halpha\e[K\e[8;1Hbeta\e[K\e[9;1H~\e[K"
                           "\e[11;1H\e[2K\e[11;24H1,1           All\e[1;7H"))
          (tmux (eq layout 'tmux-h)))
      (emacsvox-eat-test--replay
       41 12
       (list initial '(:wait 100) '(:speech)
             (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
             "\e[7;1H" '(:wait 100)
             (list :speech (if tmux "Bottom pane, bash, Vim" "Window 1, shell, bottom region, Vim"))
             '(:key ?j) "\e[11;24H2,1\e[8;1H" '(:wait 100) '(:speech "beta")
             "\e[1;7H" '(:wait 100)
             (list :speech (if tmux "Top pane, bash, Shell" "Window 0, shell, top region"))
             '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")
             "\e[8;1H" '(:wait 100)
             (list :speech (if tmux "Bottom pane, bash, Vim" "Window 1, shell, bottom region, Vim"))
             '(:key ?k) "\e[11;24H1,1\e[7;1H" '(:wait 100) '(:speech "alpha"))))))

(ert-deftest emacsvox-eat-automatic-vim-weak-evidence ()
  "Neither a title, an isolated mode label nor example text proves an editor."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[5;1H[work] 0:vim*\e[Hhost$ vim" '(:wait 100)
         "\e[4;1H-- INSERT --\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[4;1Hexamples 1,1 All\e[K\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[3;1H\e[7mEntry 1,1 All\e[0m\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[4;1H\e[K\e[4;23H1,1           All" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
         "\e[?25l\e[H" '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal))))))

(ert-deftest emacsvox-eat-automatic-vim-manual-override ()
  "Respect a manual choice on redraw and forget it when leaving the window."
  (let ((editor "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[work] 0:edit*\e[H"))
    (emacsvox-eat-test--replay
     40 5
     (list (concat "\e[?1049h" editor) '(:wait 100)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'vim))
             (emacsvox-terminal--set-application-profile 'terminal))
           editor '(:wait 100)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'terminal))
             (emacsvox-terminal--set-application-profile 'automatic)
             (should (eq emacsvox-eat-application-profile 'vim))
             (emacsvox-terminal--set-application-profile 'terminal))
           "\e[2J\e[Hhost$ \e[5;1H[work] 1:work*\e[1;7H" '(:wait 100)
           (lambda () (should (eq emacsvox-terminal--profile-choice 'automatic)))
           editor '(:wait 100)
           (lambda () (should (eq emacsvox-eat-application-profile 'vim)))))))

(ert-deftest emacsvox-eat-automatic-vim-numbered-windows ()
  "Switching after input must not lose the first movement or repeat the title."
  (dolist (tool '(tmux screen))
    (let* ((tmux (eq tool 'tmux))
           (editor (concat "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H"
                           (emacsvox-eat-test--status-row (if tmux "[s] 0:notes*" "   0 notes")) "\e[H"))
           (shell (concat "\e[2J\e[Hhost$ \e[5;1H"
                          (emacsvox-eat-test--status-row (if tmux "[s] 1:shell*" "   1 shell")) "\e[1;7H"))
           (prefix (list :key (if tmux ?\C-b ?\C-a))))
      (emacsvox-eat-test--replay
       40 5
       (list (concat "\e[?1049h" shell) '(:wait 100) '(:speech)
             '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")
             '(:key down) "\e[1;7H\e[K" '(:wait 100) '(:speech "Empty terminal input")
             prefix '(:key ?p) editor '(:wait 100) '(:speech "Window 0, notes, Vim")
             '(:key ?j) "\e[4;23H2,1\e[2;1H" '(:wait 100) '(:speech "beta")
             prefix '(:key ?n) shell '(:wait 100) '(:speech "Window 1, shell")
             (lambda () (should (eq emacsvox-eat-application-profile 'terminal))))))))

(ert-deftest emacsvox-eat-interpreter-from-editor ()
  "Announce the recognised field after Vim.  Keep database names out of review."
  (dolist (tmux '(t nil))
    (pcase-dolist (`(,command ,prompt ,label) '(("python3" ">>> " "Python") ("psql" "lab=> " "psql")))
      (let* ((editor (concat "\e[?1049h\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H"
                             (emacsvox-eat-test--status-row (if tmux "[s] 0:notes*" "0 notes")) "\e[H"))
             (session (concat "\e[2J\e[Hhost$ " command "\r\n" prompt "\e[5;1H"
                              (emacsvox-eat-test--status-row (if tmux "[s] 1:work*" "1 work"))
                              (format "\e[2;%dH" (1+ (string-width prompt))))))
        (emacsvox-eat-test--replay
         40 5
         (list editor '(:wait 100) '(:speech)
               (list :key (if tmux ?\C-b ?\C-a)) '(:key ?n) session '(:wait 120)
               (list :speech (concat "Window 1, work, " label))
               (lambda ()
                 (let ((why (emacsvox-terminal--explain-view)))
                   (should (string-match-p (concat "\\. " label "\\.") why))
                   (should-not (string-match-p "lab" why))))
               '(:key up) "old" '(:wait 110) '(:speech "old")
               '(:key 13) (concat "\r\none\r\n" prompt) '(:wait 150)
               (list :speech "one" (if (equal label "Python") label "psql, lab"))))))))

(ert-deftest emacsvox-eat-automatic-vim-override-expires-on-shell-return ()
  "Even a forced Terminal reader should follow the next launch after a quit."
  (let ((editor "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[lab] 0:work*\e[H"))
    (emacsvox-eat-test--replay
     40 5
     (list (concat "\e[?1049h" editor) '(:wait 100)
           (lambda () (emacsvox-terminal--set-application-profile 'terminal))
           "\e[4;1H\e[K:q" '(:key ?\r) "\e[4;1HE37: No write since last change\e[H" '(:wait 100)
           editor '(:wait 100)
           (lambda () (should (eq emacsvox-terminal--profile-choice 'terminal)))
           "\e[4;1H\e[K:q!" '(:key ?\r)
           "\e[2J\e[Hhost$ vim notes\r\nhost$ \e[5;1H[lab] 0:work*\e[2;7H" '(:wait 100)
           (lambda () (should (eq emacsvox-terminal--profile-choice 'automatic)))
           editor '(:wait 100)
           (lambda () (should (eq emacsvox-eat-application-profile 'vim)))))))

(ert-deftest emacsvox-eat-automatic-vim-caller-after-startup-output ()
  "Match the submitted command even when its own messages precede the prompt."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[5;1H[lab] 0:work*\e[Hhost$ vim -O one two" '(:wait 100)
         '(:key ?\r) "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[lab] 0:work*\e[H"
         '(:wait 100) '(:speech "Vim")
         '(:key ?:) '(:key ?q) '(:key ?a) '(:key ?!)
         "\e[4;1H\e[K:qa!" '(:wait 100)
         '(:key ?\r)
         "\e[2J\e[Hhost$ vim -O one two\r\n2 files to edit\r\nhost$ \e[5;1H[lab] 0:work*\e[3;7H"
         '(:wait 100) '(:speech "Command" "qa!" "Terminal profile")
         (lambda () (should (eq emacsvox-eat-application-profile 'terminal))))))

(ert-deftest emacsvox-eat-automatic-vim-startup-question ()
  "A paged swap warning can precede the editor's first ruler."
  (emacsvox-eat-test--replay
   80 5
   (list "\e[?1049h\e[5;1H[lab] 0:work*\e[Hhost$ vim notes" '(:wait 100)
         '(:key ?\r) "\e[2J\e[HE325: ATTENTION\r\nFound a swap file by the name PRIVATE"
         "\e[5;1H[lab] 0:work*\e[4;1H-- More --" '(:wait 100)
         '(:speech "Vim. Swap file already exists. Press Space for the next page.")
         '(:key ?\s)
         "\e[4;1H[O]pen Read-Only, (E)dit anyway, (R)ecover, (Q)uit, (A)bort: "
         '(:wait 100) '(:speech "Swap file already exists. O open read-only, E edit anyway, R recover, Q quit, A abort"))))

(ert-deftest emacsvox-eat-automatic-vim-close-pane ()
  "A cancelled question keeps the override.  A closed pane releases it."
  (let ((split (concat (emacsvox-eat-test--pane 'tmux-h '("alpha" "beta") "PRIVATE" t)
                       "\e[11;24H1,1           All\e[7;1H"))
        (question (emacsvox-eat-test--tmux-question "kill-pane 1? (y/n)" 12)))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100)
           (lambda () (emacsvox-terminal--set-application-profile 'vim))
           '(:key ?\C-b) '(:key ?x) question '(:wait 100)
           '(:key ?n) split '(:wait 100)
           (lambda () (should (eq emacsvox-terminal--profile-choice 'vim)))
           '(:key ?\C-b) '(:key ?x) question '(:wait 100)
           '(:key ?y) "\e[2J\e[12;1H[0] 0:bash*\e[Hhost$ " '(:wait 100)
           (lambda () (should (eq emacsvox-terminal--profile-choice 'automatic)))
           '(:key up) "echo hello" '(:wait 100)
           '(:speech "Kill pane 1? Lowercase y for yes, n for no." "Cancelled"
                     "Kill pane 1? Lowercase y for yes, n for no."
                     "Pane closed. One pane, bash, Shell" "echo hello")))))

(ert-deftest emacsvox-eat-automatic-vim-silent-switch ()
  "Reader selection follows the pane even without an orientation announcement."
  (dolist (mute '(output foreground pause))
    (emacsvox-eat-test--replay
     40 5
     (list "\e[?1049h\e[5;1H[work] 0:home*\e[Hhost$ " '(:wait 100) '(:speech)
           (lambda ()
             (pcase mute
               ('output (setq emacsvox-terminal--alternate-screen-output nil))
               ('foreground (setq emacsvox-eat-autospeak nil))
               ('pause (setq emacsvox-terminal--interpretation-paused t))))
           "\e[2J\e[Halpha\r\nbeta\e[4;23H1,1           All\e[5;1H[work] 1:file*\e[H"
           '(:wait 100) '(:speech)
           (lambda () (should (eq emacsvox-eat-application-profile 'vim)))
           "\e[2J\e[Hhost$ \e[5;1H[work] 0:home*\e[1;7H" '(:wait 100) '(:speech)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'terminal))
             (setq emacsvox-terminal--interpretation-paused nil emacsvox-eat-autospeak t))
           '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")))))

(ert-deftest emacsvox-eat-vim-first-key-after-mux-command ()
  "A refresh belongs to tmux even when the editor has not repainted."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[Hfirst\r\nsecond\e[4;23H1,1           All\e[5;1H[work] 0:one*\e[H"
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-terminal--set-application-profile 'vim))
         '(:key ?\C-b) '(:key ?r) '(:wait 120) '(:speech "Refresh requested")
         (lambda () (should-not emacsvox-terminal--vim-keys))
         '(:key ?j) "\e[4;23H2,1\e[2;1H" '(:wait 100) '(:speech "second")
         '(:sent "\C-brj"))))

(ert-deftest emacsvox-eat-automatic-vim-same-reader ()
  "Clear the manual selection but do not repeat Vim between editors."
  (emacsvox-eat-test--replay
   40 5
   (list "\e[?1049h\e[Hfirst\r\nsecond\e[4;23H1,1           All\e[5;1H[work] 0:one*\e[H"
         '(:wait 100) '(:speech)
         (lambda () (emacsvox-terminal--set-application-profile 'vim))
         "\e[2J\e[Hred\r\nblue\e[4;23H1,1           All\e[5;1H[work] 1:two*\e[H"
         '(:wait 100) '(:speech "Window 1, two")
         (lambda () (should (eq emacsvox-terminal--profile-choice 'automatic)))
         '(:key ?j) "\e[4;23H2,1\e[2;1H" '(:wait 100) '(:speech "blue"))))

(ert-deftest emacsvox-eat-automatic-vim-zoom-and-cycle ()
  "Keep manual Vim without a ruler through zoom, until cycling leaves the pane."
  (let* ((split (concat (emacsvox-eat-test--pane 'tmux-h '("alpha" "beta") "PRIVATE" t)
                        "\e[1;1H\e[Khost$ \e[7;1H"))
         (zoom "\e[2J\e[Halpha\r\nbeta\e[12;1H[0] 0:bash*Z\e[H"))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" split) '(:wait 100)
           (lambda () (emacsvox-terminal--set-application-profile 'vim))
           '(:key ?\C-b) '(:key ?z) zoom '(:wait 100) '(:speech "Zoomed, bottom pane, bash")
           '(:key ?j) "\e[2;1H" '(:wait 100) '(:speech "beta")
           '(:key ?\C-b) '(:key ?z) split '(:wait 100) '(:speech "Zoom off, bottom pane, bash")
           (lambda () (should (eq emacsvox-terminal--profile-choice 'vim)))
           '(:key ?j) "\e[8;1H" '(:wait 100) '(:speech "beta")
           '(:key ?\C-b) '(:key ?z) zoom '(:wait 100) '(:speech "Zoomed, bottom pane, bash")
           '(:key ?\C-b) '(:key ?o) (concat split "\e[1;7H") '(:wait 100)
           '(:speech "Zoom off, top pane, bash, Shell")
           (lambda () (should (eq emacsvox-terminal--profile-choice 'automatic)))
           '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")))))

(ert-deftest emacsvox-eat-vim-activation-reads-an-existing-question ()
  "Read the choices Vim is waiting for, even above the bottom terminal row."
  (emacsvox-eat-test--with-vim
    (emacsvox-terminal--set-application-profile 'terminal)
    (send (concat "\e[2J\e[HSwap file already exists!\r\n"
                  "[O]pen Read-Only, (E)dit anyway, (R)ecover, (Q)uit, (A)bort: "))
    (let ((question "Swap file already exists. O open read-only, E edit anyway, R recover, Q quit, A abort"))
      (should (equal (emacsvox-terminal--set-application-profile 'vim) question))
      (setq speech nil)
      (emacsvox-eat-speak-retained-status)
      (should (equal speech (list (concat "Retained terminal status: " question)))))
    (should (equal (send "\e[2J\e[Halpha\e[2;1Hbeta\e[4;1H1,1 All\e[H" ?o) '("alpha")))
    (should (equal (send "\e[4;1H2,1 All\e[2;1H" 'down) '("beta")))
    (emacsvox-terminal--set-application-profile 'terminal)
    (send "\e[2J\e[HPress ENTER or type command to continue")
    (should (equal (emacsvox-terminal--set-application-profile 'vim)
                   "Press ENTER or type command to continue"))
    (emacsvox-terminal--set-application-profile 'terminal)
    (send (concat "\e[2J\e[2;1H:ls\e[3;1H  1 %a   \"sample\"   line 1"
                  "\e[4;1HPress ENTER or type command to continue"))
    (let ((result (emacsvox-terminal--set-application-profile 'vim)))
      (should (string-prefix-p "Buffer 1, sample" result))
      (eat-term-resize eat-terminal 40 5)
      (should-not (send "\e[2J\e[5;1HPress ENTER or type command to continue"))
      (should (equal emacsvox-terminal--last-status-text result)))))

(ert-deftest emacsvox-eat-vim-prompt-words-in-file-text ()
  "Typing on a line that resembles a continuation prompt uses ordinary echo."
  (emacsvox-eat-test--with-vim
    (send "\e[HPress ENTER or type command to continue\e[K\e[H")
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;40H" ?A) '("Insert mode")))
    (send "\e[2;1HPress ENTER here\e[K\e[2;17H")
    (let ((emacsvox-character-echo t))
      (should (equal (send "x" ?x) '(?x))))))

(ert-deftest emacsvox-eat-vim-reads-swap-recovery-choices ()
  "Read the numbered files after Recover and keep the question available for review."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 40 20)
    (send "\e[2J\e[H[O]pen Read-Only, (E)dit anyway, (R)ecover, (Q)uit, (A)bort: ")
    (let* ((files (concat "Swap files found:\r\n   Using specified name:\r\n"
                          "1.    .meeting notes for November 20.swo\r\n"
                          "          owned by: test   dated: Fri Nov 20 11:32:01 2026\r\n"
                          "         file name: /tmp/meeting notes\r\n          modified: YES\r\n"
                          "        process ID: 123\r\n2.    /tmp/.meeting notes for November 20.swp\r\n"
                          "          owned by: test\r\n             dated: Fri Nov 20 11:40:01 2026\r\n"
                          "          modified: no\r\n         host name: testbox\r\n"
                          "        process ID: 124 (STILL RUNNING)\r\n"))
           (redraw (concat "\e[2J\e[H" files "\r\nEnter number of swap file to use (0 to quit): "))
           (reply (send redraw ?r)))
      (should (length= reply 1))
      (let ((question (car reply)))
        (should (string-search "0 to quit" question))
        (should (string-search "1, .meeting notes for November 20.swo, dated Fri Nov 20 11:32:01 2026, modified"
                               question))
        (should (string-search "2, /tmp/.meeting notes for November 20.swp, dated Fri Nov 20 11:40:01 2026, unmodified"
                               question))
        (should (string-search "still running" question))
        (should-not (send redraw))
        (emacsvox-terminal--set-application-profile 'terminal)
        (should (equal (emacsvox-terminal--set-application-profile 'vim) question))
        (let ((emacsvox-character-echo t))
          (should (equal (send "2" ?2) '(?2))))
        (let (cues)
          (cl-letf (((symbol-function 'emacsvox-speak-edit-operation)
                     (lambda (cue) (push cue cues))))
            (should (equal (send "\b \b" 'backspace) '(?2)))
            (should (equal cues '(deletion)))))
        (setq speech nil)
        (emacsvox-eat-speak-retained-status)
        (should (equal speech (list (concat "Retained terminal status: " question))))))))

(ert-deftest emacsvox-eat-vim-reads-paged-swap-choices ()
  "Read the available choices on each page, including a clipped last page."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 80 5)
    (let ((page (car (send (concat "\e[2J\e[HSwap files found:\r\n1.    .draft.swo\r\n"
                                   "          modified: YES\r\n2.    .draft.swp\r\n-- More --") ?r))))
      (should (string-search "1, .draft.swo" page))
      (should (string-search "2, .draft.swp" page))
      (should (string-search "Space" page)))
    (let ((question (car (send (concat "\e[2J\e[H        process ID: 123\r\n2.    .draft.swp\r\n"
                                       "          modified: no\r\n\r\n"
                                       "Enter number of swap file to use (0 to quit): ") ?\s))))
      (should (string-search "2, .draft.swp, unmodified" question))
      (should (string-search "0 to quit" question)))
    ;; An unrelated numbered list still has its ordinary pager prompt.
    (should (equal (send "\e[2J\e[H1.    first\r\n2.    second\e[5;1H-- More --")
                   '("-- More --")))))

(ert-deftest emacsvox-eat-vim-modes-search-and-command-results ()
  "Speak visible transitions, the match and a two-stage error with its prompt."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[4;1H-- VISUAL --    1,1 Top\e[H" ?v) '("Visual mode")))
    (should (equal (send "\e[4;17H1,2 Top\e[1;2H" ?l) '("2 columns selected")))
    (should (equal (send "\e[4;1H\e[K2,2 Top\e[2;2H" 'escape) '("Normal mode")))
    (should (equal (send "\e[4;1H/\e[K" ?/) '("Search forward")))
    (should (equal (send "a" ?a) '(?a)))
    (should (equal (send "\e[4;5H3,2 Top\e[3;2H" 'return) '("gamma")))
    (should (equal (send "\e[4;1HE486: Pattern not found: z\e[K\e[3;2H")
                   '("E486: Pattern not found: z")))
    (should-not (send "\e[4;31H3,2 Top\e[3;2H"))
    (should (equal (send "\e[3;1HE486: Pattern not found: z\e[K\e[4;1HPress ENTER to continue\e[K")
                   '("Press ENTER to continue")))
    (setq speech nil)
    (emacsvox-eat-speak-retained-status)
    (should (equal speech '("Retained terminal status: E486: Pattern not found: z. Press ENTER to continue")))
    (should (equal (send "\e[4;1H\"notes\" 3L, 12B written\e[K\e[H" 'return)
                   '("\"notes\" 3L, 12B written")))))

(ert-deftest emacsvox-eat-vim-substitution-confirmation ()
  "Read each highlighted match, including two on the same line, and the exit."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 80 4)
    (let ((question "replace with RED (y/n/a/q/l/^E/^Y)?"))
      (should (string-prefix-p
               "Line 1, column 1. alpha alpha. Replace with RED? y yes"
               (car (send (concat "\e[H\e[7malpha\e[0m alpha\e[4;1H" question "  1,1 All\e[4;36H") 'return))))
      (should (string-prefix-p
               "Line 1, column 7. alpha alpha."
               (car (send (concat "\e[Halpha \e[7malpha\e[0m\e[4;1H" question "  1,7 All\e[4;36H") ?n))))
      (should-not (send "\e[4;36H"))
      (should (equal (send "\e[Halpha alpha\e[4;1H\e[K1,7 All\e[1;7H" ?q)
                     '("Substitution stopped"))))))

(ert-deftest emacsvox-eat-vim-wrapped-search-reads-the-match ()
  "Include the destination with the wrap notice in each direction."
  (emacsvox-eat-test--with-vim
    (send "\e[3;1Halpha last\e[K\e[4;1H3,1 All\e[K\e[3;1H")
    (should (equal (send "\e[4;1Hsearch hit BOTTOM, continuing at TOP\e[K\e[H" ?n)
                   '("search hit BOTTOM, continuing at TOP. alpha one")))
    (should (equal (send "\e[4;1Hsearch hit TOP, continuing at BOTTOM\e[K\e[3;1H" ?N)
                   '("search hit TOP, continuing at BOTTOM. alpha last")))))

(ert-deftest emacsvox-eat-vim-search-with-incomplete-terminal-row ()
  "Report Vim's visible file line when a literal match is missing from EAT."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H\e[K\e[4;1H/alpha         1,1 Top\e[K\e[H")
    (should (equal (send "\e[4;16H2,1 Top\e[2;1H" ?n) '("Match on line 2")))
    (should (equal (send "\e[2;1Halpha again\e[2;1H") '("alpha again")))
    (should (equal (send "\e[4;16H1,1 Top\e[H" ?N) '("alpha one")))))

(ert-deftest emacsvox-eat-vim-recover-match-with-redraw ()
  "Announce Vim's redraw at the current cursor, including after a missing match."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H\e[K\e[4;1H/alpha         1,1 Top\e[K\e[H")
    (should (equal (send "\e[4;16H2,1 Top\e[2;1H" ?n) '("Match on line 2")))
    (should (equal (send "\e[2;1Halpha again\e[2;1H" 12) '("alpha again")))
    (should (equal (send "\e[2;1H" 12) '("alpha again")))
    (should-not (send "\e[2;1Hother\e[K\e[2;1H"))))

(ert-deftest emacsvox-eat-vim-command-above-gnu-screen-caption ()
  "Use the caption boundary even when a message replaces the ruler."
  (emacsvox-eat-test--with-vim
    (send (concat "\e[3;1H1,1 Top\e[K\e[4;1H\e[7m0 bash" (make-string 34 ?\s) "\e[0m\e[H"))
    (send "\e[3;1H:q\e[K")
    (should (equal (send "\e[2;1HE37: No write since last change\e[K\e[3;1HPress ENTER to continue"
                         'return)
                   '("E37: No write since last change. Press ENTER to continue")))
    (should (eq emacsvox-eat-application-profile 'vim))
    (send "\e[2;1Hbeta two\e[K\e[3;1H1,1 Top\e[K\e[H" 'return)
    (send "\e[3;1H:q!\e[K")
    (should (equal (send "\e[3;1Hhost$ \e[K" 'return) '("Terminal profile")))
    (should (eq emacsvox-eat-application-profile 'terminal))))

(ert-deftest emacsvox-eat-vim-wrapped-error-and-shell-launch ()
  "A full-width continuation prompt and a wrapped launch can occupy several rows."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 39 5)
    (send "\e[2J\e[Halpha\e[5;1H:q")
    (should (equal (send (concat "\e[2J\e[2;1HE37: No write since last change (add ! "
                                 "\e[3;1Hto override)\e[4;1HPress ENTER or type command to continue\e[4;39H")
                         'return)
                   '("E37: No write since last change (add ! to override). Press ENTER or type command to continue")))
    (should (eq emacsvox-eat-application-profile 'vim))
    (send "\e[2J\e[Halpha\e[5;1H1,1 Top\e[H" 'return)
    (send "\e[5;1H:q!\e[K")
    (should (equal (send (concat "\e[2J\e[Hhost$ vim " (make-string 29 ?x)
                                 "\e[2;1Htail.txt\e[3;1Hhost$ ")
                         'return)
                   '("Terminal profile")))))

(ert-deftest emacsvox-eat-vim-unrelated-launch-cannot-confirm-a-quit ()
  "An earlier invocation and an unrelated prompt on a file line are insufficient."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:q\e[K")
    (send "\e[2J\e[Hhost$ vim other\e[2;1Hother text\e[3;1Hhost$ " 'return)
    (should (eq emacsvox-eat-application-profile 'vim))))

(ert-deftest emacsvox-eat-vim-shell-command-returns-to-editing ()
  "Keep Vim across a submitted shell escape and still restore Terminal on quit."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:!echo ready\e[K")
    (should (equal (send "\e[?1049l\e[2J\e[Hready\r\nPress ENTER or type command to continue" 'return)
                   '("ready" "Press ENTER or type command to continue")))
    (should (eq emacsvox-eat-application-profile 'vim))
    (should (equal (send "\e[?1049h\e[2J\e[Halpha\e[2;1Hbeta\e[4;1H1,1 All\e[H" 'return)
                   '("alpha")))
    (should (equal (send "\e[4;1H2,1 All\e[2;1H" ?j) '("beta")))
    (send "\e[?1049l")
    (should (eq emacsvox-eat-application-profile 'terminal))))

(ert-deftest emacsvox-eat-vim-shell-command-inside-multiplexers ()
  "Exclude the command and earlier output when a shell escape shares a pane."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 40 8)
    (send "\e[2J\e[Halpha\e[7;1H:!echo result\e[8;1H[0] 0:vim*\e[7;14H")
    (should (equal (send (concat "\e[2J\e[Hhost$ vim file\r\n\r\nresult\r\n\r\nPress ENTER to continue"
                                 "\e[8;1H[0] 0:vim*\e[5;24H") 'return)
                   '("result" "Press ENTER to continue")))
    (should (equal (send "\e[2J\e[Halpha\e[7;1H1,1 All\e[8;1H[0] 0:vim*\e[H" 'return)
                   '("alpha")))
    (send "\e[7;1H:q\e[K")
    (should (equal (send (concat "\e[2J\e[Hhost$ vim file\r\n\r\nresult\r\n\r\nPress ENTER to continue"
                                 "\r\nhost$ \e[8;1H[0] 0:vim*\e[6;7H") 'return)
                   '("Terminal profile"))))
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:!echo result\e[K")
    (should (equal (send "\e[2J\e[Hfile text\r\n:!echo result\r\nresult\r\nPress ENTER to continue" 'return)
                   '("result" "Press ENTER to continue"))))
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:!true\e[K")
    (should (equal (send "\e[2J\e[Hfile text\r\nmore text\r\n\r\nPress ENTER to continue" 'return)
                   '("Press ENTER to continue")))))

(ert-deftest emacsvox-eat-vim-switch-waits-for-editor-evidence ()
  "Do not interpret keys as editor commands in another shell window."
  (emacsvox-eat-test--with-vim
    (send "\e[3;1H1,1 Top\e[K\e[4;1H[0] 0:vim*\e[H")
    (send "\e[3;1H-- VISUAL --    1,1 Top\e[H" ?v)
    (should emacsvox-terminal--vim-anchor)
    (key ?y)
    (should (equal (send "\e[2J\e[Hhost$ \e[4;1H[0] 1:bash*\e[1;7H") '("Window 1, bash, Shell")))
    (should-not emacsvox-terminal--vim-keys)
    (should-not emacsvox-terminal--vim-anchor)
    (should (eq emacsvox-eat-application-profile 'terminal))
    (should (eq emacsvox-terminal--profile-choice 'automatic))
    (should (equal (send "j" ?j) '(?j)))
    (should-not emacsvox-terminal--vim-keys)
    (should (equal (send "\e[2J\e[Halpha\e[2;1Hbeta\e[3;23H1,1           All\e[4;1H[0] 0:vim*\e[H")
                   '("Window 0, vim")))
    (should (equal (send "\e[3;23H2,1\e[2;1H" ?j) '("beta")))
    (should (equal (send "\e[2J\e[Halpha\e[2;1Hbeta\e[4;1H[0] 1:other*\e[H") '("Window 1, other")))
    (emacsvox-terminal--set-application-profile 'vim)
    (should (equal (send "\e[2;1H" ?j) '("beta")))))

(ert-deftest emacsvox-eat-vim-restore-shell-profile-after-quit ()
  "Keep Vim on a failed or partial quit and recognise the restored shell pane."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:q\e[K")
    (send "\e[4;1HE37: No write since last change\e[K\e[H" 'return)
    (should (eq emacsvox-eat-application-profile 'vim))
    (mapc #'key (list ?: ?q 'return))
    (send "\e[Hhost$ \e[K\e[4;1H:q    1,6 Top\e[K\e[1;7H")
    (should (eq emacsvox-eat-application-profile 'vim))
    (send "\e[4;1H:q!\e[K")
    (should (equal (send "\e[2J\e[Hhost$ vim file\e[2;1Hhost$ \e[4;1H[0] 0:vim*\e[2;7H" 'return)
                   '("Terminal profile")))
    (should (eq emacsvox-eat-application-profile 'terminal))))

(ert-deftest emacsvox-eat-vim-quit-after-a-motion-without-redraw ()
  "A silent repeat or boundary key must not swallow a subsequent Vim quit."
  (dolist (motion '(?n ?N ?0 ?h ?b left))
    (emacsvox-eat-test--with-vim
      (key motion)
      (mapc #'key (string-to-list ":q!"))
      (should (equal (send "\e[2J\e[Hhost$ vim file\e[2;1Hhost$ \e[4;1H[0] 0:vim*\e[2;7H"
                           'return)
                     '("Terminal profile")))
      (should (eq emacsvox-eat-application-profile 'terminal))))
  (emacsvox-eat-test--with-vim
    (mapc #'key (string-to-list "n:q"))
    (send "\e[4;1HE37: No write since last change\e[K\e[H" 'return)
    (should (eq emacsvox-eat-application-profile 'vim)))
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (mapc #'key (string-to-list "n:"))
    (should (equal (send "n:alpha one\e[1;3H") '("n:")))))

(ert-deftest emacsvox-eat-vim-keep-profile-on-unconfirmed-quit ()
  "An ordinary file line ending like a shell prompt cannot confirm a quit."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1Hhost$ \e[K\e[H")
    (send "\e[4;1H\e[K\e[2;7H" ?j)
    (should (eq emacsvox-eat-application-profile 'vim))
    (mapc #'key (string-to-list ":q"))
    (send "\e[2;7H" 'return)
    (should (eq emacsvox-eat-application-profile 'vim))
    ;; The next key cancels this pending quit before an unrelated prompt appears.
    (send "\e[2;1Hother\e[K\e[2;1H" ?j)
    (send "\e[4;1Hhost$ \e[K")
    (should (eq emacsvox-eat-application-profile 'vim))))

(ert-deftest emacsvox-eat-vim-edits-and-word-motions ()
  "Use verified text at the cursor for movements, deletes, paste and undo."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[1;7H" ?w) '("one")))
    (should (equal (send "\e[H" ?b) '("alpha")))
    (should (equal (send "\e[1;2H" 'right) '(?l)))
    (should (equal (send "\e[H" ?h) '(?a)))
    (should (equal (send "\e[Hlpha one\e[K\e[H" ?x) '(?a)))
    (should (equal (send "\e[Halpha one\e[H" ?u) '("alpha one")))
    (key ?d)
    (should (equal (send "\e[Hbeta two\e[K\e[2;1Hgamma\e[K\e[H" ?d) '("alpha one")))
    (should (equal (send "\e[2;1Halpha one\e[3;1Hgamma\e[2;1H" ?p) '("alpha one")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[2;1H" ?i) '("Insert mode")))
    (should (equal (send "xalpha one\e[2;2H" ?x) '(?x)))
    (should (equal (send "\e[2;1Halpha one\e[K\e[2;1H" 'backspace) '(?x)))
    (send "\e[4;1H\e[K\e[2;1H" 'escape)
    (send "\e[4;1H-- VISUAL --\e[K\e[2;1H" ?v)
    (send "\e[2;2H" ?l)
    (should (equal (send "\e[4;1H\e[K\e[2;1Hpha one\e[K\e[2;1H" ?d)
                   '("Normal mode" "al")))))

(ert-deftest emacsvox-eat-vim-word-motion-observes-iskeyword ()
  "Follow a local option change and an explicitly displayed filetype setting."
  (emacsvox-eat-test--with-vim
    (send "\e[Hhead two-part,one tail\e[K\e[H")
    (should (equal (send "\e[1;6H" ?w) '("two")))
    (send "\e[4;1H:setlocal isk+=-\e[K")
    (send "\e[4;1H1,1 All\e[K\e[H" 'return)
    (should (equal (send "\e[1;6H" ?w) '("two-part")))
    (send "\e[4;1H:setlocal iskeyword\e[K")
    (send "\e[4;1H\e[K\e[1;6H" 'return)
    (send "\e[4;1H  iskeyword=@,48-57,_,-,,,\e[K\e[1;6H")
    (should (equal (send "\e[1;17H" ?e) '("two-part,one")))
    (send "\e[4;1H:setlocal iskeyword-= -\e[K")
    (send "\e[4;1HE474: Invalid argument\e[K\e[1;17H" 'return)
    (should (equal (send "\e[1;6H" ?b) '("two-part,one")))
    (send "\e[4;1H:bnext\e[K")
    (send "\e[4;1H1,1 All\e[K\e[H" 'return)
    (should (equal (send "\e[1;6H" ?w) '("two")))))

(ert-deftest emacsvox-eat-vim-keyword-candidates-and-buffer-list ()
  "Read selected completions and visible buffer entries before the prompt."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 60 4)
    (send "\e[4;1H-- INSERT --\e[K\e[1;6H" ?a)
    (should (equal (send "\e[Halphabet one\e[4;1H-- Keyword completion (^N^P) match 1 of 2\e[1;9H" 14)
                   '("alphabet, 1 of 2")))
    (should (equal (send "\e[Halphabetic one\e[4;36H2\e[1;11H" 14) '("alphabetic, 2 of 2")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;11H" 25) '("Completion accepted")))
    (send "\e[4;1H\e[K\e[H" 'escape)
    (let ((listing "Buffer 1, sample, current, modified, line 1. Buffer 2, second. Press ENTER to continue"))
      (should (equal (send (concat "\e[H:ls\e[K\e[2;1H  1 %a + \"sample\"   line 1\e[K"
                                   "\e[3;1H  2      \"second\"   line 0\e[K"
                                   "\e[4;1HPress ENTER to continue\e[K") 'return)
                     (list listing)))
      (setq speech nil)
      (emacsvox-eat-speak-retained-status)
      (should (equal speech (list (concat "Retained terminal status: " listing)))))))

(ert-deftest emacsvox-eat-vim-control-arrows-read-the-destination ()
  "Normal WORD motion includes punctuation. Insert word motion can land on it."
  (emacsvox-eat-test--with-vim
    (send "\e[Hred green,blue  gold\e[K\e[H")
    (should (equal (send "\e[1;5H" 'C-right) '("green,blue")))
    (should (equal (send "\e[1;17H" 'C-right) '("gold")))
    (should (equal (send "\e[2;1H" 'C-right) '("beta")))
    (should (equal (send "\e[1;17H" 'C-left) '("gold")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;17H" ?i) '("Insert mode")))
    (should (equal (send "\e[1;11H" 'C-left) '("blue")))
    (should (equal (send "\e[1;10H" 'C-left) '(?,)))
    (should (equal (send "\e[1;5H" 'C-left) '("green")))
    (should (equal (send "\e[H" 'C-left) '("red")))
    (should-not (send "\e[H" 'C-left))))

(ert-deftest emacsvox-eat-vim-word-stops-between-writing-systems ()
  "Lowercase motions distinguish Vim word classes while W groups a whole WORD."
  (emacsvox-eat-test--with-vim
    (send "\e[Hgo abc漢字xyzあア한\e[K\e[H")
    (should (equal (send "\e[1;4H" ?w) '("abc")))
    (should (equal (send "\e[1;7H" ?w) '("漢字")))
    (should (equal (send "\e[1;11H" ?w) '("xyz")))
    (should (equal (send "\e[1;14H" ?w) '("あ")))
    (should (equal (send "\e[1;16H" ?w) '("ア")))
    (should (equal (send "\e[1;18H" ?e) '("한")))
    (send "\e[H")
    (should (equal (send "\e[1;4H" ?W) '("abc漢字xyzあア한")))))

(ert-deftest emacsvox-eat-vim-word-arrows-across-wide-glyphs ()
  "Words, highlight offsets and the cursor agree on a mixed-width Vim row."
  (emacsvox-eat-test--with-vim
    (send "\e[Hwide 界面 \e[7mend\e[0m  \e[8m秘\e[0mZ\e[K\e[H")
    (should (equal (send "\e[1;6H" 'C-right) '("界面")))
    (should (equal (send "\e[1;11H" 'C-right) '("end")))
    (let* ((screen emacsvox-terminal--screen-snapshot)
           (text (plist-get screen :text))
           (highlight (seq-find (lambda (run) (memq 'inverse-like (plist-get (caddr run) :traits)))
                                (plist-get screen :styles))))
      (should (equal (car (plist-get screen :rows)) "wide 界面 end    Z"))
      (should (equal (substring text (car highlight) (cadr highlight)) "end"))
      (should (= (plist-get screen :cursor-column) 10))
      (should (= (plist-get screen :cursor-offset) 8)))
    (should (equal (send "\e[1;6H" 'C-left) '("界面")))))

(ert-deftest emacsvox-eat-vim-word-arrows-wait-for-the-latest-cursor ()
  "A pending redraw must not consume an arrow sent from the new cursor."
  (emacsvox-eat-test--with-vim
    (send "\e[Hred green blue gold\e[K\e[H")
    (key 'C-right)
    (eat-term-process-output eat-terminal "\e[1;5H")
    (eat-term-redisplay eat-terminal)
    (emacsvox-eat-update-hook)
    (key 'C-right)
    (setq speech nil)
    (emacsvox-eat-test--finish-screen-burst)
    (should-not speech)
    (should (equal (send "\e[1;11H") '("blue")))
    ;; Both keys can also reach the peer before it sends either redraw.
    (key 'C-left)
    (key 'C-left)
    (should (equal (send "\e[1;5H") '("green")))
    (should (equal (send "\e[H") '("red")))
    ;; A coalesced redraw speaks once. A new edit starts at that destination.
    (key 'C-right)
    (key 'C-right)
    (should (equal (send "\e[1;11H") '("blue")))
    (should-not (send "\e[1;11H"))
    (should (equal (send "\e[1;11Hlue gold\e[K\e[1;11H" ?x) '(?b)))))

(ert-deftest emacsvox-eat-vim-failed-send-keeps-the-last-confirmed-mode ()
  "An undelivered Insert key cannot change Normal evidence or start a timer."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H" ?j)
    (should emacsvox-terminal--vim-normal-evidence)
    (let (observed)
      (should-error
       (emacsvox--advice-eat-self-input-around
        (lambda (count key)
          (setq observed (list count key emacsvox-terminal--vim-keys emacsvox-terminal--editor-expiry emacsvox-terminal--vim-normal-evidence))
          (error "Failed send"))
        1 ?i))
      (should (equal observed '(1 ?i nil nil t))))
    (should emacsvox-terminal--vim-normal-evidence)
    (should-not emacsvox-terminal--vim-keys)
    (should-not emacsvox-terminal--editor-expiry)
    (should (equal (send "\e[H" ?k) '("alpha one")))))

(ert-deftest emacsvox-eat-vim-expiry-rechecks-the-last-key ()
  "An earlier deadline cannot discard the next key or outlive the profile."
  (emacsvox-eat-test--with-vim
    (let ((reader (emacsvox-terminal--profile-reader)))
      (key ?d)
      (let ((first emacsvox-terminal--editor-expiry))
        (should (timerp first))
        (key ?w)
        (should (eq first emacsvox-terminal--editor-expiry))
        (emacsvox-terminal--editor-expire reader)
        (should (equal emacsvox-terminal--vim-keys '(?d ?w)))
        (should-not (eq first emacsvox-terminal--editor-expiry)))
      (setq emacsvox-terminal--vim-deadline (- (float-time) 1))
      (emacsvox-terminal--editor-expire reader)
      (should-not emacsvox-terminal--vim-keys)
      (should-not emacsvox-terminal--editor-expiry)
      (key ?j)
      (emacsvox-terminal--set-application-profile 'terminal)
      (should-not emacsvox-terminal--editor-expiry)
      (should-not emacsvox-terminal--vim-keys))))

(ert-deftest emacsvox-eat-editor-terminal-input-keys ()
  "Forward graphical Escape and word arrows for the profiles that use them."
  (let ((eat-semi-char-mode-map (make-sparse-keymap))
        (eat-char-mode-map (make-sparse-keymap))
        (eat-eshell-char-mode-map (make-sparse-keymap))
        (eat-eshell-semi-char-mode-map (make-sparse-keymap))
        (emacsvox-eat-application-profile 'terminal) sent)
    (define-key eat-char-mode-map [escape] #'ignore)
    (emacsvox-eat--install-editor-keys)
    (should-not (lookup-key eat-semi-char-mode-map [escape]))
    (should-not (lookup-key eat-semi-char-mode-map [C-right]))
    (setq emacsvox-eat-application-profile 'nano)
    (should (eq (lookup-key eat-semi-char-mode-map [C-right]) #'eat-self-input))
    (should (eq (lookup-key eat-char-mode-map [C-left]) #'eat-self-input))
    (should-not (lookup-key eat-semi-char-mode-map [escape]))
    (setq emacsvox-eat-application-profile 'vim)
    (should (eq (lookup-key eat-char-mode-map [escape]) #'ignore))
    (should (eq (lookup-key eat-semi-char-mode-map [C-right]) #'eat-self-input))
    (should (eq (lookup-key eat-eshell-semi-char-mode-map [C-left]) #'eat-self-input))
    (should-not (lookup-key eat-semi-char-mode-map [27]))
    (cl-letf (((symbol-function 'eat-self-input) (lambda (n event) (setq sent (list n event)))))
      (call-interactively (lookup-key eat-semi-char-mode-map [escape])))
    (should (equal sent '(1 27)))))

(ert-deftest emacsvox-eat-vim-hidden-insert-cannot-acknowledge-a-macro ()
  "An open line can enter Insert while Vim hides the mode indicator."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1H" ?j)
    (should emacsvox-terminal--vim-normal-evidence)
    (send "\e[3;1H\e[K\e[4;1H3,1 All\e[3;1H" ?o)
    (mapc #'key '(?@ ?a))
    (emacsvox-terminal--editor-after-send (emacsvox-terminal--profile-reader 'vim))
    (should-not emacsvox-terminal--editor-quiet-timer)
    (should (equal (send "@a") '("@a")))))

(ert-deftest emacsvox-eat-vim-typing-echo-preferences ()
  "Honor independent character, word and line echo on Vim's rendered text."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[1;10H" ?A)
    (let ((emacsvox-character-echo nil) (emacsvox-word-echo t) (emacsvox-line-echo t))
      (should-not (send "s" ?s))
      (should (equal (send " " ?\s) '("ones")))
      (mapc #'key (string-to-list "two new "))
      (should (equal (send "two new ") '("two new")))
      (should (equal (send "\e[2;1H\e[K" 'return) '("alpha ones two new")))
      (let ((emacsvox-word-echo nil))
        (mapc #'key '(?a ?\s))
        (should-not (send "a "))))))

(ert-deftest emacsvox-eat-vim-echo-before-existing-space ()
  "Inserting a space just before another still completes the word."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[1;6H" ?i)
    (let ((emacsvox-character-echo nil) (emacsvox-word-echo t))
      (should (equal (send "  one\e[1;7H" ?\s) '("alpha"))))))

(ert-deftest emacsvox-eat-vim-open-type-and-backspace ()
  "Use the same edit tone and character reader as ordinary Emacs Backspace."
  (emacsvox-eat-test--with-vim
    (let (calls)
      (cl-letf (((symbol-function 'emacsvox-speak-edit-operation) (lambda (op &rest _) (push op calls)))
                ((symbol-function 'emacsvox-speak-this-char) (lambda (char) (push char calls)))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (push (list text (plist-get (plist-get args :facts) :edit-operation)) calls))))
        (send "\e[2;1H\e[K\e[3;1Hbeta two\e[4;1H-- INSERT --\e[K\e[2;1H" ?o)
        (should (equal calls '(("Insert mode" line-created))))
        (send "o" ?o)
        (setq calls nil)
        (send "\e[2;1H\e[K" 'backspace)
        (should (equal (reverse calls) '(deletion ?o)))
        (setq calls nil)
        (send "\e[2;1H" 'backspace)
        (should-not calls)))))

(ert-deftest emacsvox-eat-vim-navigation-indentation ()
  "Give the configured indentation cue on the destination line."
  (emacsvox-eat-test--with-vim
    (let ((emacsvox-audio-indentation t)
          (emacsvox-indentation-presentation 'spoken-pitch-tone))
      (send "\e[2;1H    beta two\e[K\e[H")
      (let* ((line (car (send "\e[4;1H2,5 All\e[2;5H" ?j)))
             (facts (get-text-property (string-match "beta" line) 'emacsvox-aural-facts line)))
        (should (= 4 (plist-get facts :indentation-columns)))
        (should (eq 'spoken-pitch-tone (plist-get facts :indentation-presentation))))
      (should (equal (send "\e[2;6H" ?l) '(?e)))
      (send "\e[3;1H  3   gamma\e[K\e[2;6H")
      (key ?3)
      (let* ((line (car (send "\e[4;1H3,3 All\e[3;7H" ?G)))
             (facts (get-text-property (string-match "gamma" line) 'emacsvox-aural-facts line)))
        (should (= 2 (plist-get facts :indentation-columns)))
        (should-not (get-text-property 0 'emacsvox-aural-facts line)))
      (setq emacsvox-audio-indentation nil)
      (let ((line (car (send "\e[4;1H2,5 All\e[2;5H" ?k))))
        (should (string-match "beta" line))
        (should-not (text-property-not-all 0 (length line) 'emacsvox-aural-facts nil line))))))

(ert-deftest emacsvox-eat-vim-numbered-editing-rows ()
  "Follow relative numbers and distinguish file indentation from the margin."
  (emacsvox-eat-test--with-vim
    (let ((emacsvox-audio-indentation t) (emacsvox-indentation-presentation 'spoken))
      (send "\e[H1   alpha\e[K\e[2;1H  1   beta\e[K\e[3;1H  2 \e[K\e[4;1H1,1 All\e[K\e[1;5H")
      (let ((line (car (send "\e[H  1 \e[2;1H2   \e[3;1H  1 \e[4;1H2,1 All\e[2;5H" ?j))))
        (should (equal line "  beta"))
        (should (= 2 (plist-get (get-text-property 2 'emacsvox-aural-facts line) :indentation-columns))))
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest args) (push (plist-get (plist-get args :facts) :line-condition) speech))))
        (should (equal (send "\e[H  2 \e[2;1H  1 \e[3;1H3   \e[4;1H3,1 All\e[3;5H" 'down) '(empty))))
      (send (concat "\e[H\e[33m  1 \e[0malpha\e[K\e[2;1H\e[33m  2 \e[0m  beta\e[K"
                    "\e[3;1H\e[33m  3 \e[0m\e[K\e[4;1H\e[K\e[1;5H"))
      (let ((line (car (send "\e[2;5H" ?j))))
        (should (equal line "  beta"))
        (should (= 2 (plist-get (get-text-property 2 'emacsvox-aural-facts line) :indentation-columns))))
      (should (equal (send "\e[1;5H" ?k) '("alpha")))
      (key ?d)
      (should (equal (send "\e[1;5H  beta\e[K\e[2;5H\e[K\e[1;7H" ?d) '("alpha")))
      (key ?>)
      (should (equal (send "\e[1;5H    beta\e[K\e[1;9H" ?>) '("Column 5")))
      (send "\e[1;1H  7 literal text\e[K\e[1;1H")
      (should (equal (emacsvox-terminal--vim-cursor-line emacsvox-terminal--screen-snapshot) "  7 literal text")))))

(ert-deftest emacsvox-eat-vim-navigation-capitalization ()
  "Present capitals and all-caps words using the EAT buffer's reading settings."
  (let ((submit (symbol-function 'emacsvox-aural-submit)))
    (emacsvox-eat-test--with-vim
      (emacsvox-eat-mode-setup)
      (setq-local tts-caps t
                  emacsvox-capitalization-presentation 'spoken
                  emacsvox-audio-indentation t
                  emacsvox-indentation-presentation 'spoken)
      (send "\e[2;1H    Ready HTTP end\e[K\e[H")
      ;; Capture the prepared utterance, after the shared reader applies its cues.
      (cl-letf (((symbol-function 'emacsvox-aural-submit) submit)
                ((symbol-function 'tts-speak) (lambda (text) (push text speech))))
        (let* ((line (car (send "\e[4;1H2,5 All\e[2;5H" ?j)))
               (labels (cl-loop for plan in (emacsvox-aural--submission-plans-in line)
                                append (mapcar #'emacsvox-aural-concrete-action-text
                                               (emacsvox-aural-concrete-plan-before plan)))))
          (should (equal line "    Ready HTTP end"))
          (should (equal (delq nil labels) '("indent 4" "cap" "all caps"))))
        (setq-local emacsvox-capitalization-presentation 'tone)
        (dolist (motion `((?w "\e[4;1H2,11 All\e[2;11H" "HTTP" ,emacsvox-capitalization-all-caps-tone)
                          (?b "\e[4;1H2,5 All\e[2;5H" "Ready" ,emacsvox-capitalization-capital-tone)))
          (pcase-let* ((`(,key ,redraw ,expected ,tone) motion)
                       (word (car (send redraw key)))
                       (actions (get-text-property 0 emacsvox-aural-concrete-positioned-actions-property word)))
            (should (equal word expected))
            (should (length= actions 1))
            (should (= (emacsvox-aural-concrete-action-pitch
                        (emacsvox-aural-concrete-positioned-action-action (car actions)))
                       (plist-get tone :pitch)))))
        (setq-local tts-caps nil)
        (let ((word (car (send "\e[4;1H2,11 All\e[2;11H" ?w))))
          (should (equal word "HTTP"))
          (should-not (text-property-not-all
                       0 (length word) emacsvox-aural-concrete-positioned-actions-property nil word)))))))

(ert-deftest emacsvox-eat-vim-plain-and-blank-rows ()
  "Read a literal file row named blank and use the configured cue on an empty row."
  (emacsvox-eat-test--with-vim
    (let (actions)
      (cl-letf (((symbol-function 'emacsvox-aural-submit-actions)
                 (lambda (&rest args) (push args actions))))
        (send "\e[2;1Hblank\e[K\e[3;1H\e[K\e[H")
        (should (equal (send "\e[2;1H" ?j) '("blank")))
        (should-not actions)
        (should-not (send "\e[3;1H" 'down))
        (should (length= actions 1))
        (should (eq 'empty (plist-get (plist-get (car actions) :facts) :line-condition)))
        (should (eq 'replaceable (plist-get (car actions) :delivery-policy)))
        (should-not (send "\e[3;1H"))
        (should (length= actions 1))
        (setq speech nil)
        (emacsvox-eat-speak-current-row)
        (should (equal speech '("Current terminal row 3 of 4")))))))

(ert-deftest emacsvox-eat-vim-macro-feedback ()
  "Distinguish an observed replay result, an invisible request and literal input."
  (emacsvox-eat-test--with-vim
    (key ?q)
    (should (equal (send "\e[4;1Hrecording @a     1,1 All\e[H" ?a) '("Recording register a")))
    (should (equal (send "\e[4;1H\e[K1,1 All\e[H" ?q) '("Recording stopped")))
    (key ?@)
    (should (equal (send "\e[Hlpha one\e[K\e[H" ?a) '("Replay register a, lpha one")))
    (key ?@)
    (should (equal (send "\e[2;1Hedited below\e[K\e[H" ?a)
                   '("Replay register a, 1 visible row changed. Row 2, edited below")))
    (mapc #'key '(?@ ?@))
    (emacsvox-terminal--editor-after-send (emacsvox-terminal--profile-reader 'vim))
    (should (timerp emacsvox-terminal--editor-quiet-timer))
    (cancel-timer emacsvox-terminal--editor-quiet-timer)
    (setq speech nil)
    (emacsvox-terminal--editor-quiet-response (emacsvox-terminal--profile-reader 'vim) '(?@ ?@) "Replay last macro")
    (should (equal speech '("Replay last macro requested")))
    (should (equal (send "\e[Hpha one\e[K\e[H") '("Replay last macro, pha one")))
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (mapc #'key '(?@ ?a))
    (emacsvox-terminal--editor-after-send (emacsvox-terminal--profile-reader 'vim))
    (should-not emacsvox-terminal--editor-quiet-timer)
    (should (equal (send "@apha one\e[1;3H") '("@a")))))

(ert-deftest emacsvox-eat-vim-folds ()
  "Speak the rendered fold count and the row exposed when it opens."
  (emacsvox-eat-test--with-vim
    (mapc #'key '(?z ?f ?2))
    (should (equal (send "\e[H+--  3 lines: alpha one---------\e[K\e[H" ?j)
                   '("Fold created, 3 lines, alpha one")))
    (key ?z)
    (should (equal (send "\e[Halpha one\e[K\e[H" ?o) '("Fold opened, 3 lines, alpha one")))
    (key ?z)
    (should (equal (send "\e[H+--  3 lines: alpha one---------\e[K\e[H" ?c)
                   '("Fold closed, 3 lines, alpha one")))
    (key ?z)
    (should-not (send "\e[H" ?c))))

(ert-deftest emacsvox-eat-vim-filename-completion ()
  "Read the full name including spaces from the Ex prompt and Insert popup."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 72 4)
    (send "\e[4;1H:edit tw\e[K")
    (should (equal (send "o\\ words.txt" 9) '("two words.txt")))
    (send "\e[4;1H-- INSERT --\e[K\e[Hfind tw\e[K\e[1;8H" ?i)
    (key 24)
    (should (equal (send (concat "o words.txt\e[2;1H\e[7mtwo words.txt\e[0m\e[K"
                                 "\e[4;1H-- File name completion (^F^N^P) match 1 of 2\e[1;19H") 6)
                   '("two words.txt, 1 of 2")))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[1;8H" 5) '("Completion cancelled")))
    (key 24)
    (should (equal (send "\e[4;1H-- File name completion (^F^N^P) Pattern not found\e[1;8H" 6)
                   '("Pattern not found")))))

(ert-deftest emacsvox-eat-vim-ex-results-and-retention ()
  "Separate command output from file rows and retain the result with its prompt."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:set number?\e[K")
    (should (equal (send "\e[4;1Hnonumber   1,1 All\e[K\e[H" 'return) '("nonumber")))
    (send "\e[4;1H:%s/a/b/gn\e[K")
    (should (equal (send "\e[4;1H5 matches on 3 lines  1,1 All\e[K\e[H" 'return)
                   '("5 matches on 3 lines")))
    (let ((marks "Mark a, line 2, column 0, beta two. Press ENTER to continue"))
      (should (equal (send (concat "\e[2;1Hmark line  col file/text\e[K"
                                   "\e[3;1H a    2   0 beta two\e[K\e[4;1HPress ENTER to continue\e[K"))
                     (list marks)))
      (setq speech nil)
      (emacsvox-eat-speak-retained-status)
      (should (equal speech (list (concat "Retained terminal status: " marks)))))
    (should (equal (send (concat "\e[2;1HType Name Content\e[K\e[3;1H  l  \"a   note^J\e[K"
                                 "\e[4;1HPress ENTER to continue\e[K"))
                   '("Register a, note^J. Press ENTER to continue")))))

(ert-deftest emacsvox-eat-vim-buffers-tabs-and-quickfix ()
  "Prefer the active tab to a stale filename and speak a quickfix diagnostic."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:bnext\e[K")
    (should (equal (send "\e[Hsecond file\e[4;1H\"two\" 1L, 12B    1,1 All\e[H" 'return)
                   '("Buffer two, line 1, column 1, second file")))
    (key ?g)
    (should (equal (send "\e[H\e[1m one \e[0m two                  X\e[2;1Hfirst file\e[2;1H" ?t)
                   '("Tab one, line 1, column 1, first file")))
    (send "\e[4;1H:cprevious\e[K")
    (should (equal (send "\e[4;1H(1 of 3): missing comma   2,2 All\e[2;2H" 'return)
                   '("Result 1 of 3, line 2, column 2, missing comma")))))

(ert-deftest emacsvox-eat-vim-main-screen-tabs ()
  "A plain stock tab bar can confirm a neighbour after a known tab opens."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:tabedit one\e[K")
    (should (equal (send "\e[H two | one __________X\e[2;1Hfirst\e[K\e[4;1H\"one\" 1L, 6B   1,1 All\e[2;1H" 'return)
                   '("Tab one, line 1, column 1, first")))
    (key ?g)
    (should (equal (send "\e[2;1Hsecond\e[2;1H" ?t) '("Tab two, line 1, column 1, second")))
    (key ?g)
    (should (equal (send "\e[H new | one __________X\e[2;1Hfirst\e[K\e[2;1H" ?T)
                   '("Tab, line 1, column 1, first")))))

(ert-deftest emacsvox-eat-vim-help-two-repaints ()
  "Wait for the help split when the filename arrives first."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H:help motion\e[K")
    (should-not (send "\e[4;1H\"intro.txt\" [readonly] 90L, 500B\e[K" 'return))
    (should (equal (send "\e[Hmotion help\e[K\e[2;1Hintro.txt [Help][RO]   20,1 All\e[K\e[H")
                   '("Help intro.txt, line 20, column 1, motion help")))))

(ert-deftest emacsvox-eat-vim-motion-follows-the-file-ruler-when-scrolling ()
  "Read a horizontally panned line and identical rows scrolling past the cursor."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[Hlong tail\e[K\e[4;1H1,204 Top\e[K\e[1;9H" ?$) '(?l)))
    (should (equal (send "\e[Halpha one\e[K\e[4;1H1,1 Top\e[K\e[H" ?0) '(?a)))
    (send "\e[Hsame\e[K\e[2;1Hsame\e[K\e[3;1Hsame\e[K\e[4;1H38,1 50%\e[K\e[H")
    (should (equal (send "\e[4;1H37,1 50%\e[H" ?k) '("same")))
    (should (equal (send "\e[4;1H36,1 50%\e[H" 'up) '("same")))
    (should-not (send "\e[H" 'up))))

(ert-deftest emacsvox-eat-vim-end-on-an-omitted-space ()
  "Vim's final file column can land on a blank beyond the captured text."
  (emacsvox-eat-test--with-vim
    (send "\e[Hword\e[K\e[4;1H1,1 All\e[K\e[H")
    (should (equal (send "\e[1;5H  \e[4;1H1,7 All\e[K\e[1;7H" ?$) '(32)))))

(ert-deftest emacsvox-eat-vim-word-clipping-requires-visible-evidence ()
  "Distinguish a panned word from a complete word at the terminal edge."
  (emacsvox-eat-test--with-vim
    (send "\e[H6789TAIL\e[K\e[4;1H1,244 All\e[K\e[1;8H")
    (let ((prefix (make-string 40 ?a)))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (should (eq (plist-get args :delivery-policy) 'replaceable))
                   (push (list text (plist-get (plist-get args :facts) :word-clipping)) speech))))
        (should (equal (send (concat "\e[H" prefix "\e[4;1H1,1 All\e[K\e[H") ?b)
                       (list (list prefix 'continues-offscreen))))
        (should (equal (send "\e[H6789TAIL\e[K\e[4;1H1,244 All\e[K\e[1;8H" ?e)
                       '(("6789TAIL" starts-offscreen))))
        (send "\e[H      x\e[K\e[4;1H1,247 All\e[K\e[1;7H")
        (should (equal (send (concat "\e[H" prefix "\e[4;1H1,1 All\e[K\e[H") ?b)
                       (list (list prefix nil))))
        (send "\e[4;1H1,40 All\e[K\e[1;40H")
        (should (equal (send "\e[4;1H1,1 All\e[K\e[H" ?b) (list (list prefix nil))))))))

(ert-deftest emacsvox-eat-vim-pages-marks-and-find-repeat ()
  "Read the destination when a scroll reuses the same cursor cell."
  (emacsvox-eat-test--with-vim
    (should (equal (send "\e[Hrow 20\e[K\e[4;1H20,1 50%\e[H" 4)
                   '("Line 20, column 1, row 20")))
    (key ?m)
    (should (equal (send "\e[H" ?a) '("Mark a requested at line 20, column 1")))
    (key ?')
    (should (equal (send "\e[4;1H21,1 50%\e[2;1H" ?b) '("Line 21, column 1, beta two")))
    (should (equal (send "\e[4;1H20,1 50%\e[H" 15) '("Line 20, column 1, row 20")))
    (should (equal (send "\e[4;1H21,1 50%\e[2;1H" 9) '("Line 21, column 1, beta two")))
    (should (equal (send "\e[2;3H" ?\;) '(?t)))
    (should (equal (send "\e[2;1H" ?,) '(?b)))))

(ert-deftest emacsvox-eat-vim-last-nonblank-and-sentence-destinations ()
  "Read the last nonblank and distinguish two sentences on one screen row."
  (emacsvox-eat-test--with-vim
    (send "\e[HFirst.  Second.   \e[K\e[H")
    (key ?g)
    (should (equal (send "\e[1;15H" ?_) '(?.)))
    (should (equal (send "\e[4;1H1,9 Top\e[K\e[1;9H" ?\() '("Line 1, column 9, Second.")))
    (send "\e[4;1H1,1 Top\e[K\e[H")
    (should (equal (send "\e[4;1H1,9 Top\e[K\e[1;9H" ?\)) '("Line 1, column 9, Second.")))))

(ert-deftest emacsvox-eat-vim-jump-destinations ()
  "Speak confirmed word searches, character finds, bracket and paragraph jumps."
  (emacsvox-eat-test--with-vim
    (send "\e[2;1Hbeta one\e[K\e[H")
    (key ?f)
    (should (equal (send "\e[1;7H" ?o) '(?o)))
    (should (equal (send "\e[2;6H" ?*) '("beta one")))
    (should (equal (send "\e[1;7H" ?#) '("alpha one")))
    (send "\e[2;1H(x)\e[K\e[2;1H")
    (should (equal (send "\e[4;1H2,3 Top\e[K\e[2;3H" ?%)
                   (list (concat "Line 2, column 3, " (emacsvox-terminal--deleted-character-name ?\))))))
    (should (equal (send "\e[3;1H\e[K\e[4;1H3,1 Top\e[K\e[3;1H" ?}) '("Line 3")))))

(ert-deftest emacsvox-eat-vim-file-boundaries-use-normal-position-feedback ()
  "G and gg read the destination and notify on the same terms as buffer jumps."
  (emacsvox-eat-test--with-vim
    (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon &rest _) (push icon speech)))
              ((symbol-function 'tts-notify)
               (lambda (text &rest _)
                 (should (eq (get-text-property 0 'personality text) 'voice-monotone-extra))
                 (push (string-trim text) speech)))
              ((symbol-function 'emacsvox-aural-submit-actions)
               (lambda (&rest args) (push (plist-get (plist-get args :facts) :line-condition) speech))))
      (should (equal (send "\e[4;1H3,1 All\e[K\e[3;1H" ?G) '(large-movement "gamma" "bottom")))
      (key ?G)
      (emacsvox-terminal--editor-after-send (emacsvox-terminal--profile-reader 'vim))
      (should (timerp emacsvox-terminal--editor-quiet-timer))
      (setq speech nil)
      (emacsvox-terminal--editor-quiet-response (emacsvox-terminal--profile-reader 'vim) '(?G) 100)
      (should (equal (reverse speech) '(large-movement "gamma" "bottom")))
      (key ?g)
      (should (equal (send "\e[4;1H1,1 All\e[K\e[H" ?g) '(large-movement "alpha one" "top")))
      (key ?2)
      (should (equal (send "\e[4;1H2,1 All\e[K\e[2;1H" ?G) '("Line 2, beta two")))
      (should (equal (send "\e[3;1H\e[K\e[4;1H3,0-1 All\e[K\e[3;1H" ?G)
                     '(large-movement empty "bottom")))
      (send "\e[4;1H-- INSERT --\e[K\e[3;1H" ?i)
      (should (equal (send "G" ?G) '(?G))))))

(ert-deftest emacsvox-eat-vim-yank-delete-word-and-repeat ()
  "Read a completed yank request and the results of a deletion and repeat."
  (emacsvox-eat-test--with-vim
    (key ?y)
    (key ?y)
    (should-not (send "\e[4;1H            y     1,1 Top\e[H"))
    (should (equal (send "\e[4;1H\e[K1,1 Top\e[H") '("Yank line, alpha one")))
    (key ?y)
    (should (equal (send "\e[H" ?y) '("Yank line, alpha one")))
    (key ?d)
    (should (equal (send "\e[Hone\e[K\e[H" ?w) '("alpha")))
    (should (equal (send "\e[H\e[K" ?.) '("Repeated change, blank")))
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (key ?y)
    (should (equal (send "yy" ?y) '("yy")))))

(ert-deftest emacsvox-eat-vim-yank-motions-and-counts ()
  "Speak the requested extent, including backwards yanks that move the cursor."
  (emacsvox-eat-test--with-vim
    (send "\e[H  alpha beta\e[K\e[4;1H1,9 All\e[K\e[1;9H")
    (key ?y)
    (should (equal (send "\e[1;9H" ?$) '("Yank to end, beta")))
    (key ?y)
    (should (equal (send "\e[4;1H1,3 All\e[1;3H" ?^) '("Yank to first nonblank, alpha, space")))
    (key ?y)
    (should (equal (send "\e[4;1H1,1 All\e[H" ?0) '("Yank to start, 2 spaces")))
    (mapc #'key '(?2 ?y ?2))
    (should (equal (send "\e[H" ?w) '("Yank 4 words")))
    (mapc #'key '(?y ?2))
    (should (equal (send "\e[H" ?$) '("Yank through 2 lines")))
    (mapc #'key '(?y ?1))
    (should-not (send "\e[H" ?0))
    (should (equal (send "\e[H" ?w) '("Yank 10 words")))
    (mapc #'key '(?5 ?y))
    (should (equal (send "\e[4;1H3 lines yanked    1,1 All\e[K\e[H" ?y) '("3 lines yanked")))))

(ert-deftest emacsvox-eat-vim-yank-with-no-redraw ()
  "A silent yank needs Normal-mode evidence and produces only one response."
  (emacsvox-eat-test--with-vim
    (setq speech nil)
    (mapc #'key '(?y ?$))
    (emacsvox-terminal--editor-quiet-response (emacsvox-terminal--profile-reader 'vim) '(?y ?$) 'yank)
    (should-not speech)
    (setq emacsvox-terminal--vim-normal-evidence t)
    (emacsvox-terminal--editor-after-send (emacsvox-terminal--profile-reader 'vim))
    (should (timerp emacsvox-terminal--editor-quiet-timer))
    (emacsvox-terminal--editor-quiet-response (emacsvox-terminal--profile-reader 'vim) '(?y ?$) 'yank)
    (should (equal speech '("Yank to end, alpha one")))
    (should-not (send "\e[H"))))

(ert-deftest emacsvox-eat-vim-backspace-over-trailing-spaces ()
  "Read the erased space when its blank terminal cell stays on screen."
  (emacsvox-eat-test--with-vim
    (send "\e[Hword  \e[K\e[4;1H-- INSERT --     1,7 All\e[K\e[1;7H" ?A)
    (should (equal (send "\e[4;20H6 All\e[1;6H" 'backspace) '(32)))
    (should (equal (send "\e[4;20H5 All\e[1;5H" 'backspace) '(32)))
    (should-not (send "\e[1;5H" 'backspace))))

(ert-deftest emacsvox-eat-vim-normal-deletes-trailing-space-and-line-suffix ()
  "Read x at a blank last cell and the text d$ removes."
  (emacsvox-eat-test--with-vim
    (send "\e[Hword   \e[K\e[4;1H1,7 All\e[K\e[1;7H")
    (should (equal (send "\e[4;1H1,6 All\e[1;6H" ?x) '(32)))
    (should-not (send "\e[1;6H" ?x))
    (send "\e[Hword test\e[K\e[1;6H")
    (key ?d)
    (should (equal (send "\e[K\e[1;5H" ?$) '("test")))))

(ert-deftest emacsvox-eat-vim-insert-word-line-erase-and-tabs ()
  "Use the displayed deletion and tab width, including a retained suffix."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[1;10H" ?A)
    (should (equal (send "\e[1;7H\e[K" 23) '("one")))
    (send "\e[1;7Hlast\e[1;7H")
    (should (equal (send "\e[Hlast\e[K\e[H" 21) '("alpha")))
    (should (equal (send "\e[H    last\e[1;5H" 'tab) '("Column 5")))
    (should (equal (send "\e[H        last\e[1;9H" 9) '("Column 9")))
    (should-not (send "\e[1;9H" 21))))

(ert-deftest emacsvox-eat-vim-selection-text-and-review ()
  "Include Vim's unstyled cursor cell and follow the selection as it shrinks."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- VISUAL --     1    1,1 All\e[H" ?v)
    (should (equal (send "\e[H\e[7malph\e[0ma\e[4;18H5    1,5 All\e[1;5H" ?e)
                   '("5 columns selected, alpha")))
    (should (equal (send "\e[H\e[7malp\e[0mha\e[4;18H4    1,4 All\e[1;4H" ?h)
                   '("4 columns selected, alph"))) ; codespell:ignore alph
    (setq speech nil)
    (emacsvox-eat-speak-vim-selection)
    (should (equal speech '("Visible selection, alph"))) ; codespell:ignore alph
    (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
      (unwind-protect
          (progn
            (send "\e[Halpha\e[4;1H\e[K1,4 All\e[1;4H" 'escape)
            (with-current-buffer review
              (setq speech nil)
              (emacsvox-eat-speak-vim-selection)
              (should (equal speech '("Visible selection, alph"))))) ; codespell:ignore alph
        (kill-buffer review)))))

(ert-deftest emacsvox-eat-vim-selection-changes-type-swaps-and-restores ()
  "Follow the fixed end across Visual mode changes and read a restored count."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- VISUAL --    1,1 All\e[H" ?v)
    (send "\e[4;1H-- VISUAL --    2,1 All\e[2;1H" ?j)
    (send "\e[4;1H-- VISUAL LINE --    2,1 All\e[2;1H" ?V)
    (should (equal (send "\e[4;1H-- VISUAL LINE --    3,1 All\e[3;1H" ?j) '("3 lines selected")))
    (should (equal (send "\e[4;1H-- VISUAL LINE --    1,1 All\e[H" ?o) '("3 lines selected")))
    (send "\e[4;1H1,1 All\e[K\e[H" 'escape)
    (key ?g)
    (send "\e[4;1H-- VISUAL LINE --   3   1,1 All\e[H" ?v)
    (should (equal (send "\e[4;1H-- VISUAL LINE --   2   2,1 All\e[2;1H" ?j)
                   '("2 lines selected, beta two")))))

(ert-deftest emacsvox-eat-vim-review-selected-whitespace-and-exclusive-end ()
  "Speak the selected text and extent, including a space or an empty file line."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- VISUAL --      1      1,6 All\e[K\e[1;6H" ?v)
    (setq speech nil)
    (emacsvox-eat-speak-vim-selection)
    (should (equal speech '("Visible selection, space")))
    (send "\e[4;1H1,1 All\e[K\e[H" 'escape)
    (send "\e[4;1H-- VISUAL --      1      1,1 All\e[K\e[H" ?v)
    (should (equal (send "\e[H\e[7ma\e[0m\e[4;26H1,2 All\e[1;2H" ?l)
                   '("1 column selected, a")))
    (send "\e[Halpha\e[3;1H\e[K\e[4;1H3,1 All\e[K\e[3;1H" 'escape)
    (send "\e[4;1H-- VISUAL LINE --   1    3,1 All\e[K\e[3;1H" ?V)
    (let ((review (save-window-excursion (emacsvox-eat-review-screen))))
      (unwind-protect
          (with-current-buffer review
            (setq speech nil)
            (emacsvox-eat-speak-vim-selection)
            (should (equal speech '("Visible selection, blank line"))))
        (kill-buffer review)))))

(ert-deftest emacsvox-eat-vim-normal-operators ()
  "Read the rendered replacement, deletion, indentation, join and yank request."
  (emacsvox-eat-test--with-vim
    (key ?r)
    (should (equal (send "\e[Hx\e[H" ?x) '("Replaced a with x")))
    (should (equal (send "\e[HX\e[1;2H" ?~) '("cap x")))
    (should (equal (send "\e[K\e[H" ?D) '("lpha one")))
    (send "\e[Halpha one\e[1;3H")
    (mapc #'key '(?d ?i))
    (should (equal (send "\e[H one\e[K\e[H" ?w) '("alpha")))
    (send "\e[Halpha one\e[H")
    (key ?y)
    (should (equal (send "\e[H" ?w) '("Yank word, alpha")))
    (key ?>)
    (should (equal (send "\e[H    alpha one\e[1;5H" ?>) '("Column 5")))
    (key ?<)
    (should (equal (send "\e[Halpha one\e[K\e[H" ?<) '("Column 1")))
    (should (equal (send "\e[1;10H beta two\e[2;1Hgamma\e[K\e[1;10H" ?J)
                   '("Joined, alpha one beta two")))
    (mapc #'key '(?3 ?d))
    (should (equal (send "\e[Hlast\e[K\e[4;1H3 fewer lines    1,1 All\e[H" ?d)
                   '("3 lines deleted, last")))))

(ert-deftest emacsvox-eat-vim-insert-arrows-and-change-word-echo ()
  "Read Insert arrow destinations and keep the first replacement characters."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[H" ?i)
    (should (equal (send "\e[1;2H" 'right) '(?l)))
    (should (equal (send "\e[2;2H" 'down) '("beta two")))
    (should (equal (send "\e[1;2H" 'up) '("alpha one")))
    (should (equal (send "\e[H" 'left) '(?a)))
    (send "\e[4;1H\e[K\e[H" 'escape)
    (key ?c)
    (should (equal (send "\e[H one\e[K\e[4;1H-- INSERT --\e[H" ?w) '("Insert mode")))
    (mapc #'key (string-to-list "new"))
    (should (equal (send "new one\e[1;4H") '("new")))
    (send "\e[4;1H\e[K\e[H" 'escape)
    (mapc #'key (string-to-list "cwblue"))
    (should (equal (send "\e[Hblue one\e[K\e[4;1H-- INSERT --\e[1;5H")
                   '("Insert mode" "blue")))))

(ert-deftest emacsvox-eat-vim-first-motion-after-escape ()
  "Read the first line reached whether Escape and movement repaint together or apart."
  (emacsvox-eat-test--with-vim
    (send "\e[4;1H-- INSERT --\e[K\e[2;4H" ?i)
    (key 'escape)
    (should (equal (send "\e[4;1H1,3 All\e[K\e[1;3H" ?k) '("Normal mode. alpha one")))
    (should (equal emacsvox-terminal--last-status-text "Normal mode"))
    (should (equal (plist-get emacsvox-terminal--last-likely-focus :text) "alpha one"))
    ;; Escape alone moves left.  Keep the pending j until the row changes.
    (send "\e[4;1H-- INSERT --\e[K\e[1;4H" ?a)
    (mapc #'key '(escape ?j))
    (should (equal (send "\e[4;1H1,3 All\e[K\e[1;3H") '("Normal mode")))
    (should (equal (send "\e[4;1H2,3 All\e[K\e[2;3H") '("beta two")))))

(ert-deftest emacsvox-eat-vim-delayed-and-partial-echo ()
  "Handle a late reply, acknowledge partial echoes and discard stale typing."
  (emacsvox-eat-test--with-vim
    (let ((clock (symbol-function 'float-time)))
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&optional time) (- (funcall clock time) 1.25))))
        (key ?j)))
    (should (equal (send "\e[2;1H") '("beta two")))
    (mapc #'key (append ":set noshowmode" '(return)))
    (should-not (send "\e[4;1H:set noshowmode    2,1 Top\e[K\e[2;1H"))
    ;; Without showmode, the i can cause no redraw of its own.
    (mapc #'key '(?i ?a ?j ?k ?l))
    (should (equal (send "\e[2;1Hajbeta two\e[2;3H") '("aj")))
    (should (equal (send "\e[2;3Hklbeta two\e[2;5H") '("kl")))
    (key ?j)
    (emacsvox-terminal--set-application-profile 'terminal)
    (emacsvox-terminal--set-application-profile 'vim)
    (should-not (send "\e[3;1H"))
    (key ?x)
    (setq emacsvox-terminal--vim-deadline (1- (float-time)))
    (should-not (send "xgamma\e[3;2H"))
    (should-not emacsvox-terminal--vim-keys)
    (mapc #'key '(?i ?j ?k))
    (should (equal (send "\e[4;1H-- INSERT --\e[K\e[3;2H") '("Insert mode")))
    (should (equal (send "jkgamma\e[3;4H") '("jk")))))

(ert-deftest emacsvox-eat-vim-split-reads-the-active-ruler ()
  "Use the cursor's status line even when another window shows a different ruler."
  (emacsvox-eat-test--with-vim
    (eat-term-resize eat-terminal 40 7)
    (send (concat "\e[2J\e[Halpha\e[2;1Hbeta\e[3;1H\e[7mfirst    1,1 All\e[0m"
                  "\e[4;1Hother\e[6;1H\e[7msecond  80,5 Bot\e[0m\e[H"))
    (key ?2)
    (should (equal (send "\e[3;10H\e[7m2,1 All\e[0m\e[2;1H" ?G) '("Line 2, beta")))
    (key ?m)
    (should (equal (send "\e[2;1H" ?a) '("Mark a requested at line 2, column 1")))
    (send "\e[3;1Hfirst    2,1 All\e[K\e[6;1H\e[K\e[2;1H")
    (should-not (plist-get (emacsvox-terminal--vim-status emacsvox-terminal--screen-snapshot) :ruler))))

(ert-deftest emacsvox-eat-vim-split-reads-the-active-window ()
  "Styled dividers delimit either window.  A literal pipe remains file text."
  (emacsvox-eat-test--with-vim
    (send "\e[Hleft  \e[7m|\e[0mRIGHT\e[2;1Hone|a \e[7m|\e[0mTWO\e[3;1Hthree \e[7m|\e[0mFOUR\e[H")
    (should (equal (send "\e[2;1H" ?j) '("one|a")))
    (send "\e[4;1HE486: Pattern not found: z\e[K\e[2;1H")
    (key 23)
    (should (equal (send "\e[2;8H" ?w) '("Right window, TWO")))
    (should (equal (send "\e[3;8H" ?j) '("FOUR")))
    (setq speech nil)
    (emacsvox-eat-speak-current-row)
    (should (equal speech '("Current terminal row 3 of 4: FOUR")))
    (send "\e[3;1Hthree            \e[K\e[3;1H")
    (should (equal (send "\e[3;1Hhree\e[K\e[3;1H" ?x) '(?t)))
    (send "\e[3;1H\e[K")
    (should (equal (send "\e[3;1Hree\e[3;1H" ?x) '("Current row, ree")))))

(provide 'emacsvox-terminal-vim-tests)
;;; emacsvox-terminal-vim-tests.el ends here
