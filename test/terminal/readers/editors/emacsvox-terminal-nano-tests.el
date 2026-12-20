;;; emacsvox-terminal-nano-tests.el --- GNU nano terminal replays  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(defconst emacsvox-eat-test--nano-keys
  "\e[7;1H^G Help    ^O Write Out\e[K\e[8;1H^X Exit    ^R Read File\e[K")

(defun emacsvox-eat-test--nano-display ()
  "Draw the shared eight-row nano document."
  (concat "\e[H\e[7m  GNU nano 8.7.1     demo.txt           \e[m"
          "\e[2;1HAlpha beta\e[K\e[3;1H  Second field\e[K\e[4;1H\e[K\e[5;1HA winding road\e[K"
          "\e[6;1H       [ Read 4 lines ]\e[K" emacsvox-eat-test--nano-keys "\e[2;1H"))

(defun emacsvox-eat-test--nano (steps &optional status)
  "Run STEPS after opening nano with optional multiplexer STATUS."
  (emacsvox-eat-test--interpreter
   status "nano demo.txt"
   (append (list (concat (unless status "\r\n\e[?1049h") (emacsvox-eat-test--nano-display))
                 '(:wait 120) '(:speech "Nano. demo.txt. Alpha beta")
                 (lambda ()
                   (should (eq emacsvox-eat-application-profile 'nano))
                   (should (eq emacsvox-terminal--profile-choice 'automatic))
                   (should (equal (emacsvox-terminal--active-review-text) "Alpha beta\n  Second field\n\nA winding road"))))
           steps)
   (if status 9 8)))

(ert-deftest emacsvox-eat-nano-automatic-movement ()
  "Keep names and shortcuts out of ordinary row, character and word feedback."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--nano
     '((:key right) "\e[2;2H" (:wait 100) (:speech ?l)
       (:key C-right) "\e[2;7H" (:wait 100) (:speech "beta")
       (:key C-right) "\e[3;3H" (:wait 100) (:speech "Second")
       (:key C-left) "\e[2;7H" (:wait 100) (:speech "beta")
       (:key down) "\e[3;7H" (:wait 100) (:speech "  Second field")
       (:key down) "\e[4;1H" (:wait 100) (:speech blank)
       (:key up) "\e[3;7H" (:wait 100) (:speech "  Second field")
       (:key 16) "\e[2;7H" (:wait 100) (:speech "Alpha beta")
       (:key down) (:wait 3200) "\e[3;7H" (:wait 100) (:speech))
     status)))

(ert-deftest emacsvox-eat-nano-word-at-scrolling-edge ()
  "Read a word reached by scrolling in place, ignoring an unrelated redraw."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--nano
     '("\e[2;1Hone\e[K\e[3;1Htwo\e[K\e[4;1Hthree\e[5;1Hfour\e[K\e[5;1H"
       (:wait 100) (:speech)
       (:key C-right) "\e[2;1Htwo\e[3;1Hthree\e[4;1Hfour\e[K\e[5;1Hfive more\e[5;1H"
       (:wait 100) (:speech "five")
       (:key prior) "\e[2;1H" (:wait 100) (:speech "two")
       (:key C-left) "\e[2;1Hone\e[3;1Htwo\e[K\e[4;1Hthree\e[5;1Hfour\e[K\e[2;1H"
       (:wait 100) (:speech "one")
       (:key C-left) "\e[2;1Hother\e[2;1H" (:wait 100) (:speech))
     status)))

(ert-deftest emacsvox-eat-nano-edit-preferences ()
  "Use the configured echo and standard character and edit announcements."
  (let ((emacsvox-line-echo nil) (emacsvox-character-echo t) (emacsvox-word-echo nil))
    (emacsvox-eat-test--nano
     (list '(:key ?x) "xAlpha beta\e[2;2H" '(:wait 100) '(:speech ?x)
           '(:key 127) "\e[2;1HAlpha beta\e[K\e[2;1H" '(:wait 100) '(:speech deletion ?x)
           '(:key delete) "\e[2;1Hlpha beta\e[K\e[2;1H" '(:wait 100) '(:speech deletion ?A)
           '(:key 13) "\e[2;1H\e[K\e[3;1Hlpha beta\e[K\e[3;1H" '(:wait 100) '(:speech line-created)
           (lambda () (setq-local emacsvox-character-echo nil emacsvox-word-echo t))
           '(:key ?A) "Alpha beta\e[3;2H" '(:wait 100) '(:speech)
           '(:key right) "\e[3;6H" '(:wait 100) '(:speech 32)
           '(:key 32) "  beta\e[3;7H" '(:wait 100) '(:speech "Alpha")))))

(ert-deftest emacsvox-eat-nano-split-last-row ()
  "Return can scroll the document while the cursor stays in the same cell."
  (let ((emacsvox-line-echo t))
    (emacsvox-eat-test--nano
     '((:key next) "\e[5;3H" (:wait 100) (:speech "A winding road")
       (:key 13) "\e[6;1H\e[K\e[5;3H" (:wait 100) (:speech)
       "\e[2;1H  Second field\e[K\e[3;1H\e[K\e[4;1HA \e[K\e[5;1Hwinding road\e[K\e[5;1H"
       (:wait 100) (:speech "A")
       (:key 13) "\e[2;1H\e[K\e[3;1HA \e[K\e[4;1H\e[K\e[5;1H"
       (:wait 100) (:speech "blank")
       (:key 13) "\e[6;1H\e[K\e[5;1H" (:wait 100) (:speech)))))

(ert-deftest emacsvox-eat-nano-search-and-return ()
  "Announce the prompt, honour field echo and read a match with a hidden cursor."
  (let ((emacsvox-character-echo nil) (emacsvox-word-echo nil))
    (emacsvox-eat-test--nano
     (list '(:key 23) "\e[6;1HSearch: \e[K\e[8;1H^C Cancel\e[K\e[6;9H" '(:wait 100) '(:speech "Search:")
           '(:key ?r) '(:key ?o) '(:key ?a) '(:key ?d) "road" '(:wait 100) '(:speech)
           (lambda () (should (equal (emacsvox-terminal--active-review-text) "Search: road")))
           '(:key 13) (concat "\e[6;1H\e[K" emacsvox-eat-test--nano-keys "\e[?25l\e[5;11H")
           '(:wait 100) '(:speech "A winding road")
           "\e[?25h" '(:wait 100) '(:speech)
           '(:key 23) "\e[6;1HSearch [road]: \e[K\e[8;1H^C Cancel\e[K\e[6;16H"
           '(:wait 100) '(:speech "Search [road]:")
           '(:key 13) "\e[6;1H\e[K" '(:wait 100) '(:speech)
           (concat emacsvox-eat-test--nano-keys "\e[5;11H")
           '(:wait 100) '(:speech "A winding road")
           '(:key 6) "\e[6;1HSearch [road]: \e[K\e[8;1H^C Cancel\e[K\e[6;16H"
           '(:wait 100) '(:speech "Search [road]:")
           '(:key 13) (concat "\e[6;1H  [ \"bad\" not found ]" emacsvox-eat-test--nano-keys "\e[5;11H")
           '(:wait 100) '(:speech "\"bad\" not found")))))

(ert-deftest emacsvox-eat-nano-repeat-search-and-file-ends ()
  "Name a second match on one line, a wrap and moves to the file ends."
  (emacsvox-eat-test--nano
   '((:key ?\M-w) "\e[2;5H" (:wait 100) (:speech "Column 5. Alpha beta")
     (:key ?\M-w) "\e[5;1H" (:wait 100) (:speech "A winding road")
     (:key ?\M-w) "\e[6;1H [ Search Wrapped ]\e[K\e[2;1H"
     (:wait 100) (:speech "Search Wrapped. Alpha beta")
     (:key ?\M-q) "\e[5;1H" (:wait 100) (:speech "A winding road")
     (:key ?\M-\\) "\e[2;1H" (:wait 100) (:speech "Alpha beta")
     (:key ?\M-/) "\e[5;15H" (:wait 100) (:speech "A winding road")
     (:key ?\M-/) "\e[6;1H\e[K\e[5;15H" (:wait 100) (:speech))))

(ert-deftest emacsvox-eat-nano-repeated-replacement ()
  "Follow a moving highlight even while the same question stays visible."
  (emacsvox-eat-test--nano
   (list '(:key 28) "\e[6;1HSearch (to replace): \e[K\e[8;1H^C Cancel\e[K\e[6;22H"
         '(:wait 100) '(:speech "Search (to replace):")
         '(:key 13) "\e[6;1HReplace with: \e[K" '(:wait 100) '(:speech "Replace with:")
         '(:key 13) (concat "\e[?25l\e[2;1H\e[7mA\e[m\e[6;1HReplace this instance?\e[K"
                           "\e[7;1H Y Yes    A All\e[K\e[8;1H N No    ^C Cancel\e[K\e[6;23H")
         '(:wait 100) '(:speech "Row 2, column 1. Alpha beta. Replace this instance? Y Yes, A All, N No, Control C Cancel")
         '(:key ?n) "\e[2;1HAlph\e[7ma\e[m\e[6;23H"
         '(:wait 100) '(:speech "Row 2, column 5. Alpha beta")
         (lambda ()
           (should (equal (emacsvox-terminal--active-review-text)
                          "Row 2, column 5. Alpha beta. Replace this instance? Y Yes, A All, N No, Control C Cancel")))
         '(:key ?y) "\e[2;5Ho bet\e[7ma\e[m\e[6;23H"
         '(:wait 100) '(:speech "Row 2, column 10. Alpho beta")
         '(:key ?n) (concat "\e[?25h\e[2;10Ha\e[6;1H [ Replaced 1 occurrence ]\e[K"
                           emacsvox-eat-test--nano-keys "\e[2;1H")
         '(:wait 100) '(:speech "Replaced 1 occurrence"))))

(ert-deftest emacsvox-eat-nano-modified-exit-and-write ()
  "Read the visible question and filename, then confirm the write only on evidence."
  (dolist (status '(nil "[0] 0:work*" "0 work"))
    (emacsvox-eat-test--nano
     (list '(:key 24) "\e[6;1HSave modified buffer?\e[K\e[7;1H Y Yes\e[K\e[8;1H N No  ^C Cancel\e[K\e[6;23H"
           '(:wait 100) '(:speech "Save modified buffer? Y Yes, N No, Control C Cancel")
           (lambda () (should (equal (emacsvox-terminal--active-review-text) emacsvox-terminal--last-status-text)))
           '(:key 3) (concat "\e[6;1H [ Cancelled ]\e[K" emacsvox-eat-test--nano-keys "\e[2;1H")
           '(:wait 100) '(:speech "Cancelled")
           '(:key 15) "\e[6;1HWrite to File: demo.txt\e[K\e[8;1H^C Cancel\e[K\e[6;24H"
           '(:wait 100) '(:speech "Write to File: demo.txt")
           '(:key 13) (concat "\e[6;1H\e[K" emacsvox-eat-test--nano-keys "\e[2;1H")
           '(:wait 150) '(:speech)
           "\e[6;1H [ Wrote 4 lines ]\e[K\e[2;1H"
           '(:wait 100) '(:speech "Wrote 4 lines")
           '(:key 24) (cond ((not status) "\e[?1049l")
                            ((string-prefix-p "[" status) "\e[H\e[Jhost$ nano demo.txt\r\nhost$ \e[9;1H[0] 0:work*\e[2;7H")
                            (t "\e[6;1H\e[K\e[7;1H\e[K\e[8;1Hhost$ \e[K"))
           '(:wait 120)
           (lambda ()
             (should (eq emacsvox-eat-application-profile 'terminal))
             (should (eq emacsvox-terminal--profile-choice 'automatic))
             (should-not emacsvox-terminal--editor-expiry)))
     status)))

(ert-deftest emacsvox-eat-nano-pane-switches ()
  "Say the position on entry, forget pending typing and follow the next key."
  (dolist (layout '(tmux-h screen-h))
    (let ((tmux (eq layout 'tmux-h)))
      (emacsvox-eat-test--replay
       41 12
       (list (concat "\e[?1049h" (emacsvox-eat-test--pane layout '("host$ ") "file")
                     "\e[7;1H GNU nano 8.7   demo.txt\e[K\e[8;1HAlpha beta\e[K\e[9;1H\e[K"
                     "\e[10;1H^G Help  ^O Write Out\e[K\e[11;1H^X Exit  ^R Read File\e[K\e[1;7H")
             '(:wait 100) '(:speech)
             (lambda () (should (eq emacsvox-eat-application-profile 'terminal)))
             "\e[8;1H" '(:wait 100)
             (list :speech (if tmux "Bottom pane, bash, Nano" "Window 1, shell, bottom region, Nano"))
             '(:key C-right) "\e[8;7H" '(:wait 100) '(:speech "beta")
             (lambda () (emacsvox-terminal--set-application-profile 'nano))
             '(:key ?a) "\e[1;7H" '(:wait 100)
             (list :speech (if tmux "Top pane, bash, Shell" "Window 0, shell, top region"))
             (lambda ()
               (should (eq emacsvox-terminal--profile-choice 'automatic))
               (should-not emacsvox-terminal--nano-input)
               (should-not emacsvox-terminal--editor-expiry))
             '(:key up) "echo hello" '(:wait 100) '(:speech "echo hello")
             "\e[8;7H" '(:wait 100)
             (list :speech (if tmux "Bottom pane, bash, Nano" "Window 1, shell, bottom region, Nano"))
             '(:key C-left) "\e[8;1H" '(:wait 100) '(:speech "Alpha"))))))

(ert-deftest emacsvox-eat-nano-switch-from-vim ()
  "Switch between two editors without reusing the previous command or timer."
  (emacsvox-eat-test--replay
   40 9
   (list "\e[?1049h\e[1;1Hone\e[2;1Htwo\e[8;23H1,1           All\e[9;1H[lab] 0:vi* 1:edit\e[H"
         '(:wait 100)
         (lambda () (should (eq emacsvox-eat-application-profile 'vim)))
         '(:key ?d) '(:key 2) '(:key ?n)
         (concat "\e[2J\e[9;1H[lab] 0:vi 1:edit*" (emacsvox-eat-test--nano-display))
         '(:wait 100) '(:speech "Window 1, edit, Nano")
         (lambda () (should-not emacsvox-terminal--vim-keys))
         '(:key down) "\e[3;1H" '(:wait 100) '(:speech "  Second field")
         '(:key 2) '(:key ?p)
         "\e[2J\e[Hone\e[2;1Htwo\e[8;23H1,1           All\e[9;1H[lab] 0:vi* 1:edit\e[H"
         '(:wait 100) '(:speech "Window 0, vi, Vim")
         '(:key ?j) "\e[8;23H2,1\e[2;1H" '(:wait 100) '(:speech "two"))))

(ert-deftest emacsvox-eat-nano-silent-redraw-and-status ()
  "Announce a mark and requested coordinates without reading the continuous ruler."
  (emacsvox-eat-test--nano
   '((:key 0) "\e[6;1H  [ Mark Set ]\e[K\e[2;1H" (:wait 100) (:speech "Mark Set")
     (:key right) "\e[2;2H" (:wait 100) (:speech ?l)
     (:key 0) "\e[6;1H  [ Mark Unset ]\e[K\e[2;2H" (:wait 100) (:speech "Mark Unset")
     (:key 3) "\e[6;1H  [ line  1/4, col 2/11 ]\e[K\e[2;2H" (:wait 100) (:speech "line 1/4, col 2/11")
     (:key right) "\e[6;1H  [ line  1/4, col 3/11 ]\e[K\e[2;3H" (:wait 100) (:speech ?p)
     "\e[6;1H\e[K\e[2;3H" (:wait 100) (:speech))))

(ert-deftest emacsvox-eat-nano-cut-within-line ()
  "Announce the selection cut from the line in either direction."
  (emacsvox-eat-test--nano
   '((:key C-right) "\e[2;7H" (:wait 100) (:speech "beta")
     (:key 11) "\e[2;1Hbeta\e[K\e[2;1H" (:wait 100) (:speech "Alpha")
     (:key 21) "\e[2;1HAlpha beta\e[2;7H" (:wait 100) (:speech "Alpha")
     (:key 11) "\e[2;7H\e[K" (:wait 100) (:speech "beta"))))

(ert-deftest emacsvox-eat-nano-cut-paste-and-help ()
  "Use the displayed text for cut, pasted lines and the internal help page."
  (emacsvox-eat-test--nano
   (list '(:key 11) "\e[2;1H  Second field\e[K\e[3;1H\e[K\e[2;1H"
         '(:wait 100) '(:speech "Alpha beta")
         '(:key 21) (concat (emacsvox-eat-test--nano-display) "\e[3;1H")
         '(:wait 100) '(:speech "Alpha beta")
         '(:key 7) (concat "\e[2J\e[H   Main nano help text\r\nFirst page\r\nMore help"
                          "\e[7;1H^L Refresh\e[8;1H^X Close\e[?25l\e[2;1H")
         '(:wait 100) '(:speech "Help. First page\nMore help")
         '(:key down) "\e[2;1HMore help\e[K\e[3;1HNext row\e[K\e[2;1H"
         '(:wait 100) '(:speech "More help")
         '(:key 24) (concat "\e[?25h" (emacsvox-eat-test--nano-display) "\e[3;1H")
         '(:wait 100) '(:speech "Help closed.   Second field"))))

(provide 'emacsvox-terminal-nano-tests)
;;; emacsvox-terminal-nano-tests.el ends here
