;;; emacsvox-terminal-gnu-screen-tests.el --- GNU Screen regions and controls  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-screen-numbered-windows ()
  "Read a switch from a confirmed caption, even at identical shell prompts."
  (dolist (top '(nil t))
    (cl-labels ((draw (title)
                  (concat (if top "\e[H" "\e[6;1H")
                          (emacsvox-eat-test--status-row title)
                          (if top "\e[2;1H" "\e[H") "host$ ")))
      (emacsvox-eat-test--replay
       40 6
       (list (concat "\e[?1049h" (draw "   0 bash")) '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?n) (draw "  12 build logs") '(:wait 100)
             '(:speech "Window 12, build logs")
             (draw "  12 other name") '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?p) (draw "   0 bash") '(:wait 100)
             '(:speech "Window 0, bash")
             (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
             (draw "   1 quiet") '(:wait 100) '(:speech)
             '(:sent "\C-an\C-ap"))))))

(ert-deftest emacsvox-eat-screen-region-titles ()
  "The focused region can change windows while its neighbour stays put."
  (dolist (vertical '(nil t))
    (let ((initial (emacsvox-eat-test--pane
                    (if vertical 'screen-v 'screen-h) '("host$ ") "private")))
      (emacsvox-eat-test--replay
       41 (if vertical 6 12)
       (list (concat "\e[?1049h" initial) '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?n)
             (string-replace "0 shell" "2 build" initial) '(:wait 100)
             (list :speech (if vertical "Window 2, build, left region" "Window 2, build, top region"))
             (string-replace "1 shell" "3 other" (string-replace "0 shell" "2 build" initial))
             '(:wait 100) '(:speech) '(:sent "\C-an"))))))

(defun emacsvox-eat-test--gnu-caption (&optional caption)
  "Draw CAPTION under a shell in a 60 by 6 Screen terminal."
  (format "\e[5;1H\e[K\e[6;1H\e[7m%-60s\e[m\e[1;7H" (or caption "   0 shell")))

(ert-deftest emacsvox-eat-gnu-screen-questions ()
  "Only a complete visible question invites an answer."
  (dolist (spec '((?k "Really kill this window [y/n]" "Kill this window? y for yes, n for no.")
                  (?\\ "Really quit and kill all your windows [y/n]"
                       "Quit Screen and kill all windows? y for yes, n for no.")
                  (?D "D" "Power detach can log you out. Capital D to continue, n to cancel.")))
    (let ((bar (emacsvox-eat-test--gnu-caption)))
      (emacsvox-eat-test--replay
       60 6
       (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
             '(:key ?\C-a) (list :key (car spec)) (concat "\e[5;1H\e[7m" (cadr spec) "\e[m")
             '(:wait 100) (list :speech (nth 2 spec)) '(:icons ask-question)
             (lambda () (should (equal (emacsvox-terminal--active-review-text) (nth 2 spec))))
             '(:key ?n) bar '(:wait 100) '(:speech "Cancelled") '(:icons n-answer)
             (list :sent (string ?\C-a (car spec) ?n)))))))

(ert-deftest emacsvox-eat-gnu-screen-title ()
  "Read the prefilled title, edits, and the result from the new caption."
  (emacsvox-eat-test--replay
   60 6
   (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
         '(:key ?\C-a) '(:key ?A) "\e[5;1H\e[7mSet window's title to: shell" '(:wait 100)
         '(:speech "Window title, shell") '(:icons ask-question)
         '(:key left) "\b" '(:wait 100) '(:speech ?l)
         '(:key ?X) "Xl\b" '(:wait 100) '(:speech ?X)
         '(:key ?\r) "\e[m" (emacsvox-eat-test--gnu-caption "   0 shelXl")
         '(:wait 100) '(:speech "Window 0, shelXl") '(:icons select-object))))

(ert-deftest emacsvox-eat-gnu-screen-notices ()
  "Use the real message extent. Keep orientation until the caption returns."
  (let ((bar (emacsvox-eat-test--gnu-caption "   0 private title")))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?r) (emacsvox-eat-test--gnu-message "-wrap")
           '(:wait 100) '(:speech "Wrap off") '(:icons item)
           '(:key ?\C-a) '(:key ?n) (emacsvox-eat-test--gnu-message "No other window.")
           '(:wait 100) '(:speech "No other window.") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?p) (emacsvox-eat-test--gnu-message "No other window.")
           '(:wait 100) '(:speech "No other window.") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?c) (emacsvox-eat-test--gnu-caption "   1 editor")
           '(:wait 100) '(:speech "Window 1, editor") '(:icons open-object)
           '(:key ?\C-a) '(:key ?N) (emacsvox-eat-test--gnu-message "This is window 1 (editor).")
           '(:wait 100) '(:speech "Window 1, editor")
           (emacsvox-eat-test--gnu-caption "   1 editor") '(:wait 100) '(:speech)))))

(ert-deftest emacsvox-eat-gnu-screen-requests ()
  "Report requests without promising a result or reading replaced text."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?l) '(:wait 110) '(:speech "Redisplay requested")
           '(:key ?\C-a) '(:key ?\t) '(:wait 110) '(:speech "Only one region")
           '(:key ?\C-a) '(:key ?\]) "\e[1;7Hprivate paste" '(:wait 110) '(:speech "Paste requested")
           '(:key ?\C-a) '(:key ?m) (emacsvox-eat-test--gnu-message "private message")
           '(:wait 110) '(:speech "Last message requested")
           bar '(:wait 110) '(:speech)
           '(:key ?\C-a) '(:key ?l) #'emacsvox-terminal--interrupt-interaction '(:wait 110) '(:speech)
           (lambda () (setq emacsvox-terminal--alternate-screen-output nil))
           '(:key ?\C-a) '(:key ?l) '(:wait 110) '(:speech)))))

(ert-deftest emacsvox-eat-gnu-screen-page-review ()
  "Announce the page and keys.  Keep both forms of explicit review available."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list
      (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
      '(:key ?\C-a) '(:key ??)
      (concat "\e[H  Screen key bindings, page 1 of 2.\r\n  Command key:  ^A   Literal ^A:  a\r\n"
              "  next   ^N sp n       copy     ^[\r\n[Press Space for next page; Return to end.]\r\n")
      '(:wait 110)
      '(:speech "Screen help, page 1 of 2. Space for next page, Return to close. Control e q b for bindings, control e q r to browse.")
      '(:icons help)
      #'emacsvox-eat-describe-layout '(:speech "GNU Screen controls cover the layout.")
      '(:key down) '(:wait 100) '(:speech)
      #'emacsvox-eat-speak-active-area '(:speech "After control a\nnext, control n or Space or n. copy, Escape")
      (lambda ()
        (let ((source (current-buffer)) (window (selected-window)))
          (cl-letf (((symbol-function 'emacsvox-terminal--submit) #'ignore))
            (emacsvox-eat-review-screen)
            (should (eq (selected-window) window))
            (should (looking-at-p "  Screen key bindings"))
            (should (string-search "Literal ^A" (buffer-string)))
            (emacsvox-eat-review-quit)
            (should (eq (current-buffer) source)))))
      '(:key ?\s) "\e[H  Screen key bindings, page 2 of 2.\e[K\r\n\e[K\r\n:kB: focus prev\e[K"
      "\r\n[Press Space or Return to end.]\e[K\r\n"
      '(:wait 100) '(:speech "Screen help, page 2 of 2. Space or Return to close.") '(:icons scroll)
      #'emacsvox-eat-speak-active-area '(:speech "After control a\nShift Tab, focus prev")
      '(:key ?\r) (concat "\e[2J" bar) '(:wait 110) '(:speech "Screen help closed") '(:icons close-object)))))

(ert-deftest emacsvox-eat-gnu-screen-chooser-order ()
  "A change of order can leave the same window selected."
  (let ((heading (format "\e[H%-55sFlags" " Num Name"))
        (selected (format "\e[7m%4d %-55s\e[m" 1 "logs")))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\")
           (concat (emacsvox-eat-test--gnu-caption "  --") heading
                   "\e[3;1H   0 shell\e[4;1H" selected "\r")
           '(:wait 110) '(:speech "Windows. Window 1, logs. Return to select.")
           '(:key ?m) (concat "\e[3;1H" selected "\e[4;1H\e[K   0 shell\e[3;1H")
           '(:wait 110) '(:speech "Window order changed. Window 1, logs")
           '(:key ?g) '(:wait 110) '(:speech "Group nesting toggle requested")
           '(:key ?a) '(:wait 110) '(:speech "All windows requested")
           '(:key ?\C-g) (concat "\e[2J" (emacsvox-eat-test--gnu-caption))
           '(:wait 110) '(:speech "Cancelled")))))

(ert-deftest emacsvox-eat-gnu-screen-choices ()
  "Follow the selected window, nested question and final caption."
  (cl-labels ((item (number name) (format "\e[7m%4d %-55s\e[m" number name)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\")
           (concat (emacsvox-eat-test--gnu-caption "  --")
                   (format "\e[H%-55sFlags" " Num Name") "\e[3;1H" (item 0 "shell")
                   "\e[4;1H   1 build logs\e[3;1H")
           '(:wait 100) '(:speech "Windows. Window 0, shell. Return to select.") '(:icons open-object)
           '(:key down) (concat "\e[3;1H\e[K   0 shell\e[4;1H" (item 1 "build logs") "\r")
           '(:wait 110) '(:speech "Window 1, build logs") '(:icons select-object)
           '(:key ?K) "\e[5;1H\e[7mReally kill window 1 (build logs) [y/n]\e[m"
           '(:wait 100) '(:speech "Kill window 1, build logs? y for yes, n for no.") '(:icons ask-question)
           '(:key ?n) "\e[5;1H\e[K\e[4;1H" '(:wait 100)
           '(:speech "Cancelled. Window 1, build logs") '(:icons n-answer)
           '(:key ?/) "\e[5;1H\e[7mSearch: \e[m" '(:wait 110) '(:speech "Find window")
           '(:key ?\C-g) "\e[5;1H\e[K\e[4;1H" '(:wait 100) '(:speech "Window 1, build logs")
           '(:key ?\r) (concat "\e[2J" (emacsvox-eat-test--gnu-caption "   1 build logs"))
           '(:wait 100) '(:speech "Window 1, build logs")))))

(ert-deftest emacsvox-eat-gnu-screen-copy-notices ()
  "Changing join and append options and checking margins must leave copy motion active."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hfirst row\r\nsecond word\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7")
           '(:key ?J) (emacsvox-eat-test--gnu-message "Lines joined with blanks") '(:wait 100)
           '(:speech "Lines joined with blanks")
           '(:key ?a) (emacsvox-eat-test--gnu-message ":set append") '(:wait 110) '(:speech "Append on")
           '(:key ?\C-g) (emacsvox-eat-test--gnu-message "Column 7(1..30) Line 3(+1024)")
           '(:wait 110) '(:speech "Row 3, column 7, margins 1 to 30")
           '(:key up) (concat bar "\e[2;1H") '(:wait 100) '(:speech "second word")
           '(:key ?w) "\e[2;8H" '(:wait 100) '(:speech "word")
           '(:key ?B) "\e[2;7H" '(:wait 100) '(:speech "word")
           '(:key ?E) "\e[2;12H" '(:wait 100) '(:speech "word")
           '(:key ?b) "\e[2;1H" '(:wait 100) '(:speech "second")
           '(:key ?f) '(:wait 110) '(:speech "Find forward, press a character")
           '(:key ?o) "\e[2;4H" '(:wait 100) '(:speech ?o)
           '(:key ?v) (emacsvox-eat-test--gnu-message ":set nu") '(:wait 100) '(:speech "Skip line numbers")
           '(:key ?V) (emacsvox-eat-test--gnu-message ":set nonu") '(:wait 100) '(:speech "Include line numbers")
           '(:key ?0) (concat bar "\e[2;1H") '(:wait 100) '(:speech ?s)
           '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted") '(:wait 100)
           '(:speech "Copy mode cancelled")))))

(ert-deftest emacsvox-eat-gnu-screen-copy-highlight ()
  "Read the new row or word while extending a visible mark, never the copied range."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hfirst row\r\nsecond word\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7") '(:icons open-object)
           '(:key up) (concat bar "\e[2;1H") '(:wait 100) '(:speech "second word")
           '(:key ?y) "\r\e[7msecond word\e[m\r" '(:wait 100) '(:speech "Line selected") '(:icons mark-object)
           '(:key ?k) "\e[1;1H\e[7mfirst row\e[m\r" '(:wait 100) '(:speech "first row") '(:icons mark-object)
           '(:key ?w) "\rfirst \e[7mrow\e[m\e[1;7H" '(:wait 100) '(:speech "row") '(:icons mark-object)
           '(:key ?\s) (emacsvox-eat-test--gnu-message "Copied 15 characters into buffer") '(:wait 100)
           '(:speech "Copied 15 characters") '(:icons save-object)))))

(ert-deftest emacsvox-eat-gnu-screen-copy-incremental-search ()
  "The field can change while the cursor stays on the document match."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hbegin\r\nbeta\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7")
           '(:key ?\C-r) (concat bar "\e[5;1H\e[7mI-search backward: \e[m\e[3;7H") '(:wait 100)
           '(:speech "Incremental search backward")
           '(:key ?b) "\e[5;20H\e[7mb\e[m\e[2;1H" '(:wait 100) '(:speech ?b)
           '(:key ?e) "\e[5;21H\e[7me\e[m\e[2;1H" '(:wait 100) '(:speech ?e)
           '(:key ?\C-r) "\e[1;1H" '(:wait 100) '(:speech "begin")
           '(:key ?\C-r) "\e[5;1H\e[7mfailing I-search backward: be\e[m\e[1;1H"
           '(:wait 100) '(:speech "Pattern not found")
           '(:key ?\C-g) "\e[5;1H\e[K\e[3;7H" '(:wait 100) '(:speech "Cancelled")
           '(:key up) "\e[2;1H" '(:wait 100) '(:speech "beta")
           '(:key ?\C-s) "\e[5;1H\e[7mI-search: \e[m\e[2;1H"
           '(:wait 100) '(:speech "Incremental search forward")
           '(:key ?w) "\e[5;11H\e[7mw\e[m\e[3;1H" '(:wait 100) '(:speech ?w)
           ;; Screen waits for an Escape sequence and clears the field
           ;; with spaces. The next arrow can also clear the exit notice.
           '(:key escape) '(:wait 310) '(:speech)
           (concat "\e[5;1H" (make-string 60 ?\s) "\e[3;1H") '(:wait 100) '(:speech "work$")
           '(:key right) "\e[3;2H" '(:wait 100) '(:speech ?o)
           '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted")
           '(:wait 110) '(:speech "Copy mode cancelled")
           '(:key up) (concat "\e[6;1H\e[7m" (format "%-60s" "   0 shell") "\e[m\e[3;7Hecho first")
           '(:wait 110) '(:speech "echo first")))))

(ert-deftest emacsvox-eat-gnu-screen-resume-vim ()
  "A motion can dismiss a copy notice and move the Vim cursor in one redraw."
  (dolist (nested '(nil t))
    (let ((bar (emacsvox-eat-test--gnu-caption)))
      (emacsvox-eat-test--replay
       60 (if nested 7 6)
       (list (concat "\e[?1049h" (when nested "\e[7;1H[lab] 0:ssh*")
                     bar "\e[Halpha\r\nbeta\r\ngamma\e[5;1H3,1 All\e[3;1H")
             '(:wait 100) '(:speech)
             (lambda () (emacsvox-terminal--set-application-profile 'vim))
             '(:key ?\C-a) '(:key ?\[)
             (emacsvox-eat-test--gnu-message "Copy mode - Column 1 Line 3(+100)")
             '(:wait 110) (list :speech (concat (when nested "Screen. ") "Copy mode. Row 3, column 1"))
             '(:key up) (concat bar "\e[5;1H3,1 All\e[2;1H") '(:wait 110) '(:speech "beta")
             '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted")
             '(:wait 110) '(:speech "Copy mode cancelled")
             '(:key ?k) (concat bar "\e[5;1H2,1 All\e[2;1H") '(:wait 110) '(:speech "beta")
             '(:sent "\C-a[\e[Aqk"))))))

(ert-deftest emacsvox-eat-gnu-screen-resume-history ()
  "Respect the restored window when an arrow dismisses a status message."
  (dolist (change '(same redraw switch delayed changed interrupted))
    (ert-info ((format "Restoring %s" change))
      (emacsvox-eat-test--replay
       60 6
       (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption) "\e[Hhost$ ")
             '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?n)
             (concat (when (eq change 'changed) "\e[2;1Hother output")
                     (emacsvox-eat-test--gnu-message "No other window."))
             '(:wait 110) '(:speech "No other window.")
             '(:key up)
             (pcase change
               ('delayed '(:wait 5000))
               ('redraw (emacsvox-eat-test--gnu-message "No other window."))
               ('interrupted #'emacsvox-terminal--interrupt-interaction)
               (_ '(:wait 5)))
             '(:wait 100) '(:speech)
             (concat (emacsvox-eat-test--gnu-caption (when (eq change 'switch) "   1 files"))
                     "\e[1;7Hecho history")
             '(:wait 110)
             (pcase change
               ((or 'same 'redraw) '(:speech "echo history"))
               ('switch '(:speech "Window 1, files"))
               (_ '(:speech)))
             '(:sent "\C-an\e[A"))))))

(ert-deftest emacsvox-eat-gnu-screen-resume-region ()
  "A message at the bottom can obscure the focus in any region."
  (dolist (layout '(screen-h screen-v))
    (dolist (second '(nil t))
      (ert-info ((format "Restoring %s second=%s" layout second))
        (cl-labels ((draw (input)
                      (emacsvox-eat-test--pane layout (list "first" (concat "host$ " input))
                                                "PRIVATE" second)))
          (let ((row (if (eq layout 'screen-h) 12 6)))
            (emacsvox-eat-test--replay
             41 row
             (list (concat "\e[?1049h" (draw "")) '(:wait 100) '(:speech)
                   '(:key ?\C-a) '(:key ?r)
                   (format "\e[%d;1H\e[7m-wrap\e[m  \b\b" row)
                   '(:wait 110) '(:speech "Wrap off")
                   '(:key up) (draw "echo hi") '(:wait 110) '(:speech "echo hi")
                   '(:key down) (draw "") '(:wait 110) '(:speech "Empty terminal input")
                   '(:key ?\C-a) '(:key ?r)
                   (format "\e[%d;1H\e[7m+wrap\e[m  \b\b" row)
                   '(:wait 110) '(:speech "Wrap on")
                   '(:key up) (emacsvox-eat-test--pane layout '("first" "host$ PRIVATE") "B" (not second))
                   '(:wait 110)
                   (list :speech (if (eq layout 'screen-h)
                                     (if second "Window 0, shell, top region" "Window 1, shell, bottom region")
                                   (if second "Window 0, shell, left region" "Window 1, shell, right region")))
                   '(:sent "\C-ar\e[A\e[B\C-ar\e[A")))))))))

(ert-deftest emacsvox-eat-gnu-screen-copy-append ()
  "A completed append, even in the title, speaks the count and releases copy mode."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (dolist (title '(nil t))
      (emacsvox-eat-test--replay
       60 6
       (list (concat "\e[?1049h" bar "\e[Hsecret\r\nwork$ ") '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?\[)
             (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 2(+1024) (60,5)")
             '(:wait 110) '(:speech "Copy mode. Row 2, column 7") '(:icons open-object)
             '(:key ?A)
             (if title (concat bar "\e]2;Appended 6 characters to buffer\e\\")
               (emacsvox-eat-test--gnu-message "Appended 6 characters to buffer"))
             '(:wait 110) '(:speech "Appended 6 characters") '(:icons save-object)
             '(:key ?\C-a) bar '(:key ?A) "\e[5;1H\e[7mSet window's title to: shell"
             '(:wait 110) '(:speech "Window title, shell"))))))

(ert-deftest emacsvox-eat-gnu-screen-copy ()
  "Read cursor motion after the notice clears. Never quote copied or pasted text."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar "\e[Hfirst\r\nsecond\r\nwork$ ") '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?\[)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 3(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 3, column 7") '(:icons open-object)
           '(:key up) (concat bar "\e[2;7H") '(:wait 100) '(:speech "second")
           '(:key left) "\b" '(:wait 100) '(:speech ?d)
           '(:key ?/) "\e[5;1H\e[7m/\e[m" '(:wait 100) '(:speech "Search forward") '(:icons ask-question)
           '(:key ?\r) (emacsvox-eat-test--gnu-message "Pattern not found") '(:wait 100)
           '(:speech "Pattern not found") '(:icons warn-user)
           '(:key ?\s) (emacsvox-eat-test--gnu-message "First mark set - Column 6 Line 2") '(:wait 110)
           '(:speech "First mark set. Row 2, column 6") '(:icons mark-object)
           '(:key up) (concat bar "\e[1;6H") '(:wait 100) '(:speech "first")
           '(:key ?\r) (emacsvox-eat-test--gnu-message "Copied 7 characters into buffer") '(:wait 100)
           '(:speech "Copied 7 characters") '(:icons save-object)
           '(:key ?\C-a) '(:key ?\]) (concat bar "\e[3;7HPRIVATE") '(:wait 110) '(:speech "Paste requested")))))

(ert-deftest emacsvox-eat-gnu-screen-status-privacy ()
  "Report results without a host, device or exchange path."
  (emacsvox-eat-test--replay
   60 6
   (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
         '(:key ?\C-a) '(:key ?t) (emacsvox-eat-test--gnu-message "13:08:03 Jan  2 PRIVATE 1.0 2.0 3.0")
         '(:wait 100) '(:speech "13:08:03") '(:icons time)
         '(:key ?\C-a) '(:key ?>) (emacsvox-eat-test--gnu-message "Copybuffer written to \"PRIVATE\".")
         '(:wait 110) '(:speech "Exchange file written")
         '(:key ?\C-a) '(:key ?H) (emacsvox-eat-test--gnu-message "Appending to logfile \"PRIVATE\".")
         '(:wait 110) '(:speech "Logging on")
         '(:key ?\C-a) '(:key ?H) (emacsvox-eat-test--gnu-message "Logfile \"PRIVATE\" closed.")
         '(:wait 110) '(:speech "Logging off")
         '(:key ?\C-a) '(:key ?*) (emacsvox-eat-test--gnu-caption)
         "\e[Hterm-type   size         user interface      window\r\n----------\r\n"
         "\e[7m eat-trueco  60x6        PRIVATE@/dev/pts/5   0(editor)\e[m"
         "\e[5;1H[Press Space to refresh; Return to end.]\e[3;1H"
         '(:wait 100) '(:speech "Displays. Display 1, 60 columns, 6 rows. Space to refresh, Return to close.")
         '(:key ?\r) (concat "\e[2J" (emacsvox-eat-test--gnu-caption))
         '(:wait 100) '(:speech "Displays closed"))))

(ert-deftest emacsvox-eat-gnu-screen-escape-and-lock-delay ()
  "Wait for Escape decoding. Fold a quick lock round trip into one request."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key escape) '(:wait 300) '(:speech)
           (emacsvox-eat-test--gnu-message "Copy mode - Column 7 Line 1(+1024) (60,5)")
           '(:wait 110) '(:speech "Copy mode. Row 1, column 7")
           '(:key ?q) (emacsvox-eat-test--gnu-message "Copy mode aborted")
           '(:wait 110) '(:speech "Copy mode cancelled")
           '(:key ?\C-a) bar '(:wait 120) '(:speech) '(:key ?x)
           "\e[?1049l" '(:wait 10) (concat "\e[?1049h" bar)
           '(:wait 100) '(:speech "Lock requested")))))

(ert-deftest emacsvox-eat-gnu-screen-blank-regions ()
  "Follow empty regions after the last numbered window leaves the display."
  (let* ((blank (concat "\e[2J\e[12;1H\e[7m" (format "%-41s" "  --") "\e[m\e[H"))
         (two (concat blank "\e[6;1H\e[7m" (format "%-41s" "  --") "\e[m\e[H")))
    (emacsvox-eat-test--replay
     41 12
     (list (concat "\e[?1049h" (string-replace "1 shell" "--     "
                                               (emacsvox-eat-test--pane 'screen-h '("host$ ") "")))
           '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?X) blank '(:wait 100) '(:speech "Region removed. Empty region")
           #'emacsvox-eat-describe-layout '(:speech "GNU Screen. One region, empty.")
           '(:key ?\C-a) '(:key ?S) two '(:wait 100) '(:speech "Split, top region")
           #'emacsvox-eat-describe-layout
           '(:speech "GNU Screen. 2 regions. Top region, empty, selected. Bottom region, empty.")
           '(:key ?\C-a) '(:key ?\t) "\e[7;1H" '(:wait 100) '(:speech "Bottom region, empty")
           '(:key ?\C-a) '(:key ?Q) blank '(:wait 100) '(:speech "One region. Empty region")
           '(:key ?\C-a) '(:key ?X) '(:wait 120) '(:speech "Only one region")
           '(:key ?\C-a) '(:key ?c) (string-replace "  --    " "  1 work" blank)
           '(:wait 100) '(:speech "Window 1, work")))))

(ert-deftest emacsvox-eat-gnu-screen-split-in-one-column ()
  "Follow a T-shaped split without including the full-height neighbour."
  (let* ((start (concat "\e[?1049h\e[HPRIVATE\e[1;22Hwork$ "
                        (mapconcat (lambda (i) (format "\e[%d;21H\e[7m \e[m" i)) (number-sequence 1 11) "")
                        "\e[12;1H\e[7m" (format "%-21s%-20s" "   0 shell" "   1 build") "\e[m\e[1;28H"))
         (cut (concat "\e[6;22H\e[7m" (format "%-20s" "   1 build")
                      "\e[12;22H" (format "%-20s" "  --") "\e[m\e[1;28H")))
    (emacsvox-eat-test--replay
     41 12
     (list start '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?S) cut '(:wait 100) '(:speech "Split, top right region")
           (lambda ()
             (let* ((locations (emacsvox-terminal--window-locations
                                emacsvox-terminal--screen-snapshot emacsvox-terminal--outer-screen 'layout))
                    (regions (nth 5 (car locations))))
               (should (equal (mapcar #'car regions) '((0 0 11 20) (0 21 5 41) (6 21 11 41))))
               (should (equal (string-trim (emacsvox-terminal--active-review-text)) "work$"))))
           '(:key ?\C-a) '(:key ?\t) "\e[7;22H" '(:wait 110) '(:speech "Bottom right region, empty")
           '(:key ?\C-a) '(:key ?c) (concat "\e[12;22H\e[7m" (format "%-20s" "   2 editor") "\e[m\e[7;22H")
           '(:wait 100) '(:speech "Window 2, editor, bottom right region")))
    ;; With the other column empty, only part of a row above the two
    ;; empty captions still identifies the visible window.
    (emacsvox-eat-test--replay
     41 12
     (list (string-replace "PRIVATE" "       " (string-replace "0 shell" "--     " start))
           '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?S) cut '(:wait 100) '(:speech "Split, top right region")
           '(:key ?\C-a) '(:key ?\t) "\e[7;22H" '(:wait 110) '(:speech "Bottom right region, empty")
           '(:key ?\C-a) '(:key ?\t) "\e[H" '(:wait 110) '(:speech "Left region, empty")
           '(:key ?\C-a) '(:key ?\t) "\e[1;28H" '(:wait 110) '(:speech "Window 1, build, top right region")))))

(ert-deftest emacsvox-eat-gnu-screen-hardstatus ()
  "Follow a delayed status in the terminal title without reading unrelated titles."
  (let ((bar (emacsvox-eat-test--gnu-caption)))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" bar) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?n) "\e]2;No other window.\e\\" '(:wait 110)
           '(:speech "No other window.") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?9) '(:wait 840) '(:speech) "\e]2;0* shell\e\\"
           '(:wait 110) '(:speech "Window 9 not selected. Current window 0, shell") '(:icons warn-user)
           '(:key ?\C-a) '(:key ?\[) "\e]2;Copy mode - Column 7 Line 1(+100) (60,5)\e\\"
           '(:wait 110) '(:speech "Copy mode. Row 1, column 7")
           '(:key down) "\e[2;1Hsecond" '(:wait 110) '(:speech "second")
           '(:key ?\s) '(:wait 750) '(:speech) "\e]2;First mark set - Column 7 Line 2\e\\"
           '(:wait 110) '(:speech "First mark set. Row 2, column 7")
           '(:key ?q) "\e]2;Copy mode aborted\e\\" '(:wait 120) '(:speech "Copy mode cancelled")
           '(:key ?\C-a) '(:key ?c) '(:wait 790) '(:speech)
           (emacsvox-eat-test--gnu-caption "   1 build") '(:wait 120) '(:speech "Window 1, build")
           '(:key ?\C-a) '(:key ?f) "\e]2;This is window 5 (PRIVATE).\e\\" '(:wait 110)
           '(:speech "Flow control requested") "\e]2;PRIVATE\e\\" '(:wait 120) '(:speech)
           '(:key ?\C-a) '(:key ?H) "\e]2;Appending to logfile \"PRIVATE\".\e\\"
           '(:wait 110) '(:speech "Logging on")))))

(ert-deftest emacsvox-eat-gnu-screen-narrow-region ()
  "A width error is not a question. The display list can end in a plain dollar sign."
  (emacsvox-eat-test--replay
   47 8
   (list (concat "\e[?1049h\e[H"
                 (mapconcat (lambda (i) (format "\e[%d;24H\e[7m \e[m" i)) (number-sequence 1 7) "")
                 "\e[8;1H\e[7m" (format "%-24s%-23s" "   0 shell" "  --") "\e[m\e[H")
         '(:wait 100) '(:speech)
         '(:key ?\C-a) '(:key ?k) "\e[8;1H\e[7mWidth 7 chars too small\e[m  \b\b"
         '(:wait 100) '(:speech "Region too narrow by 7 columns") '(:icons warn-user)
         '(:key ?\C-a) '(:key ?*)
         (concat "\e[8;1H\e[7m" (format "%-24s%-23s" "   0 shell" "  --") "\e[m"
                 "\e[Hterm-type   size      $\e[2;1H---------- ------- ---$"
                 "\e[3;1H\e[7m eat-trueco  47x8     \e[m$\e[7;1H[Press Space to refres\e[3;1H")
         '(:wait 100) '(:speech "Displays. Display 1, 47 columns, 8 rows. Space to refresh, Return to close."))))

(ert-deftest emacsvox-eat-gnu-screen-question-evidence ()
  "An incomplete or hidden row cannot invite a destructive answer."
  (dolist (line '("\e[7mReally kill this window [y" "Really kill this window [y/n]"
                  "\e[7;48;2;12;24;36;8mReally kill this window [y/n]" "\e[7mReally quit and kill all your windows [y/n]"))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) '(:key ?k) (concat "\e[5;1H" line "\e[m")
           '(:wait 110) '(:speech "Window confirmation requested") '(:icons)
           '(:sent "\C-ak")))))

(ert-deftest emacsvox-eat-gnu-screen-edit-and-output ()
  "Keep prompt speech and field echo independent in Screen."
  (dolist (output '(nil t))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           (lambda () (setq emacsvox-terminal--alternate-screen-output output
                            emacsvox-terminal--alternate-screen-editing (not output)))
           '(:key ?\C-a) '(:key ?A) "\e[5;1H\e[7mSet window's title to: notes" '(:wait 110)
           (if output '(:speech "Window title, notes") '(:speech))
           #'emacsvox-eat-speak-active-area '(:speech "Window title, notes")
           '(:key left) "\b" '(:wait 110) (if output '(:speech) '(:speech ?s))
           '(:key ?x) "xs\b" '(:wait 110) (if output '(:speech) '(:speech ?x))
           '(:key ?\C-g) "\e[m" (emacsvox-eat-test--gnu-caption) '(:wait 100)
           (if output '(:speech "Cancelled") '(:speech))))))

(ert-deftest emacsvox-eat-gnu-screen-exit ()
  "Keep detach and suspension speech free of command arguments."
  (dolist (example '((?d "[detached from 101.PRIVATE]" "Screen detached")
                     (?z "[1]+  Stopped  screen -S PRIVATE" "Screen suspended")))
    (emacsvox-eat-test--replay
     60 6
     (list (concat "\e[?1049h" (emacsvox-eat-test--gnu-caption)) '(:wait 100) '(:speech)
           '(:key ?\C-a) (list :key (car example))
           (concat "\e[?1049l" (cadr example) "\r\nwork$ ") '(:wait 110)
           (list :speech (nth 2 example)) '(:icons close-object)))))

(ert-deftest emacsvox-eat-screen-empty-region ()
  "An empty Screen region has a position and cannot read its neighbour."
  (dolist (vertical '(nil t))
    (let* ((split (emacsvox-eat-test--pane (if vertical 'screen-v 'screen-h) '("host$ ") "private"))
           (empty (string-replace "1 shell" "--     " split))
           (move (if vertical "\e[1;22H" "\e[7;1H")))
      (emacsvox-eat-test--replay
       41 (if vertical 6 12)
       (list (concat "\e[?1049h" empty) '(:wait 100) '(:speech)
             '(:key ?\C-a) '(:key ?\t) move '(:wait 100)
             (list :speech (if vertical "Right region, empty" "Bottom region, empty"))
             '(:key ?\C-a) '(:key ?1) (concat split move) '(:wait 100)
             (list :speech (if vertical "Window 1, shell, right region" "Window 1, shell, bottom region"))
             '(:sent "\C-a\t\C-a1"))))))

(ert-deftest emacsvox-eat-screen-nested-window-name ()
  "Announce the level that changed when Screen is running in tmux."
  (emacsvox-eat-test--replay
   40 7
   (list (concat "\e[?1049h\e[6;1H" (emacsvox-eat-test--status-row "0 old")
                 "\e[7;1H[outer] 0:ssh*\e[Hhost$ ")
         '(:wait 100) '(:speech) '(:key ?\C-a) '(:key ?n)
         (concat "\e[6;1H" (emacsvox-eat-test--status-row "2 build") "\e[1;7H")
         '(:wait 100) '(:speech "Screen. Window 2, build")
         '(:key ?\C-b) '(:key ?p) "\e[7;1H[outer] 3:shell*\e[1;7H"
         '(:wait 100) '(:speech "tmux. Window 3, shell") '(:sent "\C-an\C-bp"))))

(ert-deftest emacsvox-eat-tmux-top-bar-and-mixed-splits ()
  "A partial horizontal divider inside a column uses terminal coordinates."
  (emacsvox-eat-test--replay
   41 8
   (list (lambda () (setq emacsvox-eat-verbosity 'terse
                          emacsvox-terminal--alternate-screen-editing nil))
         (concat "\e[?1049h[0] 0:bash*"
                 (cl-loop for row from 2 to 8 concat (format "\e[%d;21H│" row))
                 "\e[2;1Hhost$ \e[2;22Hother$ \e[2;7H")
         '(:wait 100) '(:speech)
         '(:key ?\C-b) '(:key ?\") (concat "\e[5;1H" (make-string 20 ?─) "┤\e[6;1Hhost$ ")
         '(:wait 100) '(:speech "Split, bottom left pane")
         '(:key ?\C-b) '(:key ?o) "\e[2;29H" '(:wait 100) '(:speech "Right pane, bash")
         #'emacsvox-eat-describe-layout
         '(:speech "tmux window 0, bash. 3 panes. Top left pane. Right pane, selected. Bottom left pane.")
         '(:key ?\C-b) '(:key ?o) "\e[2;7H" '(:wait 100) '(:speech "Top left pane, bash")
         (lambda () (emacsvox-eat-describe-layout t))
         '(:speech "tmux window 0, bash. 3 panes. Top left pane, selected, rows 2 through 4, columns 1 through 20. Right pane, rows 2 through 8, columns 22 through 41. Bottom left pane, rows 6 through 8, columns 1 through 20.")
         (lambda ()
           (let ((description (emacsvox-terminal--explain-view)))
             (should (string-match-p "tmux window 0, top left pane" description))
             (should (string-match-p "tmux position" description))))
         '(:sent "\C-b\"\C-bo\C-bo"))))

(provide 'emacsvox-terminal-gnu-screen-tests)
;;; emacsvox-terminal-gnu-screen-tests.el ends here
