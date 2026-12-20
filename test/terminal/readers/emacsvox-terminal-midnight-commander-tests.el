;;; emacsvox-terminal-midnight-commander-tests.el --- File manager speech in EAT  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(defun emacsvox-eat-test--mc-row (file size active marked)
  "Draw FILE and SIZE using ACTIVE and MARKED colours on a single panel."
  (concat "│" (if active "\e[30;46m" "\e[37;44m")
          (if marked "\e[33m" "")
          (format "%-16s│%7s│%12s" file size "May 10 11:04")
          "\e[37;44m│"))

(defun emacsvox-eat-test--mc-panels (which &optional marked)
  "Show two panels with WHICH selected. MARKED means the left alpha is tagged."
  (let* ((bar (make-string 37 ?─))
         (heading "│.n    Name      │ Size  │Modify time │")
         (divider (concat "├" bar "┤")))
    (list
     "  Left     File     Command     Options     Right"
     (concat "┌<─ ~/one " (make-string 23 ?─) ".[^]>┐"
             "┌<─ ~/two " (make-string 23 ?─) ".[^]>┐")
     (concat heading heading)
     (concat (emacsvox-eat-test--mc-row "/.." "UP--DIR" (eq which 'parent) nil)
             (emacsvox-eat-test--mc-row "/.." "UP--DIR" nil nil))
     (concat (emacsvox-eat-test--mc-row " alpha" "125" (memq which '(left both)) marked)
             (emacsvox-eat-test--mc-row " alpha" "125" (memq which '(right both)) nil))
     (concat (emacsvox-eat-test--mc-row "/ideas" "SUB-DIR" (eq which 'directory) nil)
             (emacsvox-eat-test--mc-row "@alias" "4" (eq which 'link) nil))
     (concat (if marked (concat "├───\e[33m 125 B in 1 file \e[37m" (make-string 17 ?─) "┤") divider)
             divider)
     (concat "│" (make-string 37 ?\s) "││-> memo" (make-string 30 ?\s) "│")
     (concat "└" bar "┘└" bar "┘")
     "GNU Midnight Commander" "$ "
     " 1Help   2Menu   3View   4Edit   5Copy   6RenMov 7Mkdir  8Delete 9PullDn10Quit")))

(defun emacsvox-eat-test--mc-draw (rows &optional row column)
  "Paint ROWS with the cursor at zero-based ROW and COLUMN."
  (concat "\e[H\e[37;44m" (mapconcat (lambda (line) (concat "\e[2K" line)) rows "\r\n")
          "\e[m" (format "\e[%d;%dH" (1+ (or row 10)) (1+ (or column 2)))))

(defun emacsvox-eat-test--mc-start (&optional status)
  "Open two file panels, optionally inside a multiplexer with STATUS."
  (list (concat (when status
                  (concat "\e[?1049h\e[13;1H" (if (string-prefix-p "[" status) status
                                               (concat "\e[7m" (format "%-80s" status) "\e[m"))
                          "\e[H"))
                "host$ mc")
        '(:wait 100) (if status '(:speech) '(:speech "host$ mc"))
        '(:key 13)
        (concat (unless status "\r\n\e[?1049h")
                (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'parent)))
        '(:wait 130) '(:speech "Left panel, ~/one, Parent directory, modified May 10 11:04")))

(ert-deftest emacsvox-eat-mc-panels-and-details ()
  "Switch panels without losing an equal name. Keep the link target for review."
  (dolist (status '(nil "[0] 0:work*" "  0 work"))
    (ert-info ((format "Status %S" status))
      (emacsvox-eat-test--replay
       80 (if status 13 12)
       (append (emacsvox-eat-test--mc-start status)
               (list '(:key down) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left))
                     '(:wait 110) '(:speech "alpha, file, 125 bytes, modified May 10 11:04")
                     '(:key 9) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'right))
                     '(:wait 110) '(:speech "Right panel, ~/two, alpha, file, 125 bytes, modified May 10 11:04")
                     '(:key down) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'link))
                     '(:wait 110) '(:speech "alias, link, 4 bytes, modified May 10 11:04")
                     #'emacsvox-eat-speak-active-area
                     '(:speech "Right panel, ~/two, alias, link, 4 bytes, modified May 10 11:04, points to memo")
                     '(:sent "\r\e[B\t\e[B")))))))

(ert-deftest emacsvox-eat-mc-abbreviated-names ()
  "Use the longer visible name, then distinguish identical abbreviations by row."
  (cl-labels ((show (row detail)
                (let ((rows (emacsvox-eat-test--mc-panels nil)))
                  (dolist (i '(4 5))
                    (setf (nth i rows)
                          (concat (emacsvox-eat-test--mc-row " Budget ~est.ods" "12" (= row i) nil)
                                  (emacsvox-eat-test--mc-row " other" "8" nil nil))))
                  (setf (nth 7 rows) (format "│%-37s││%-37s│" detail " other"))
                  (emacsvox-eat-test--mc-draw rows))))
    (let ((clipped " Budget estimates 2~details x est.ods")
          (data ", file, 12 bytes, modified May 10 11:04"))
      (emacsvox-eat-test--replay
       80 12
       (append (emacsvox-eat-test--mc-start)
               (list '(:key down) (show 4 " Budget estimates 2024 est.ods")
                     '(:wait 110) (list :speech (concat "Budget estimates 2024 est.ods" data))
                     '(:key down) (show 5 " Budget estimates 2025 est.ods")
                     '(:wait 110) (list :speech (concat "Budget estimates 2025 est.ods" data))
                     #'emacsvox-eat-speak-active-area
                     (list :speech (concat "Left panel, ~/one, Budget estimates 2025 est.ods" data))
                     '(:key up) (show 4 clipped)
                     '(:wait 110) (list :speech (concat (substring clipped 1) ", panel row 2" data))
                     '(:key down) (show 5 clipped)
                     '(:wait 110) (list :speech (concat (substring clipped 1) ", panel row 3" data))
                     '(:key up) (show 4 " Different file from a stale redraw")
                     '(:wait 110) (list :speech (concat "Budget ~est.ods, panel row 2" data))))))))

(ert-deftest emacsvox-eat-mc-subshell ()
  "Recognise panel switches with a subshell prompt, including unknown prompts."
  (let ((emacsvox-character-echo t)
        (left (emacsvox-eat-test--mc-panels 'left))
        (right (emacsvox-eat-test--mc-panels 'right)))
    (setf (nth 10 left) "lab$ " (nth 10 right) "⚡ ")
    (emacsvox-eat-test--replay
     80 12
     (append (emacsvox-eat-test--mc-start)
             (list '(:key down) (emacsvox-eat-test--mc-draw left 10 5)
                   '(:wait 110) '(:speech "alpha, file, 125 bytes, modified May 10 11:04")
                   '(:key ?x) "x" '(:wait 110) '(:speech ?x)
                   #'emacsvox-eat-speak-active-area
                   '(:speech "Left panel, ~/one, alpha, file, 125 bytes, modified May 10 11:04, Command x")
                   '(:key 127) "\b \b" '(:wait 110) '(:speech deletion ?x)
                   '(:key 9) (emacsvox-eat-test--mc-draw right 10 3)
                   '(:wait 110) '(:speech "Right panel, ~/two, alpha, file, 125 bytes, modified May 10 11:04"))))))

(ert-deftest emacsvox-eat-mc-mark-and-return ()
  "Confirm a mark from the count and read the entry reached after Insert."
  (emacsvox-eat-test--replay
   80 12
   (append (emacsvox-eat-test--mc-start)
           (list '(:key down) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left))
                 '(:wait 110) '(:speech "alpha, file, 125 bytes, modified May 10 11:04")
                 '(:key insert) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'directory t))
                 '(:wait 110) '(:speech "Marked alpha. ideas, directory, modified May 10 11:04")
                 '(:key up) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left t))
                 '(:wait 110) '(:speech "alpha, file, marked, 125 bytes, modified May 10 11:04")
                 '(:key insert) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'directory))
                 '(:wait 110) '(:speech "Unmarked alpha. ideas, directory, modified May 10 11:04")))))

(ert-deftest emacsvox-eat-mc-unconfirmed-file ()
  "Leave an unchanged, ambiguous or obscured selection quiet."
  (let ((rows (emacsvox-eat-test--mc-panels 'left)))
    (emacsvox-eat-test--replay
     80 12
     (append (emacsvox-eat-test--mc-start)
             (list '(:key down) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'both))
                   '(:wait 120) '(:speech)
                   (emacsvox-eat-test--mc-draw rows) '(:wait 110)
                   '(:speech "alpha, file, 125 bytes, modified May 10 11:04")
                   '(:key down) (emacsvox-eat-test--mc-draw rows) '(:wait 120) '(:speech)
                   '(:key f5) (emacsvox-eat-test--mc-draw rows 8 33) '(:wait 110) '(:speech)
                   '(:wait 3000) '(:speech))))))

(defun emacsvox-eat-test--mc-box (title lines row column &optional background)
  "Draw TITLE and LINES over BACKGROUND with focus at interior ROW and COLUMN."
  (let ((n (- 38 (string-width title))) (y 2))
    (concat
     (emacsvox-eat-test--mc-draw (or background (emacsvox-eat-test--mc-panels 'left)))
     (format "\e[2;19H┌%s %s %s┐" (make-string (/ n 2) ?─) title (make-string (- n (/ n 2)) ?─))
     (mapconcat (lambda (line)
                  (concat (format "\e[%d;19H" (cl-incf y))
                          (if line (format "│%-40s│" line)
                            (concat "├" (make-string 40 ?─) "┤"))))
                lines "")
     (format "\e[%d;19H└%s┘\e[%d;%dH" (1+ y) (make-string 40 ?─) (+ 3 row) (+ 20 column)))))

(ert-deftest emacsvox-eat-mc-confirmation ()
  "Read the whole question, follow buttons and recover the file on cancellation."
  (dolist (status '(nil "[0] 0:work*" "  0 work"))
    (emacsvox-eat-test--replay
     80 (if status 13 12)
     (append (emacsvox-eat-test--mc-start status)
             (list '(:key down) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left))
                   '(:wait 110) '(:speech "alpha, file, 125 bytes, modified May 10 11:04")
                   '(:key f8)
                   (emacsvox-eat-test--mc-box "Delete" '("  Delete file" "  \"alpha\"?" nil "  [ Yes ]  [ No ]") 3 4)
                   '(:wait 110) '(:speech "Delete file \"alpha\"?\nYes button")
                   '(:key right) "\e[6;33H" '(:wait 110) '(:speech "No button")
                   #'emacsvox-eat-speak-active-area '(:speech "Delete file \"alpha\"?\nNo button")
                   '(:key 7) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left))
                   '(:wait 110) '(:speech "Left panel, ~/one, alpha, file, 125 bytes, modified May 10 11:04"))))))

(ert-deftest emacsvox-eat-mc-file-operation ()
  "Read the destination and distinguish adjacent options, state and buttons."
  (emacsvox-eat-test--replay
   80 12
   (append (emacsvox-eat-test--mc-start)
           (list '(:key f5)
                 (emacsvox-eat-test--mc-box "Copy" '(" Copy files with mask:" " *" " to:" " ~/two/" nil
                                         " [ ] Links        [x] Preserve" " [< OK >] [ Cancel ]") 3 7)
                 '(:wait 110) '(:speech "Copy files with mask: *\nto: ~/two/")
                 '(:key 9) "\e[8;22H" '(:wait 110) '(:speech "Links, unchecked")
                 '(:key 32) "x\b" '(:wait 110) '(:speech "Links, checked")
                 '(:key 9) "\e[8;39H" '(:wait 110) '(:speech "Preserve, checked")
                 '(:key 9) "\e[9;24H" '(:wait 110) '(:speech "OK button")
                 '(:key 9) "\e[9;32H" '(:wait 110) '(:speech "Cancel button")))))

(ert-deftest emacsvox-eat-mc-visible-field ()
  "Review the visible name and use normal input feedback within the field."
  (let ((emacsvox-character-echo t) (emacsvox-word-echo nil))
    (emacsvox-eat-test--replay
     80 12
     (append (emacsvox-eat-test--mc-start)
             (list '(:key f7)
                   (emacsvox-eat-test--mc-box "Create a new Directory"
                              '(" Enter directory name:" " alpha" nil " [< OK >] [ Cancel ]") 1 6)
                   '(:wait 110) '(:speech "Create a new Directory\nEnter directory name: alpha")
                   '(:key left) "\b" '(:wait 110) '(:speech ?a)
                   '(:key right) "\e[C" '(:wait 110) '(:speech "End of field")
                   '(:key ?x) "x" '(:wait 110) '(:speech ?x)
                   #'emacsvox-eat-speak-active-area
                   '(:speech "Create a new Directory\nEnter directory name: alphax")
                   '(:key 127) "\b \b" '(:wait 110) '(:speech deletion ?x))))))

(ert-deftest emacsvox-eat-mc-replace-field ()
  "Typing over a default name requires a complete matching echo in the same field."
  (dolist (reply '("x" "z" "xtra"))
    (let ((emacsvox-character-echo t) (emacsvox-word-echo nil))
      (emacsvox-eat-test--replay
       80 12
       (append (emacsvox-eat-test--mc-start)
               (list '(:key f7)
                     (emacsvox-eat-test--mc-box "Directory" '(" Name:" " alpha" nil " [< OK >] [ Cancel ]") 1 6)
                     '(:wait 110) '(:speech "Directory\nName: alpha")
                     '(:key ?x)
                     (emacsvox-eat-test--mc-box "Directory" (list " Name:" (concat " " reply)
                                                  nil " [< OK >] [ Cancel ]") 1 (1+ (length reply)))
                     '(:wait 110) (if (equal reply "x") '(:speech ?x) '(:speech))))))))

(defun emacsvox-eat-test--mc-menu (selection)
  "Draw the File menu with SELECTION highlighted above the active panel."
  (let ((rows (emacsvox-eat-test--mc-panels 'parent)))
    (setcar rows "  Left    \e[37;40m File \e[37;44m    Command     Options     Right")
    (concat
     (emacsvox-eat-test--mc-draw rows)
     (when selection
       (concat "\e[2;10H┌────────────────┐"
               "\e[3;10H│" (if (memq selection '(first both)) "\e[37;40m" "\e[37;46m")
               " View      F3   \e[m│"
               "\e[4;10H│" (if (memq selection '(second both)) "\e[37;40m" "\e[37;46m")
               " Copy      F5   \e[m│"
               "\e[5;10H└────────────────┘\e[11;3H")))))

(ert-deftest emacsvox-eat-mc-menu ()
  "Follow the highlight while the cursor stays in the command field."
  (emacsvox-eat-test--replay
   80 12
   (append (emacsvox-eat-test--mc-start)
           (list '(:key f9) (emacsvox-eat-test--mc-menu nil) '(:wait 110) '(:speech "File menu")
                 '(:key down) (emacsvox-eat-test--mc-menu 'first) '(:wait 110) '(:speech "View, F3")
                 '(:key down) (emacsvox-eat-test--mc-menu 'both) '(:wait 110) '(:speech)
                 (emacsvox-eat-test--mc-menu 'second) '(:wait 110) '(:speech "Copy, F5")
                 #'emacsvox-eat-speak-active-area '(:speech "File menu, Copy, F5")
                 '(:key f10) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'parent))
                 '(:wait 110) '(:speech "Left panel, ~/one, Parent directory, modified May 10 11:04")))))

(ert-deftest emacsvox-eat-mc-short-pane-menu ()
  "Follow a menu that reaches the last row of a pane and covers part of the key bar."
  (let ((tail (concat (mapconcat (lambda (row) (format "\e[%d;10H│ Other          │" row))
                                 (number-sequence 5 11) "")
                      "\e[12;10H│ Unselect group │\e[11;3H")))
    (emacsvox-eat-test--replay
     80 13
     (append (emacsvox-eat-test--mc-start "[0] 0:work*")
             (list '(:key f9) (emacsvox-eat-test--mc-menu nil) '(:wait 110) '(:speech "File menu")
                   '(:key down) (emacsvox-eat-test--mc-menu 'first) tail
                   '(:wait 110) '(:speech "View, F3")
                   '(:key down) (emacsvox-eat-test--mc-menu 'second) tail
                   "\e[8;10H \e[11;3H" '(:wait 110) '(:speech)
                   "\e[8;10H│\e[11;3H" '(:wait 110) '(:speech "Copy, F5")
                   #'emacsvox-eat-speak-active-area '(:speech "File menu, Copy, F5"))))))

(ert-deftest emacsvox-eat-mc-user-menu ()
  "Follow a list highlight away from the parked cursor in the User menu."
  (let* ((lines '(" a       Alphabet" " b       Books" " c       Calendar"))
         (menu (emacsvox-eat-test--mc-box "User menu" lines 2 39)))
    (emacsvox-eat-test--replay
     80 12
     (append (emacsvox-eat-test--mc-start)
             (list '(:key f2) menu
                   (format "\e[3;21H\e[30;46m%-38s\e[m\e[5;59H" "a       Alphabet")
                   '(:wait 110) '(:speech "User menu, a, Alphabet")
                   '(:key down) menu
                   ;; In a short pane the box can obscure part of the key bar.
                   (format "\e[4;21H\e[30;46m%-38s\e[m" "b       Books")
                   "\e[3;60H*\e[5;60Hv\e[12;1H\e[2K 1Help   2Me           10Quit\e[5;61H"
                   '(:wait 110) '(:speech "b, Books")
                   #'emacsvox-eat-speak-active-area '(:speech "User menu, b, Books")
                   '(:key 7) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'parent))
                   '(:wait 110) '(:speech "Left panel, ~/one, Parent directory, modified May 10 11:04"))))))

(defun emacsvox-eat-test--mc-page (body &optional empty)
  "Pad BODY to ten file rows and add the viewer controls, optionally for an EMPTY file."
  (append (list (concat "/tmp/example     " (if empty "0/0    100%" "100/200    50%")))
          body (make-list (- 10 (length body)) "")
          '(" 1Help   2UnWrap 3Quit   4Hex   5Goto   6       7Search 8Raw    9Format10Quit")))

(ert-deftest emacsvox-eat-mc-viewer ()
  "Read every file row, follow single-line motion and omit the surrounding controls."
  (let* ((page '("one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten"))
         (first (emacsvox-eat-test--mc-page page))
         (next (emacsvox-eat-test--mc-page (append (cdr page) '("eleven"))))
         (end (emacsvox-eat-test--mc-page '("rest" "" "last"))))
    (dolist (status '(nil "[0] 0:work*" "  0 work"))
      (emacsvox-eat-test--replay
       80 (if status 13 12)
       (append (emacsvox-eat-test--mc-start status)
               (list '(:key down) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left))
                     '(:wait 110) '(:speech "alpha, file, 125 bytes, modified May 10 11:04")
                     ;; Semi-character mode leaves unquoted F3 to Emacs.
                     (lambda () (execute-kbd-macro (kbd "C-q <f3>")))
                     '(:sent "\r\e[B\eOR")
                     (emacsvox-eat-test--mc-draw first 11 79) '(:wait 110)
                     '(:speech "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten")
                     '(:key down) (emacsvox-eat-test--mc-draw next 0 79) '(:wait 110) '(:speech "eleven")
                     '(:key up) (emacsvox-eat-test--mc-draw first 0 79) '(:wait 110) '(:speech "one")
                     '(:key 13) (emacsvox-eat-test--mc-draw next 0 79) '(:wait 110) '(:speech "eleven")
                     '(:key next) (emacsvox-eat-test--mc-draw end 0 79) '(:wait 110) '(:speech "rest\n\nlast")
                     '(:key prior) (emacsvox-eat-test--mc-draw first 0 79) '(:wait 110)
                     '(:speech "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten")
                     '(:key 32) (emacsvox-eat-test--mc-draw end 0 79) '(:wait 110) '(:speech "rest\n\nlast")
                     '(:key 32) (emacsvox-eat-test--mc-draw end 0 79) '(:wait 110) '(:speech)
                     #'emacsvox-eat-speak-active-area '(:speech "rest\n\nlast")
                     '(:key f3) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'left))
                     '(:wait 110) '(:speech "Left panel, ~/one, alpha, file, 125 bytes, modified May 10 11:04")))))))

(ert-deftest emacsvox-eat-mc-viewer-search ()
  "Keep the viewer behind the question silent until the question closes."
  (let ((page (emacsvox-eat-test--mc-page '("First" "Second"))))
    (emacsvox-eat-test--replay
     80 12
     (append (list #'eat-char-mode) (emacsvox-eat-test--mc-start)
             (list (lambda () (execute-kbd-macro (kbd "<f3>")))
                   '(:sent "\r\eOR")
                   (emacsvox-eat-test--mc-draw page 11 79) '(:wait 110) '(:speech "First\nSecond")
                   (lambda () (execute-kbd-macro (kbd "<f7>")))
                   '(:sent "\e[18~")
                   (emacsvox-eat-test--mc-box "Search" '(" Enter search string:" "" nil
                                          " (*) Normal" " ( ) Regular expression" nil
                                          " [< OK >] [ Cancel ]") 1 1 page)
                   '(:wait 110) '(:speech "Search\nEnter search string: blank")
                   "\e[4;21Habc\e[4;56H[^]\e[4;24H" '(:wait 110) '(:speech)
                   #'emacsvox-eat-speak-active-area '(:speech "Search\nEnter search string: abc")
                   '(:key 9) "\e[6;22H" '(:wait 110) '(:speech "Normal, selected")
                   '(:key down) "\e[7;22H" '(:wait 110) '(:speech "Regular expression, unselected")
                   '(:key 32) "*\b" '(:wait 110) '(:speech "Regular expression, selected")
                   '(:key 7) (emacsvox-eat-test--mc-draw page 0 79) '(:wait 110) '(:speech "First\nSecond")
                   '(:key f3) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'parent))
                   '(:wait 110) '(:speech "Left panel, ~/one, Parent directory, modified May 10 11:04")
                   '(:key f3) (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-page nil t) 11 79)
                   '(:wait 110) '(:speech "Empty file"))))))

(ert-deftest emacsvox-eat-mc-quit-after-pane-switch ()
  "Recover a visible caller after re-entry without speaking the intervening output."
  (dolist (command '("host$ mc one two" "host$ mcedit" "other$ mc" "host$ mc\r\nhost$ other"))
    (ert-info ((format "Command %s" command))
      (emacsvox-eat-test--replay
       80 13
       (list "\e[?1049h\e[13;1H[0] 0:work*\e[Hhost$ " '(:wait 110) '(:speech)
             (emacsvox-eat-test--mc-draw (emacsvox-eat-test--mc-panels 'parent))
             '(:wait 150) '(:speech "Left panel, ~/one, Parent directory, modified May 10 11:04")
             (lambda () (should-not (plist-get (plist-get emacsvox-terminal--screen-snapshot :activity) :parent)))
             '(:key f10)
             (concat "\e[H\e[2J" command "\r\nPRIVATE\r\n\r\nhost$ "
                     "\e[13;1H[0] 0:work*" (if (string-match-p "\n" command) "\e[5;7H" "\e[4;7H"))
             '(:wait 150) (if (equal command "host$ mc one two") '(:speech "host$ ") '(:speech))
             '(:wait 1000) '(:speech))))))

(provide 'emacsvox-terminal-midnight-commander-tests)
;;; emacsvox-terminal-midnight-commander-tests.el ends here
