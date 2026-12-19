;;; emacsvox-eat-mc-tests.el --- File manager speech in EAT  -*- lexical-binding: t; -*-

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

(provide 'emacsvox-eat-mc-tests)
;;; emacsvox-eat-mc-tests.el ends here
