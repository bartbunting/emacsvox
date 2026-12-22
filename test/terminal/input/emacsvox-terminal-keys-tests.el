;;; emacsvox-terminal-keys-tests.el --- Interpret terminal keys  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-keys)

(ert-deftest emacsvox-eat-keys-actions ()
  "Return and deletion events carry no motion or typed content."
  (dolist (group '((submit 10 13 linefeed return)
                   (backspace 127 backspace C-backspace)
                   (backward-kill ?\C-w ?\C-u ?\M-\d M-backspace)
                   (delete-or-eof ?\C-d)
                   (delete delete deletechar C-delete M-deletechar)
                   (kill 11 ?\C-k ?\M-d)))
    (dolist (event (cdr group))
      (ert-info ((format "Event %S" event))
        (should (equal (emacsvox-terminal--key-intent event 1)
                       (list (car group) nil nil nil))))))
  (dolist (event '(nil 8 escape ?x ?i ?j))
    (should-not (emacsvox-terminal--key-intent event 1))))

(ert-deftest emacsvox-eat-keys-navigation ()
  "Distinguish single arrows, history, words and Tab completion."
  (dolist (case '((up up arrow) (prior up) (16 up history)
                  (down down arrow) (next down) (14 down history)
                  (left left arrow) (home left) (2 left)
                  (right right arrow) (end right) (6 right)
                  (9 forward nil t) (tab forward nil t)
                  (backtab backward) (iso-lefttab backward)
                  (?\M-b backward word) (?\M-f forward word)
                  (M-left backward word) (C-right forward word)))
    (ert-info ((format "Event %S" (car case)))
      (should (equal (emacsvox-terminal--key-intent (car case) 1)
                     (list nil (cadr case) (nth 2 case) (nth 3 case))))))
  (dolist (key '(up down left right))
    (should (equal (emacsvox-terminal--key-intent key 2) (list nil key nil nil)))))

(ert-deftest emacsvox-eat-keys-fresh-symbols ()
  "Interpret a symbol before Emacs has cached its modifiers."
  (dolist (case '(("return" submit nil nil nil) ("C-backspace" backspace nil nil nil)
                  ("M-deletechar" delete nil nil nil) ("tab" nil forward nil t)
                  ("up" nil up nil nil) ("backtab" nil backward nil nil)
                  ("iso-lefttab" nil backward nil nil) ("M-left" nil backward word nil)
                  ("C-right" nil forward word nil)))
    (ert-info ((car case))
      (should (equal (emacsvox-terminal--key-intent (make-symbol (car case)) 1)
                     (cdr case))))))

(provide 'emacsvox-terminal-keys-tests)
;;; emacsvox-terminal-keys-tests.el ends here
