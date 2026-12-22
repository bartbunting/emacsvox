;;; emacsvox-terminal-movement-tests.el --- Interpret saved terminal screens  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-menu)
(require 'emacsvox-terminal-movement)

(ert-deftest emacsvox-eat-movement-cursor-row ()
  "A cursor-only change must agree with the requested direction."
  (let ((old '(:cursor-row 0 :cursor-column 0))
        (new '(:alternate-screen t :rows ("One" "Two") :cursor-row 1 :cursor-column 0))
        (diff '(:cursor-moved t)))
    (should (equal "Two" (plist-get (emacsvox-terminal--likely-focus-change
                                     old new diff '(:direction down)) :text)))
    (should-not (emacsvox-terminal--likely-focus-change old new diff '(:direction up)))))

(ert-deftest emacsvox-eat-movement-menu-entry-and-arrow ()
  "Read the question on entry and just the choice after moving."
  (let ((screen '(:rows ("? Colour  [Use arrows to move, type to filter]" "  Blue" "> Red")
                  :size (60 . 3) :cursor-row 2))
        (diff '(:old-rows ("? Colour  [Use arrows to move, type to filter]" "> Blue" "  Red")
                :old-cursor-row 1 :navigation (:direction down))))
    (should (equal "Colour Red" (emacsvox-terminal--question-menu-feedback nil screen)))
    (should (equal "Red" (emacsvox-terminal--question-menu-feedback diff screen)))
    (should-not (emacsvox-terminal--question-menu-feedback
                 (plist-put (copy-sequence diff) :navigation '(:direction down :ambiguous t))
                 screen))))

(ert-deftest emacsvox-eat-movement-crosses-a-soft-wrap ()
  "A word continued across two physical rows is one destination."
  (should (equal "copy"
                 (emacsvox-terminal--main-screen-navigation-text
                  '(:cursor-moved t :navigation (:direction forward :unit word :wrap-limit 1
                                                 :cursor-row 0 :cursor-column 2 :cursor-offset 2))
                  '(:text "$ co\npy" :cursor-row 1 :cursor-column 2 :cursor-offset 7)))))

(ert-deftest emacsvox-eat-movement-scroll-respects-pane-policy ()
  "A verified scroll inside a pane still requires automatic output."
  (let ((screen '(:size (20 . 4) :cursor-row 3 :alternate-screen t
                  :layout ((tmux (tmux . "1"))) :rows ("two" "three" "four" ">")))
        (diff '(:text-changed t :old-cursor-row 3 :old-rows ("one" "two" "three" ">")
                :navigation (:unit arrow :count 1 :direction down :cursor-row 3))))
    (should (equal "four" (emacsvox-terminal--arrow-scroll-row diff screen t)))
    (should-not (emacsvox-terminal--arrow-scroll-row diff screen nil))))

(provide 'emacsvox-terminal-movement-tests)
;;; emacsvox-terminal-movement-tests.el ends here
