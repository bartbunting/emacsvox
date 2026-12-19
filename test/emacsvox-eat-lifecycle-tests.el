;;; emacsvox-eat-lifecycle-tests.el --- Application transitions without EAT  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-eat-lifecycle)

(ert-deftest emacsvox-eat-lifecycle-child-navigation ()
  "Confirm a child, turn a page and resume either a shell or an input field."
  (dolist (kind '(shell field))
    (let* ((area '(:top 0 :bottom 8 :window (screen "0")))
           (caller (list :kind kind :area area :prompt "ready> "))
           (action (append (if (eq kind 'shell)
                               (list :operation 'open :return-to caller)
                             (list :operation 'submit :before caller))
                           '(:origin (:rows ("a private command")))))
           (result (list :outcome 'results :activity (list :kind 'child :area area)))
           (original (copy-tree result))
           (opened (emacsvox-eat--child-result action result))
           (turn (list :operation 'move :origin opened))
           (page (emacsvox-eat--child-result turn result))
           (plan (emacsvox-eat--return-plan page)))
      (should (equal caller (plist-get plan :before)))
      (should (eq (plist-get plan :operation) 'return))
      (should-not (string-match-p "private command" (prin1-to-string plan)))
      (should (equal result original))
      (should-not (emacsvox-eat--return-plan result)))))

(ert-deftest emacsvox-eat-lifecycle-child-rechecks-area ()
  "A different pane or lost window identity breaks the route back."
  (let* ((area '(:top 0 :bottom 7 :window (tmux "lab" "1")
                  :layout ((tmux (tmux "lab" "1") 0 0 7 40))))
         (caller (list :kind 'field :area area))
         (child (list :kind 'child :area area))
         (action (list :operation 'submit :before caller)))
    (dolist (change '((:top 1) (:bottom 8) (:window nil) (:window (tmux "lab" "2"))
                      (:layout ((tmux (tmux "lab" "1") 0 41 7 81)))))
      (let* ((other (plist-put (copy-sequence area) (car change) (cadr change)))
             (result (list :activity (list :kind 'child :area other))))
        (should-not (plist-get (plist-get (emacsvox-eat--child-result action result) :activity) :return-to))
        (should-not (emacsvox-eat--return-plan
                     (list :activity (append child (list :return-to (list :kind 'field :area other))))))))))

(ert-deftest emacsvox-eat-lifecycle-child-redraw ()
  "Retain a caller only in the same reader, process and terminal size."
  (let* ((area '(:top 0 :bottom 7))
         (caller (list :kind 'field :area area))
         (child (list :kind 'child :area area))
         (screen '(:generation 3 :size (40 . 7)))
         (old (append screen (list :activity (append child (list :return-to caller))))))
    (should (equal caller (plist-get (emacsvox-eat--continue-child old screen child) :return-to)))
    (dolist (new '((:generation 3 :size (41 . 7)) (:generation 4 :size (40 . 7))))
      (should-not (plist-get (emacsvox-eat--continue-child old new child) :return-to)))
    (should-not (plist-get (emacsvox-eat--continue-child old screen (list :kind 'other :area area))
                           :return-to))))

(provide 'emacsvox-eat-lifecycle-tests)
;;; emacsvox-eat-lifecycle-tests.el ends here
