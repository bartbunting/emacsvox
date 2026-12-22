;;; emacsvox-terminal-result-history-tests.el --- Saved shell replies  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-result-history)

(ert-deftest emacsvox-terminal-history-distinguishes-shells ()
  "Follow a shell between panes and release its replies on detach."
  (with-temp-buffer
    (let* ((outer (emacsvox-terminal--history-start 'main nil))
           (first (emacsvox-terminal--history-start 'alpha 'left))
           (other (emacsvox-terminal--history-start 'beta 'left))
           (latest (emacsvox-terminal--history-start 'alpha 'right)))
      (emacsvox-terminal--history-append outer "outside")
      (emacsvox-terminal--history-append first "earlier")
      (emacsvox-terminal--history-append other "separate")
      (emacsvox-terminal--history-append latest "moved")
      (should (equal (emacsvox-terminal--history-locations)
                     '((left . alpha) (left . beta) (right . alpha))))
      (let ((saved (emacsvox-terminal--history-views 'alpha latest)))
        (should (equal saved '((:rows ("moved") :truncated nil :running t)
                               (:rows ("earlier") :truncated nil :running nil))))
        (should (equal (list (car saved)) (emacsvox-terminal--history-views 'alpha latest t)))
        (emacsvox-terminal--history-append latest "more")
        (emacsvox-terminal--history-reset t)
        (should (equal (plist-get (car saved) :rows) '("moved")))
        (should-not (emacsvox-terminal--history-locations))
        (should-not (emacsvox-terminal--history-views 'alpha nil))
        (should (equal (plist-get (car (emacsvox-terminal--history-views 'main nil)) :rows)
                       '("outside")))
        (emacsvox-terminal--history-reset)
        (should-not (emacsvox-terminal--history-views 'main nil))))))

(ert-deftest emacsvox-terminal-history-respects-gaps-and-bounds ()
  "Keep clean text and stop using prompt evidence after a gap or eviction."
  (with-temp-buffer
    (let* ((emacsvox-terminal--result-limit 2)
           (emacsvox-terminal--result-character-limit 9)
           (first (emacsvox-terminal--history-start 'main nil)))
      (emacsvox-terminal--history-append first (propertize "a\rb" 'face 'bold))
      (emacsvox-terminal--history-join first 5 "$ ")
      (should (equal-including-properties (emacsvox-terminal--history-joined-tail 'main)
                                          '((5 . "$ ") . "a b")))
      (emacsvox-terminal--history-append first nil)
      (emacsvox-terminal--history-append first nil)
      (should-not (emacsvox-terminal--history-joined-tail 'main))
      (emacsvox-terminal--history-append first "end")
      (should (equal (plist-get (car (emacsvox-terminal--history-views 'main nil)) :rows)
                     '("a b" nil "end")))
      (emacsvox-terminal--history-append first "0123456789")
      (should (equal (emacsvox-terminal--history-views 'main nil)
                     '((:rows ("23456789") :truncated t :running nil))))
      (emacsvox-terminal--history-start 'main nil)
      (should-not (emacsvox-terminal--history-joined-tail 'main))
      (emacsvox-terminal--history-start 'other 'left)
      (should-not (emacsvox-terminal--history-has-joins-p))
      (should (equal (emacsvox-terminal--history-views 'main nil)
                     '((:rows nil :truncated nil :running nil)))))))

(provide 'emacsvox-terminal-result-history-tests)
;;; emacsvox-terminal-result-history-tests.el ends here
