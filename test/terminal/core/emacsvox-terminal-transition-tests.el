;;; emacsvox-terminal-transition-tests.el --- Retained feedback across changes  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-transition-retains-only-related-feedback ()
  "Keep useful history through a key and clear it when its owner changes."
  (dolist (boundary '(input profile pane screen protected process))
    (ert-info ((symbol-name boundary))
      (with-temp-buffer
        (setq emacsvox-terminal--last-status-text "working"
              emacsvox-terminal--program '(:state working)
              emacsvox-terminal--last-decision 'status
              emacsvox-terminal--last-likely-focus '(:row 1)
              emacsvox-terminal--last-screen-diff '(:text-changed t)
              emacsvox-terminal--last-changed-screen '(:text "visible")
              emacsvox-terminal--last-metadata-change '(:title "title")
              emacsvox-terminal--last-bell-at 10.0)
        (pcase boundary
          ('input (emacsvox-terminal--output-input-boundary))
          ('protected (emacsvox-terminal--clear-sensitive-screen-state t))
          ('process (emacsvox-terminal--cancel-process))
          (_ (emacsvox-terminal--reset-feedback boundary)))
        (should (equal emacsvox-terminal--last-decision
                       (and (memq boundary '(pane screen)) 'status)))
        (should (equal emacsvox-terminal--last-status-text (and (eq boundary 'input) "working")))
        (should (equal emacsvox-terminal--program (and (eq boundary 'input) '(:state working))))
        (should (equal emacsvox-terminal--last-likely-focus (and (eq boundary 'input) '(:row 1))))
        (should (equal emacsvox-terminal--last-screen-diff
                       (and (memq boundary '(input profile)) '(:text-changed t))))
        (should (equal emacsvox-terminal--last-changed-screen
                       (and (memq boundary '(input profile)) '(:text "visible"))))
        (should (equal emacsvox-terminal--last-metadata-change
                       (unless (memq boundary '(protected process)) '(:title "title"))))
        (should (equal emacsvox-terminal--last-bell-at (unless (eq boundary 'process) 10.0)))))))

(ert-deftest emacsvox-terminal-transition-pause-records-pending-output ()
  "Only a pause with actual pending output should record a discarded burst."
  (dolist (waiting '(nil t))
    (let (reasons)
      (cl-letf (((symbol-function 'emacsvox-aural-diagnostic-log-event)
                 (lambda (event &rest fields)
                   (when (eq event 'terminal-output-decision)
                     (push (plist-get fields :reason) reasons)))))
        (emacsvox-eat-test--replay
         40 6
         (list "first\r\n" '(:wait 100) '(:speech "first")
               (if waiting "pending\r\n" #'ignore) '(:wait 10)
               (lambda () (setq reasons nil))
               #'emacsvox-eat-toggle-interpretation-pause '(:speech "Terminal speech paused")
               (lambda ()
                 (should (equal (nreverse reasons)
                                (if waiting '(automatic-feedback-boundary paused) '(paused)))))
               '(:wait 300) '(:speech)))))))

(ert-deftest emacsvox-eat-transition-review-during-independent-output ()
  "Inspecting the screen preserves unrelated output that is still arriving."
  (emacsvox-eat-test--replay
   40 7
   (list "lab$ " '(:wait 150) '(:speech "lab$ ")
         '(:key ?\r) '(:sent "\r") "\r\nfirst\r\n" '(:wait 200) '(:speech "first")
         "second\r\n" '(:wait 10) #'emacsvox-eat-speak-current-row
         '(:speech "Current terminal row 4 of 4 is blank")
         "third\r\n" '(:wait 250) '(:speech "second\nthird"))))

(provide 'emacsvox-terminal-transition-tests)
;;; emacsvox-terminal-transition-tests.el ends here
