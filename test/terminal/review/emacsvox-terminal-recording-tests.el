;;; emacsvox-terminal-recording-tests.el --- One terminal interaction  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-recording-send-error ()
  "Preserve a failed send and never retry it on inspection."
  (emacsvox-eat-test--replay
   40 6
   (list "host$ " '(:wait 150) '(:speech "host$ ")
         (lambda ()
           (emacsvox-terminal--arm-recording)
           (let (attempts)
             (should-error
              (emacsvox-terminal--deliver-input 1 ?x
                               (lambda () (push t attempts) (error "Sensitive text"))))
             (let ((events (plist-get (emacsvox-terminal--take-recording) :events)))
               (should (memq 'failed (mapcar #'cadr events)))
               (should-not (memq 'sent (mapcar #'cadr events)))
               (should-not (string-search "Sensitive" (prin1-to-string events))))
             (should (equal '(t) attempts))))
         '(:sent ""))))

(ert-deftest emacsvox-eat-recording-bounds ()
  "Limit a recording in time and space even on a refreshing display."
  (emacsvox-eat-test--replay
   40 6
   (list "host$ " '(:wait 120) #'emacsvox-terminal--arm-recording
         '(:wait 61000)
         (lambda ()
           (should-not emacsvox-terminal--recording)
           (should-not emacsvox-terminal--recording-timer)
           (emacsvox-terminal--arm-recording))
         '(:key up) '(:wait 4100)
         (lambda ()
           (emacsvox-terminal--record-event 'submission)
           (should (eq 'finished (plist-get emacsvox-terminal--recording :phase)))
           (should-not (memq 'submission (mapcar #'cadr (plist-get emacsvox-terminal--recording :events))))
           (emacsvox-terminal--take-recording)
           (emacsvox-terminal--arm-recording))
         '(:key down)
         (lambda ()
           (dotimes (_ 100) (emacsvox-terminal--record-event 'redraw 'inactive))
           (should (eq 'full (plist-get emacsvox-terminal--recording :phase)))
           (should (= 64 (length (plist-get (emacsvox-terminal--take-recording) :events))))
           (should-not emacsvox-terminal--recording-timer))
         '(:sent "\e[A\e[B"))))

(ert-deftest emacsvox-eat-recording-local ()
  "Keep a second terminal and a new process independent of a recording."
  (emacsvox-eat-test--replay
   40 6
   (list "host$ " '(:wait 120) #'emacsvox-terminal--arm-recording
         (lambda ()
           (with-temp-buffer
             (should-not emacsvox-terminal--recording)
             (should-not emacsvox-terminal--recording-timer))
           (should emacsvox-terminal--recording)
           (emacsvox-terminal--advance-generation)
           (should-not emacsvox-terminal--recording)
           (should-not emacsvox-terminal--recording-timer)))))

(provide 'emacsvox-terminal-recording-tests)
;;; emacsvox-terminal-recording-tests.el ends here
