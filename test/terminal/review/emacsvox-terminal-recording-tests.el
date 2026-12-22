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

(defun emacsvox-eat-test--inspect-recording ()
  "Use the ordinary explanation command with a prefix."
  (let ((current-prefix-arg '(4)))
    (call-interactively #'emacsvox-eat-explain-speech)))

(ert-deftest emacsvox-eat-recording-no-input ()
  "An inspection without input cancels recording and sends nothing."
  (emacsvox-eat-test--replay
   40 6
   (list "lab$ " '(:wait 100) '(:speech "lab$ ")
         #'emacsvox-eat-test--inspect-recording
         '(:speech "Recording one terminal interaction. Repeat with prefix to inspect")
         "\r\nbackground\r\n" '(:wait 120) '(:speech "background")
         #'emacsvox-eat-test--inspect-recording
         '(:speech "Recording cancelled. No terminal input recorded")
         (lambda ()
           (should-not emacsvox-terminal--recording)
           (should-not emacsvox-terminal--recording-timer))
         '(:sent ""))))

(ert-deftest emacsvox-eat-recording-silent-movement ()
  "Distinguish a late inspection from a review that interrupted movement."
  (dolist (delay '(10 1200 7000))
    (let ((why (if (< delay 750)
                   "Review cancelled pending movement feedback"
                 "Movement unconfirmed at the deadline")))
      (emacsvox-eat-test--replay
       40 6
       (list "\e[?1049h\e[6;1H[lab] 0:bash* 12:00\e[Hhost$ "
             '(:wait 100) '(:speech) #'emacsvox-eat-test--inspect-recording
             '(:speech "Recording one terminal interaction. Repeat with prefix to inspect")
             '(:key up) (list :wait delay) '(:speech)
             #'emacsvox-eat-test--inspect-recording
             (list :speech (concat "No redraw recorded. " why ". No priority decision to replay"))
             #'emacsvox-eat-explain-speech
             (list :speech (concat "Terminal profile. tmux window 0. Shell. " why))
             '(:sent "\e[A"))))))

(ert-deftest emacsvox-eat-recording-reentrant ()
  "Identify a redraw during a send without repeating the reply or the key."
  (emacsvox-eat-test--replay
   40 6
   (list "host$ " '(:wait 120) '(:speech "host$ ")
         #'emacsvox-eat-test--inspect-recording
         '(:speech "Recording one terminal interaction. Repeat with prefix to inspect")
         '(:key ?\r "\r\nprivate\r\n") '(:wait 200) '(:speech "private")
         #'emacsvox-eat-test--inspect-recording
         '(:speech "Redraw during delivery. Output selected for speech. Speech requested at 60 milliseconds. Replay matched")
         '(:sent "\r"))))

(ert-deftest emacsvox-eat-recording-no-completed-output ()
  "Distinguish no output from a pending prompt interrupted by inspection."
  (dolist (key '(?\C-g ?\C-c))
    (let ((reason (if (eq key ?\C-c) "Review cancelled a pending prompt"
                    "No completed output to read")))
      (emacsvox-eat-test--replay
       40 6
       (list "\e[?1049h\e[6;1H[lab] 0:bash* 12:00\e[Hhost$ cd src/"
             '(:wait 100) '(:speech) #'emacsvox-eat-test--inspect-recording
             '(:speech "Recording one terminal interaction. Repeat with prefix to inspect")
             (list :key key) "\r\n" '(:wait 120) '(:speech)
             #'emacsvox-eat-test--inspect-recording
             (list :speech (concat "Redraw at 0 milliseconds. " reason ". Replay matched"))
             (list :sent (string key)))))))

(ert-deftest emacsvox-eat-recording-several-requests ()
  "A routine refresh must not hide an earlier result and its prompt."
  (let ((events '((1 decision presentation-selected collected-output nil)
                  (2 submission) (3 decision presentation-selected prompt-text nil)
                  (5 submission) (70 decision retained no-ordinary-output nil))))
    (should (equal (emacsvox-terminal--recorded-result events)
                   (concat "Prompt text selected for speech. 2 speech requests, "
                           "first at 2 milliseconds, last at 5 milliseconds")))))

(ert-deftest emacsvox-eat-recording-inspection-error ()
  "Even an interrupted review retires the recording and its timer."
  (emacsvox-eat-test--replay
   40 6
   (list "lab$ " '(:wait 100) #'emacsvox-terminal--arm-recording '(:key up)
         (lambda ()
           (should-error (emacsvox-terminal--inspect-recording (lambda () (error "Review failed"))))
           (should-not emacsvox-terminal--recording)
           (should-not emacsvox-terminal--recording-timer)))))

(ert-deftest emacsvox-eat-recording-report-mismatch ()
  "A rule mismatch must be audible even after the original result was spoken."
  (let ((trace '(:events ((0 input) (1 sent) (15 redraw nil)
                          (82 owner terminal nil t nil)
                          (84 decision presentation-selected question)
                          (85 submission)))))
    (cl-letf (((symbol-function 'emacsvox-terminal--update-owner) (lambda (&rest _) 'profile)))
      (should
       (equal (emacsvox-terminal--explain-recording trace)
              (concat "Redraw at 15 milliseconds. Question or choice selected for speech. "
                      "Speech requested at 85 milliseconds. Replay found a different priority decision"))))))

(provide 'emacsvox-terminal-recording-tests)
;;; emacsvox-terminal-recording-tests.el ends here
