;;; emacsvox-terminal-replay-tests.el --- Replay a terminal decision in isolation  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-replay)

(ert-deftest emacsvox-eat-replay-facts ()
  "Keep only the flags that affect arbitration and run the rules again."
  (let* ((burst '(:window-origin (("Private")) :snapshot (:alternate-screen "Private")
                  :transitions (nil) :input "Private" :key ?x))
         (diff '(:output-observed "Private" :rows ("Private") :unfinished-output-only "Private"))
         (events (list (emacsvox-terminal--decision-event 'owner 'terminal burst "Private" 'active)
                       (emacsvox-terminal--decision-event 'owner 'profile burst t 'resuming)
                       (emacsvox-terminal--decision-event 'output 'status diff "Private" "Private" nil 'normal)
                       (emacsvox-terminal--decision-event 'output 'command diff "Private" nil "Private" 'detailed)
                       (emacsvox-terminal--decision-event 'reply 'both '(:with-reply "Private" :results ("Private")))
                       (emacsvox-terminal--decision-event 'reply 'reader '(:outcome results :results ("Private"))))))
    (dolist (event events)
      (should-not (string-search "Private" (prin1-to-string event)))
      (should (eq 'match (emacsvox-terminal--replay-check event))))
    (should (eq 'mismatch (emacsvox-terminal--replay-check (emacsvox-terminal--decision-event 'owner 'position burst t nil))))))

(ert-deftest emacsvox-eat-replay-short-circuit ()
  "Notice a change in probe order even if the same reader could still win."
  (let ((record (emacsvox-terminal--decision-event 'probes '(transition reader deletion completion) 'completion)))
    (should (eq 'match (emacsvox-terminal--replay-check record)))
    (let ((emacsvox-terminal--screen-priority '(transition reader movement deletion completion)))
      (should (eq 'mismatch (emacsvox-terminal--replay-check record)))))
  (should (eq 'match (emacsvox-terminal--replay-check (emacsvox-terminal--decision-event 'probes emacsvox-terminal--screen-priority nil)))))

(ert-deftest emacsvox-eat-replay-accepts-only-categories ()
  "An unexpected kind, reason or value can never become a label or input."
  (dolist (reason (list "Private" (make-symbol "Private") ?x '("Private") (current-buffer)))
    (should-not (emacsvox-terminal--decision-event reason "Private"))
    (should (equal '(decision nil nil nil) (emacsvox-terminal--decision-event 'decision reason reason)))
    (should (equal '(decision discarded interrupted (review))
                   (emacsvox-terminal--decision-event 'decision 'discarded 'interrupted (cons 'review reason))))
    (should (equal '(redraw nil) (emacsvox-terminal--decision-event 'redraw reason)))
    (should (equal '(probes (reader) nil)
                   (emacsvox-terminal--decision-event 'probes (list reason 'reader) reason))))
  (dolist (reason '(tmux-position screen-question prompt-cue pager-page))
    (let ((event (emacsvox-terminal--decision-event 'decision 'presentation-selected reason)))
      (should (eq reason (nth 2 event)))
      (should-not (emacsvox-terminal--replay-check event)))))

(provide 'emacsvox-terminal-replay-tests)
;;; emacsvox-terminal-replay-tests.el ends here
