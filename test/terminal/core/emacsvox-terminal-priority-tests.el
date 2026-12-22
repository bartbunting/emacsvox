;;; emacsvox-terminal-priority-tests.el --- Competing terminal events  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-priority)

(ert-deftest emacsvox-eat-priority-pane-and-profile ()
  "Enter an editor once and keep navigation in the destination pane."
  (let ((move '(:window-origin t :profile-origin terminal))
        (entry '(:transitions (t) :snapshot (:alternate-screen t))))
    (should (eq 'position (emacsvox-terminal--update-owner move t 'active)))
    (should (eq 'review (emacsvox-terminal--update-owner move nil nil)))
    ;; A reviewed editor still needs to cancel an outstanding key.
    (should (eq 'profile (emacsvox-terminal--update-owner move nil 'active)))
    (should (eq 'terminal (emacsvox-terminal--update-owner (append '(:exiting t) move) t nil)))
    (should (eq 'terminal (emacsvox-terminal--update-owner entry t 'active)))
    (should (eq 'profile (emacsvox-terminal--update-owner entry t 'resuming)))
    (should (eq 'profile (emacsvox-terminal--update-owner (append entry move) t 'active)))
    (should (eq 'profile (emacsvox-terminal--update-owner '(:transitions (nil)) t 'active)))))

(ert-deftest emacsvox-eat-priority-competing-responses ()
  "Only try another candidate if the last one declined the redraw."
  (dolist (pair '((transition reader) (reader deletion) (deletion completion)
                  (completion question) (question focus) (focus scroll)
                  (scroll movement) (movement pending)))
    (ert-info ((format "Competition %S" pair))
      (let ((response
             (emacsvox-terminal--first-screen-response
              (lambda (kind)
                (cond ((eq kind (cadr pair)) (ert-fail (list 'consumed kind)))
                      ((eq kind (car pair)) '(silent)))))))
        (should (equal response '(silent))))))
  (should (equal '(question question "Continue?")
                 (emacsvox-terminal--first-screen-response
                  (lambda (kind)
                    (when (eq kind 'question) '(question question "Continue?"))))))
  (should-not (emacsvox-terminal--first-screen-response #'ignore)))

(ert-deftest emacsvox-terminal-priority-automatic-feedback ()
  "Muting takes precedence over ineligibility.  Terse still allows questions."
  (dolist (level '(terse normal verbose))
    (dolist (eligible '(t nil))
      (should (eq (emacsvox-terminal--feedback-policy nil eligible level) 'autospeak-off)))
    (should (eq (emacsvox-terminal--feedback-policy t nil level) 'burst-ineligible))
    (should (eq (emacsvox-terminal--feedback-policy t t level) level))
    (should (emacsvox-terminal--automatic-feedback-p level)))
  (dolist (reason '(autospeak-off burst-ineligible))
    (should-not (emacsvox-terminal--automatic-feedback-p reason)))
  (should-not (emacsvox-terminal--routine-feedback-p 'terse))
  (should (emacsvox-terminal--routine-feedback-p 'normal))
  (should (emacsvox-terminal--routine-feedback-p 'verbose)))

(ert-deftest emacsvox-eat-priority-ordinary-lines ()
  "Keep completed lines beside progress and avoid repeating collected output."
  (let ((tail '(:unfinished-output-only t))
        (seen '(:output-observed t)))
    (should (eq 'command (emacsvox-terminal--ordinary-owner nil t t t 'normal)))
    (should (eq 'command (emacsvox-terminal--ordinary-owner nil t t nil 'normal)))
    (should (eq 'status (emacsvox-terminal--ordinary-owner tail t t nil 'normal)))
    (should (eq 'screen (emacsvox-terminal--ordinary-owner nil nil nil nil 'normal)))
    (should (eq 'no-ordinary-output (emacsvox-terminal--ordinary-owner seen nil t t 'normal)))
    (dolist (reason '(autospeak-off burst-ineligible terse))
      (should (eq reason (emacsvox-terminal--ordinary-owner tail t t nil reason))))))

(ert-deftest emacsvox-eat-priority-shell-and-reader ()
  "Allow a handoff and deliver only the prompt the reader did not supply."
  (let ((reader '(:outcome results :results ((line move "host$ ") (prompt ready "lab$ ")))))
    (should (eq 'reader (emacsvox-terminal--reply-priority reader)))
    (should (eq 'both (emacsvox-terminal--reply-priority (cons :with-reply (cons t reader)))))
    (should (eq 'prefer-reply (emacsvox-terminal--reply-priority '(:outcome waiting))))
    (should-not (emacsvox-terminal--remaining-prompt "lab$ " reader))
    (should (equal "host$ " (emacsvox-terminal--remaining-prompt "host$ " reader)))))

(provide 'emacsvox-terminal-priority-tests)
;;; emacsvox-terminal-priority-tests.el ends here
