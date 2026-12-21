;;; emacsvox-terminal-decision-tests.el --- Terminal response selection  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eat-test-support)

(ert-deftest emacsvox-eat-decision-explains-chosen-prompt ()
  "Deliver the chosen prompt once and explain it without keeping its text."
  (with-temp-buffer
    (let ((emacsvox-eat-autospeak t)
          (emacsvox-eat-verbosity 'normal)
          (emacsvox-eat-prompt-feedback 'text)
          emacsvox-terminal--last-decision messages events)
      (cl-letf (((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (push text messages)))
                ((symbol-function 'emacsvox-aural-diagnostic-log-event)
                 (lambda (&rest event) (push event events))))
        (let ((response (emacsvox-terminal--prompt-response "private$ ")))
          (should-not (or messages events emacsvox-terminal--last-decision))
          (setq emacsvox-eat-prompt-feedback 'silent)
          (emacsvox-terminal--deliver-response response)
          (should (equal messages '("private$ ")))
          (should (string-suffix-p "Prompt text selected for speech"
                                   (emacsvox-terminal--explain-view))))
        (emacsvox-terminal--deliver-response (emacsvox-terminal--prompt-response "private$ "))
        (should (equal messages '("private$ ")))
        (should (string-suffix-p "Prompt feedback is silent" (emacsvox-terminal--explain-view)))
        (should (equal (mapcar (lambda (event) (plist-get (cdr event) :reason)) events)
                       '(prompt-silent prompt-text)))
        (should-not (string-match-p "private" (prin1-to-string
                                               (list emacsvox-terminal--last-decision events
                                                     (emacsvox-terminal--explain-view)))))))))

(ert-deftest emacsvox-eat-decision-preserves-ordinary-output-policy ()
  "Drop muted content from the response and report each hold independently."
  (with-temp-buffer
    (let ((diff '(:collected-output "private output" :prompt-output t))
          (emacsvox-eat-autospeak nil)
          (emacsvox-eat-verbosity 'normal)
          (emacsvox-terminal--automatic-feedback-allowed-p nil))
      (should (equal (cdr (emacsvox-terminal--ordinary-response diff nil)) '(retained autospeak-off)))
      (setq emacsvox-eat-autospeak t)
      (should (equal (cdr (emacsvox-terminal--ordinary-response diff nil)) '(retained burst-ineligible)))
      (setq emacsvox-terminal--automatic-feedback-allowed-p t emacsvox-eat-verbosity 'terse)
      (should (equal (cdr (emacsvox-terminal--ordinary-response diff nil)) '(retained terse)))
      (setq emacsvox-eat-verbosity 'normal)
      (should (equal (cdr (emacsvox-terminal--ordinary-response diff nil))
                     '(command collected-output ("private output")))))))

(provide 'emacsvox-terminal-decision-tests)
;;; emacsvox-terminal-decision-tests.el ends here
