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

(ert-deftest emacsvox-eat-decision-pane-move-ignores-old-edits ()
  "A destination redraw cannot confirm a deletion or focus in the old pane."
  (with-temp-buffer
    (let ((emacsvox-eat-autospeak t)
          (emacsvox-terminal--alternate-screen-output t)
          (emacsvox-terminal--generation 1)
          (intent (list :generation 1 :deadline (+ (float-time) 1) :transported t))
          heard)
      (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) #'always)
                ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                ((symbol-function 'emacsvox-terminal--mux-feedback)
                 (lambda (&rest _) '(pane "Bottom pane" nil)))
                ((symbol-function 'emacsvox-terminal--position-text)
                 (lambda (change &rest _) (cadr change)))
                ((symbol-function 'emacsvox-terminal--submit)
                 (lambda (text &rest _) (push text heard)))
                ((symbol-function 'emacsvox-terminal--mux-exit)
                 (lambda (&rest _) (ert-fail "Probed exit during a pane move")))
                ((symbol-function 'emacsvox-terminal--likely-focus-change)
                 (lambda (&rest _) (ert-fail "Compared focus across panes")))
                ((symbol-function 'emacsvox-terminal--deletion-intent-current-p)
                 (lambda (&rest _) (ert-fail "Checked old deletion in a new pane"))))
        (emacsvox-terminal--settle-update
         (list :window-origin 'old :snapshot '(:alternate-screen t)
               :diff (list :text-changed t) :automatic t :mux '(:tool tmux)
               :navigation intent :deletion intent))
        (should (equal heard '("Bottom pane")))))))

(ert-deftest emacsvox-eat-decision-quiet-reader-skips-edits ()
  "Retain a reader's quiet redraw without probing for an edit or an exit."
  (with-temp-buffer
    (let ((emacsvox-eat-autospeak nil)
          (emacsvox-terminal--alternate-screen-output t)
          (screen (plist-put (emacsvox-eat-test--screen "page") :activity '(:kind pager))))
      (cl-letf (((symbol-function 'emacsvox-terminal--foreground-p) #'always)
                ((symbol-function 'emacsvox-terminal--following-live-p) #'always)
                ((symbol-function 'emacsvox-terminal--deletion-intent-current-p)
                 (lambda (&rest _) (ert-fail "Checked deletion after reader claimed the redraw")))
                ((symbol-function 'emacsvox-terminal--mux-exit)
                 (lambda (&rest _) (ert-fail "Checked exit without a screen transition"))))
        (emacsvox-terminal--settle-update
         (list :snapshot screen :diff (list :text-changed t)
               :mux '(:tool tmux) :deletion '(:transported t)))
        (should (eq emacsvox-terminal--last-changed-screen screen))
        (should-not (plist-get emacsvox-terminal--last-screen-diff :deletion))))))

(provide 'emacsvox-terminal-decision-tests)
;;; emacsvox-terminal-decision-tests.el ends here
