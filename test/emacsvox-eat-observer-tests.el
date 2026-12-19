;;; emacsvox-eat-observer-tests.el --- Rendered cell observations  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Exercise the rendered buffer before and after edits.  No subprocess,
;; terminal adapter, speech server or wall clock is needed.

;;; Code:

(require 'ert)
(require 'emacsvox-eat-marked-prompt)

(ert-deftest emacsvox-eat-observer-prompt-repaint-and-new-cycle ()
  "Distinguish a new result from repainting the same prompt at the same cell."
  (with-temp-buffer
    (insert "reply$ ")
    (let ((frontier (copy-marker (point-min))))
      (should-not (emacsvox-eat--observe-prompt-command "e;C" frontier t))
      (dolist (cycle '(initial repaint next))
        (when (eq cycle 'next)
          (emacsvox-eat--observe-prompt-command "e;H;0" frontier t)
          (emacsvox-eat--observe-prompt-command "e;J" frontier t))
        (goto-char 6)
        (should (eq 'start (emacsvox-eat--observe-prompt-command "e;B" frontier t)))
        (should (equal '((1 . 6)) (emacsvox-eat--output-pieces 1 8)))
        (goto-char 8)
        (should (eq 'end (emacsvox-eat--observe-prompt-command "e;C" frontier t)))
        (should (equal emacsvox-eat--pending-prompt (unless (eq cycle 'repaint) "$ ")))
        (emacsvox-eat--discard-prompt))
      (should (= 1 emacsvox-eat--prompt-result-serial))
      (should (= 1 frontier))
      (let ((range (car emacsvox-eat--prompt-ranges)))
        (emacsvox-eat--prune-prompt-ranges 8)
        (should-not emacsvox-eat--prompt-ranges)
        (should-not (marker-buffer (car range)))
        (should-not (marker-buffer (cdr range)))))))

(ert-deftest emacsvox-eat-observer-focus-during-prompt ()
  "A partly background prompt stays available for review without queued speech."
  (dolist (initial '(nil t))
    (with-temp-buffer
      (emacsvox-eat--observe-prompt-command "e;B" nil initial)
      (insert "ready")
      (emacsvox-eat--observe-prompt-command "e;C" nil (not initial))
      (should (equal "ready" emacsvox-eat--last-prompt))
      (should-not emacsvox-eat--pending-prompt)
      (should-not (emacsvox-eat--output-pieces (point-min) (point-max))))))

(provide 'emacsvox-eat-observer-tests)
;;; emacsvox-eat-observer-tests.el ends here
