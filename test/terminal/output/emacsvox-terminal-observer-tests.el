;;; emacsvox-terminal-observer-tests.el --- Rendered cell observations  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Exercise the rendered buffer before and after edits.  No subprocess,
;; terminal adapter, speech server or wall clock is needed.

;;; Code:

(require 'ert)
(require 'emacsvox-terminal-marked-prompt)
(require 'emacsvox-terminal-paste)
(require 'emacsvox-terminal-progress)

(ert-deftest emacsvox-eat-observer-prompt-repaint-and-new-cycle ()
  "Distinguish a new result from repainting the same prompt at the same cell."
  (with-temp-buffer
    (insert "reply$ ")
    (let ((frontier (copy-marker (point-min))))
      (should-not (emacsvox-terminal--observe-prompt-command "e;C" frontier t))
      (dolist (cycle '(initial repaint next))
        (when (eq cycle 'next)
          (emacsvox-terminal--observe-prompt-command "e;H;0" frontier t)
          (emacsvox-terminal--observe-prompt-command "e;J" frontier t))
        (goto-char 6)
        (should (eq 'start (emacsvox-terminal--observe-prompt-command "e;B" frontier t)))
        (should (equal '((1 . 6)) (emacsvox-terminal--output-pieces 1 8)))
        (goto-char 8)
        (should (eq 'end (emacsvox-terminal--observe-prompt-command "e;C" frontier t)))
        (should (equal emacsvox-terminal--pending-prompt (unless (eq cycle 'repaint) "$ ")))
        (emacsvox-terminal--discard-prompt))
      (should (= 1 emacsvox-terminal--prompt-result-serial))
      (should (= 1 frontier))
      (let ((range (car emacsvox-terminal--prompt-ranges)))
        (emacsvox-terminal--prune-prompt-ranges 8)
        (should-not emacsvox-terminal--prompt-ranges)
        (should-not (marker-buffer (car range)))
        (should-not (marker-buffer (cdr range)))))))

(ert-deftest emacsvox-eat-observer-focus-during-prompt ()
  "A partly background prompt stays available for review without queued speech."
  (dolist (initial '(nil t))
    (with-temp-buffer
      (emacsvox-terminal--observe-prompt-command "e;B" nil initial)
      (insert "ready")
      (emacsvox-terminal--observe-prompt-command "e;C" nil (not initial))
      (should (equal "ready" emacsvox-terminal--last-prompt))
      (should-not emacsvox-terminal--pending-prompt)
      (should-not (emacsvox-terminal--output-pieces (point-min) (point-max))))))

(ert-deftest emacsvox-eat-observer-partial-paste-and-reply ()
  "Exclude just the pasted rows when the last chunk also carries a reply."
  (with-temp-buffer
    (insert "host$ ")
    (emacsvox-terminal--remember-paste-echo "private first\nprivate second\n" (point))
    (let ((start (plist-get emacsvox-terminal--paste-echo :start))
          (through (plist-get emacsvox-terminal--paste-echo :through)))
      (insert "private first\npriv")
      (should-not (emacsvox-terminal--match-paste-echo (point-marker) 80))
      (should-not (string-search "private" (prin1-to-string emacsvox-terminal--paste-echo)))
      (insert "ate second\nreply")
      (let ((result (emacsvox-terminal--match-paste-echo (point-marker) 80)))
        (should (plist-get result :complete))
        (should-not (plist-get result :occupied))
        (should (equal "reply" (buffer-substring (plist-get result :through) (point-max)))))
      (should-not (marker-buffer start))
      (should-not (marker-buffer through))
      (should-not emacsvox-terminal--paste-echo)
      (should-not emacsvox-terminal--paste-ended-at))))

(ert-deftest emacsvox-eat-observer-replaced-paste ()
  "A replacement screen can recover only a complete matching paste."
  (dolist (match '(nil t))
    (with-temp-buffer
      (emacsvox-terminal--remember-paste-echo "one\ntwo" (point))
      (emacsvox-terminal--reset-paste 'keep-digest)
      (should-not (plist-get emacsvox-terminal--paste-echo :start))
      (insert "host$ one\n" (if match "two" "too"))
      (let ((result (emacsvox-terminal--submit-paste (point-min) (point-min) (point-max) nil)))
        (if match
            (should (equal result (list :through (point-max) :occupied t)))
          (should-not result)))
      (emacsvox-terminal--paste-input nil)
      (should-not emacsvox-terminal--paste-echo)
      (should-not emacsvox-terminal--paste-ended-at))))

(ert-deftest emacsvox-eat-observer-percentage-replacement ()
  "Recognise a change at the original row without altering the collector marker."
  (with-temp-buffer
    (insert "earlier\nProgress: [ 12%]")
    (let* ((begin (pos-bol))
           (end (point-max))
           (frontier (copy-marker end))
           (anchor (copy-marker end)))
      (should-not (emacsvox-terminal--progress-start begin end t frontier "13%"))
      (should-not (emacsvox-terminal--progress-start begin end t 1 "Progress: [ 12%]"))
      (let ((seen (emacsvox-terminal--progress-start begin end t frontier "Progress: [ 12%]")))
        (goto-char begin)
        (delete-char 4)
        (insert "done")
        (should (= begin (emacsvox-terminal--resume-progress-row (plist-get seen :start) anchor frontier)))
        (should (= frontier end))
        (should (= (+ begin 4) (emacsvox-terminal--completed-row-end begin end nil)))
        (should-not emacsvox-terminal--progress-tail)))))

(ert-deftest emacsvox-eat-observer-reserved-meter-row ()
  "Propose an empty row above a meter and verify its edge before trimming."
  (with-temp-buffer
    (insert "\n12% [###...]")
    (let* ((frontier (copy-marker 2))
           (end (point-max))
           (rows (emacsvox-terminal--meter-rows 1 end frontier))
           (tail (emacsvox-terminal--output-tail 1 end frontier))
           (seen (emacsvox-terminal--progress-start 1 1 tail frontier nil)))
      (should (= 1 (plist-get seen :above)))
      (should (= 2 frontier))
      (should (= 2 (emacsvox-terminal--resume-meter-row 1 rows frontier)))
      (should (emacsvox-terminal--unconfirmed-meter-p))
      (should (equal "line[###...]" (emacsvox-terminal--finish-output-row '("line[###...]" . 4))))
      (emacsvox-terminal--observe-meter-width tail 1 end)
      (should-not (emacsvox-terminal--unconfirmed-meter-p))
      (should (equal "line" (emacsvox-terminal--finish-output-row '("line[###...]" . 4))))
      (emacsvox-terminal--clear-meter-evidence)
      (should (equal "line[###...]" (emacsvox-terminal--finish-output-row '("line[###...]" . 4)))))))

(provide 'emacsvox-terminal-observer-tests)
;;; emacsvox-terminal-observer-tests.el ends here
