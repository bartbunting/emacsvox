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

(ert-deftest emacsvox-eat-observer-partial-paste-and-reply ()
  "Exclude just the pasted rows when the last chunk also carries a reply."
  (with-temp-buffer
    (insert "host$ ")
    (emacsvox-eat--remember-paste-echo "private first\nprivate second\n" (point))
    (let ((start (plist-get emacsvox-eat--paste-echo :start))
          (through (plist-get emacsvox-eat--paste-echo :through)))
      (insert "private first\npriv")
      (should-not (emacsvox-eat--match-paste-echo (point-marker) 80))
      (should-not (string-search "private" (prin1-to-string emacsvox-eat--paste-echo)))
      (insert "ate second\nreply")
      (let ((result (emacsvox-eat--match-paste-echo (point-marker) 80)))
        (should (plist-get result :complete))
        (should-not (plist-get result :occupied))
        (should (equal "reply" (buffer-substring (plist-get result :through) (point-max)))))
      (should-not (marker-buffer start))
      (should-not (marker-buffer through))
      (should-not emacsvox-eat--paste-echo)
      (should-not emacsvox-eat--paste-ended-at))))

(ert-deftest emacsvox-eat-observer-replaced-paste ()
  "A replacement screen can recover only a complete matching paste."
  (dolist (match '(nil t))
    (with-temp-buffer
      (emacsvox-eat--remember-paste-echo "one\ntwo" (point))
      (emacsvox-eat--reset-paste 'keep-digest)
      (should-not (plist-get emacsvox-eat--paste-echo :start))
      (insert "host$ one\n" (if match "two" "too"))
      (let ((result (emacsvox-eat--submit-paste (point-min) (point-min) (point-max) nil)))
        (if match
            (should (equal result (list :through (point-max) :occupied t)))
          (should-not result)))
      (emacsvox-eat--paste-input nil)
      (should-not emacsvox-eat--paste-echo)
      (should-not emacsvox-eat--paste-ended-at))))

(ert-deftest emacsvox-eat-observer-percentage-replacement ()
  "Recognise a change at the original row without altering the collector marker."
  (with-temp-buffer
    (insert "earlier\nProgress: [ 12%]")
    (let* ((begin (pos-bol))
           (end (point-max))
           (frontier (copy-marker end))
           (anchor (copy-marker end)))
      (should-not (emacsvox-eat--progress-start begin end t frontier "13%"))
      (should-not (emacsvox-eat--progress-start begin end t 1 "Progress: [ 12%]"))
      (let ((seen (emacsvox-eat--progress-start begin end t frontier "Progress: [ 12%]")))
        (goto-char begin)
        (delete-char 4)
        (insert "done")
        (should (= begin (emacsvox-eat--resume-progress-row (plist-get seen :start) anchor frontier)))
        (should (= frontier end))
        (should (= (+ begin 4) (emacsvox-eat--completed-row-end begin end nil)))
        (should-not emacsvox-eat--progress-tail)))))

(ert-deftest emacsvox-eat-observer-reserved-meter-row ()
  "Propose an empty row above a meter and verify its edge before trimming."
  (with-temp-buffer
    (insert "\n12% [###...]")
    (let* ((frontier (copy-marker 2))
           (end (point-max))
           (rows (emacsvox-eat--meter-rows 1 end frontier))
           (tail (emacsvox-eat--output-tail 1 end frontier))
           (seen (emacsvox-eat--progress-start 1 1 tail frontier nil)))
      (should (= 1 (plist-get seen :above)))
      (should (= 2 frontier))
      (should (= 2 (emacsvox-eat--resume-meter-row 1 rows frontier)))
      (should (emacsvox-eat--unconfirmed-meter-p))
      (should (equal "line[###...]" (emacsvox-eat--finish-output-row '("line[###...]" . 4))))
      (emacsvox-eat--observe-meter-width tail 1 end)
      (should-not (emacsvox-eat--unconfirmed-meter-p))
      (should (equal "line" (emacsvox-eat--finish-output-row '("line[###...]" . 4))))
      (emacsvox-eat--clear-meter-evidence)
      (should (equal "line[###...]" (emacsvox-eat--finish-output-row '("line[###...]" . 4)))))))

(provide 'emacsvox-terminal-observer-tests)
;;; emacsvox-terminal-observer-tests.el ends here
