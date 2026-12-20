;;; emacsvox-terminal-sample.el --- A test-only list reader  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'seq)

(defun emacsvox-terminal-sample--observe (screen area _evidence)
  "Read the selected item from a two-row list in AREA of SCREEN."
  (let* ((rows (nthcdr (plist-get area :top) (plist-get screen :rows)))
         (items (list (nth 1 rows) (nth 2 rows))))
    (when (and (equal (car rows) "Sample list")
               (>= (- (plist-get area :bottom) (plist-get area :top)) 3))
      (let ((selected (seq-filter (lambda (line) (and line (string-prefix-p "> " line))) items)))
        (if (= (length selected) 1)
            (list :kind 'sample :selection-id (substring (car selected) 2))
          '(:kind sample :incomplete t))))))

(defun emacsvox-terminal-sample--key (_activity _event _action direction)
  "Follow vertical movement in DIRECTION."
  (when (memq direction '(up down)) 'move))

(defun emacsvox-terminal-sample--result (before after operation)
  "Report a confirmed selection AFTER an OPERATION relative to BEFORE."
  (let ((item (plist-get after :selection-id)))
    (when (or (eq operation 'open) (not (equal item (plist-get before :selection-id))))
      item)))

(defun emacsvox-terminal-sample--describe (activity _screen)
  "Give the selection in ACTIVITY extra context during explicit review."
  (concat "Selected " (plist-get activity :selection-id)))

(provide 'emacsvox-terminal-sample)
;;; emacsvox-terminal-sample.el ends here
