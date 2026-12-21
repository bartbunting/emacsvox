;;; emacsvox-terminal-partial.el --- Assemble wrapped and unfinished terminal rows  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
;; URL: https://github.com/bartbunting/emacsvox

;; This file is part of Emacsvox.
;;
;; Emacsvox is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.
;;
;; Emacsvox is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with Emacsvox.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Use adapter cell boundaries and shell marks while rows are visible.
;; A preview can change on each redraw. Charge its text to the completed
;; lines only when the display settles.

;;; Code:

(require 'emacsvox-terminal-lines)
(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-marked-prompt)

(defvar emacsvox-eat-running-output)

(defvar-local emacsvox-terminal--output-partial nil
  "Redacted (TEXT . TRUNCATED) through the last soft break.")

(defvar-local emacsvox-terminal--unfinished-output nil
  "Cached unfinished output: bounded redacted text, truncation flag, end marker.")

(defun emacsvox-terminal--clear-unfinished-output ()
  "Discard the bounded unfinished row and its owned end marker."
  (when emacsvox-terminal--unfinished-output
    (set-marker (nth 2 emacsvox-terminal--unfinished-output) nil))
  (setq emacsvox-terminal--unfinished-output nil))

(defun emacsvox-terminal--forget-wrap ()
  "Drop the prefix carried across a soft break."
  (setq emacsvox-terminal--output-partial nil))

(defun emacsvox-terminal--partial-output-p ()
  "Whether a soft break has carried any text into this row."
  (not (string-empty-p (or (car emacsvox-terminal--output-partial) ""))))

(defun emacsvox-terminal--output-fragment (begin end &optional preview)
  "Read BEGIN through END after the preceding soft wraps.
Return (TEXT . TRUNCATED) or nil for a prompt-only row. Give a
PREVIEW its own budget until the unfinished row is identified."
  (let* ((pieces (emacsvox-terminal--output-pieces begin end))
         (prefix (car emacsvox-terminal--output-partial))
         (clipped (cdr emacsvox-terminal--output-partial))
         (room (max 0 (- (emacsvox-terminal--line-room
                          (or preview (eq emacsvox-eat-running-output 'latest)))
                         (length prefix)))))
    (when (or pieces (emacsvox-terminal--partial-output-p)
              ;; Count a real blank line, even though it contains no pieces.
              (and (= begin end) (null emacsvox-terminal--prompt-ranges)))
      (dolist (piece pieces)
        (let* ((visible (emacsvox-terminal--visible-output (car piece) (cdr piece) room))
               (text (car visible)))
          (setq prefix (concat prefix (emacsvox-terminal--sanitize-output-row text))
                clipped (or clipped (cdr visible))
                room (- room (length text)))))
      (cons (or prefix "") clipped))))

(defun emacsvox-terminal--collect-output-row (begin end wrapped)
  "Extend a WRAPPED row from BEGIN to END or commit the full logical line."
  (when-let* ((row (emacsvox-terminal--output-fragment begin end)))
    (if wrapped
        (setq emacsvox-terminal--output-partial row)
      (unless (emacsvox-terminal--progress-bar-p (car row))
        (emacsvox-terminal--retain-output-row
         (car row) (cdr row) (emacsvox-terminal--meter-fill-start begin end (car row))))
      (emacsvox-terminal--forget-wrap))))

(defun emacsvox-terminal--cache-row (begin end)
  "Preview an unfinished row from BEGIN to END, returning nil for a prompt.
A progress bar can still be repainted. Leave its boundary unconsumed."
  (when-let* ((row (emacsvox-terminal--output-fragment begin end 'preview)))
    (unless (emacsvox-terminal--progress-bar-p (car row))
      (setq emacsvox-terminal--unfinished-output (list (car row) (cdr row) (copy-marker end))))
    t))

(defun emacsvox-terminal--unfinished-text ()
  "Return the redacted preview, or nil when the cursor row is excluded."
  (car emacsvox-terminal--unfinished-output))

(defun emacsvox-terminal--preview-prompt (prompt)
  "Return PROMPT if it ends the complete, untruncated preview."
  (and prompt (not (cadr emacsvox-terminal--unfinished-output))
       (string-suffix-p prompt (emacsvox-terminal--unfinished-text)) prompt))

(defun emacsvox-terminal--unfinished-end ()
  "Return the numeric end of the preview without lending out the marker."
  (when emacsvox-terminal--unfinished-output
    (marker-position (nth 2 emacsvox-terminal--unfinished-output))))

(defun emacsvox-terminal--finish-preview (separate &optional prompt)
  "Count the preview once unless it needs SEPARATE feedback.
Exclude a confirmed PROMPT at its end.  Output before that prompt
may already have been read in an earlier update."
  (when emacsvox-terminal--unfinished-output
    (unless separate
      (let ((text (car emacsvox-terminal--unfinished-output)))
        (when prompt (setq text (string-remove-suffix prompt text)))
        (unless (and prompt (string-empty-p text))
          (emacsvox-terminal--retain-output-row text (cadr emacsvox-terminal--unfinished-output)))))
    (emacsvox-terminal--forget-wrap)
    (emacsvox-terminal--clear-unfinished-output)))

(defun emacsvox-terminal--output-pending-p ()
  "Whether a completed line or an unfinished preview awaits settlement."
  (or (> (emacsvox-terminal--completed-count) 0) (not (null emacsvox-terminal--unfinished-output))))

(provide 'emacsvox-terminal-partial)
;;; emacsvox-terminal-partial.el ends here
