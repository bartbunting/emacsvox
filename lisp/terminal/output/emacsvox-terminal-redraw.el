;;; emacsvox-terminal-redraw.el --- Recover output after terminal repaints  -*- lexical-binding: t; -*-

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

;; A full redraw can displace a live marker. Check its earlier context
;; before recovering it, then scan a bounded number of new rows. Let the
;; shared output boundary exclude input and advance through complete lines.

;;; Code:

(require 'emacsvox-terminal-frontier)
(eval-when-compile (require 'cl-lib))

(defun emacsvox-terminal--resume-at-grid-end ()
  "Resume at the last written row after review or a monitoring change.
A grid can include empty rows below the cursor.  Waiting until the next
redraw would count the first new reply as old."
  (when-let* (((emacsvox-terminal--property :replaces-rows))
              ((not (or emacsvox-terminal--output-skip-row-p
                        (emacsvox-terminal--observation-hold)
                        (emacsvox-terminal--alternate-p))))
              (screen (emacsvox-terminal--retained-display))
              ((not (plist-get screen :review-only)))
              (cursor (emacsvox-terminal--cursor))
              (end (plist-get screen :display-end))
              ((<= (point-min) cursor end (point-max)))
              ((save-excursion
                 (goto-char cursor)
                 (skip-chars-forward "\n" end)
                 (= (point) end))))
    (emacsvox-terminal--anchor cursor)
    (emacsvox-terminal--remember-boundary)
    (emacsvox-terminal--remember-redraw-history screen)))

(defun emacsvox-terminal--preserved-rows-end (limit)
  "Find the end of unchanged complete rows in the previous grid up to LIMIT.
Ghostel line mode can replace the whole buffer to rewrite one status row.
That moves markers to the beginning of scrollback and invalidates the
fingerprint at the old cursor.  Verify scrollback separately in case
even the first visible row changed.  Stop at the first changed row."
  (when-let* ((screen (emacsvox-terminal--retained-display))
              (start (plist-get screen :display-beginning))
              (rows (plist-get screen :rows))
              ((<= (point-min) start limit (point-max)))
              ((or (= start (point-min))
                   (equal emacsvox-terminal--redraw-history
                          (emacsvox-terminal--boundary-fingerprint start)))))
    (cl-loop with end = start
             for row in rows
             for newline = (+ end (length row))
             while (and (< newline limit) (eq (char-after newline) ?\n)
                        (equal row (buffer-substring-no-properties end newline)))
             do (setq end (1+ newline))
             finally return end)))

(defun emacsvox-terminal--restore-boundary (limit)
  "Recover a displaced marker up to LIMIT using the last verified text."
  (when-let* ((saved emacsvox-terminal--redraw-boundary)
              ((eq (emacsvox-terminal--boundary-marker saved) emacsvox-terminal--output-frontier))
              (end (emacsvox-terminal--boundary-position saved))
              ((< emacsvox-terminal--output-frontier end))
              (resume (or (emacsvox-terminal--verified-boundary saved end limit)
                          (emacsvox-terminal--preserved-rows-end (min end limit))))
              ((> resume emacsvox-terminal--output-frontier)))
    (emacsvox-terminal--anchor resume)))

(defun emacsvox-terminal--skip-marked-input (limit marked-p)
  "Pass over command rows ending by LIMIT where MARKED-P identifies input.
A bracketed paste or an Emacs draft can span several hard breaks.
Leave an unfinished input row anchored until its echo is complete."
  (save-excursion
    (goto-char emacsvox-terminal--output-frontier)
    (while (and (< (point) limit)
                (funcall marked-p (point)))
      (if (search-forward "\n" limit 'move)
          (emacsvox-terminal--resume-redraw (point))
        (emacsvox-terminal--await-row-end)))))

(defconst emacsvox-terminal--scan-limit (* 32 1024)
  "Characters to examine per burst before sampling the last complete rows.
Ordered output scales this budget with its larger speech queue.")

(defun emacsvox-terminal--collect-redraw (cursor width prompt marked-p)
  "Collect completed rows from a whole-screen repaint up to CURSOR.
Use WIDTH to join wraps.  Exclude the PROMPT start and any input rows
identified by MARKED-P at their first character.
A single native redraw can replace all of scrollback.  Bound the work
before inspecting individual cells, even if a command has no line limit."
  (let ((limit (or prompt cursor))
        (from (marker-position emacsvox-terminal--output-frontier)))
    (emacsvox-terminal--begin-redraw)
    (when (< limit from)
      (emacsvox-terminal--anchor limit))
    (when (> (- limit from) (emacsvox-terminal--burst-limit emacsvox-terminal--scan-limit))
      (save-excursion
        (goto-char limit)
        (forward-line (- (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-lines)))
        (when (> (point) from)
          (emacsvox-terminal--mark-output-truncated)
          (emacsvox-terminal--forget-wrap)
          (emacsvox-terminal--resume-redraw (point)))))
    (when-let* ((end (emacsvox-terminal--repainted-paste-end emacsvox-terminal--output-frontier limit)))
      (emacsvox-terminal--anchor end))
    (emacsvox-terminal--clear-submitted-paste)
    (unless (emacsvox-terminal--matching-paste-p)
      (emacsvox-terminal--skip-marked-input limit marked-p))
    (emacsvox-terminal--collect-rows limit width t)
    (cond
     (prompt (emacsvox-terminal--resume-redraw prompt))
     ((and (not emacsvox-terminal--output-skip-row-p)
           (not (emacsvox-terminal--matching-paste-p))
           (< emacsvox-terminal--output-frontier limit))
      (emacsvox-terminal--preview-through limit)))))

(defun emacsvox-terminal--check-redrawn-echo (cursor width)
  "Release submitted input after a hard break on a redrawn grid.
An alternate screen has no ordinary output marker.  Locate the old
cursor row in the new grid because replacing text can move a marker
back to the start of the display.  A cursor move to a multiplexer
field alone cannot end input.  Wait for a shell submission."
  (when-let* ((emacsvox-terminal--output-skip-row-p)
              (emacsvox-terminal--alternate-submission)
              ((not (emacsvox-terminal--protected-row-p)))
              (screen (emacsvox-terminal--retained-display))
              ((not (plist-get screen :review-only)))
              ((eql width (car (plist-get screen :size))))
              (start (plist-get screen :display-beginning))
              (row (plist-get screen :cursor-row))
              ((<= (point-min) start cursor)))
    (save-excursion
      (goto-char start)
      (when (zerop (forward-line row))
        (emacsvox-terminal--end-echo-at-break (point) cursor width nil)))))

(defun emacsvox-terminal--observe-redraw (cursor width alternate &optional prompt marked-p)
  "Collect text up to CURSOR on a grid of WIDTH columns that replaces rows.
ALTERNATE hands output to the active application.  Only release the
ordinary output boundary on entry, preserving subsequent pane replies.
PROMPT and MARKED-P identify shell marks when the terminal supplies them."
  (let ((previous (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)))
    (cond
     (alternate
      (if previous
          (emacsvox-terminal--check-redrawn-echo cursor width)
        ;; Switching grids ends the launch command's input row.  Otherwise
        ;; each update in the new pane looks like another echo of that key.
        (when (eq alternate t)
          (emacsvox-terminal--forget-input-echo (emacsvox-terminal--protected-row-p)))
        (emacsvox-terminal--clear-output-frontier)))
     ((emacsvox-terminal--automatic-eligible-p)
      (if (or previous (not emacsvox-terminal--output-frontier))
          (emacsvox-terminal--resume-redraw (or prompt cursor))
        (emacsvox-terminal--restore-boundary (or prompt cursor))
        (emacsvox-terminal--collect-redraw cursor width prompt (or marked-p #'ignore)))
      (emacsvox-terminal--remember-boundary)))))

(provide 'emacsvox-terminal-redraw)
;;; emacsvox-terminal-redraw.el ends here
