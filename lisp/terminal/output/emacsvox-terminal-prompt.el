;;; emacsvox-terminal-prompt.el --- Recognise visible terminal prompts  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Identify the caller and the visible part of an input row.  Inspect only
;; redacted views.  Keep command delivery stricter than speech recognition.

;;; Code:

(require 'emacsvox-terminal-snapshot)

(defun emacsvox-terminal--alternate-login-prompt-p (prompt)
  "Whether PROMPT includes a login name, host and absolute or home directory."
  (string-match-p (rx string-start (+ (not (any blank "@"))) "@"
                      (+ (not (any blank ":"))) ":" (or "/" "~"))
                  prompt))

(defconst emacsvox-terminal--shell-history-prefix
  (rx string-start
      (optional (not (any digit blank "$#%>❯")) (* (not (any blank "$#%>❯"))))
      (any "$#%❯") (+ blank))
  "Start of a simple shell command, excluding percentages and continuations.")

(defun emacsvox-terminal--ssh-prompt-p (prompt history)
  "Check for a change to PROMPT after a visible SSH login in HISTORY.
Only the nearest different shell can introduce the new prompt.  Ignore
commands with a remote program or shell operators after the destination."
  (when (string-match-p (concat emacsvox-terminal--shell-history-prefix (rx string-end)) prompt)
    (when-let* ((line (seq-find
                       (lambda (row)
                         (and (not (string-prefix-p prompt row))
                              (string-match-p emacsvox-terminal--shell-history-prefix row)))
                       (reverse history))))
      (let ((case-fold-search nil))
        (string-match-p
         (concat emacsvox-terminal--shell-history-prefix
                 (rx "ssh" (+ blank)
                     (* "-" (or (+ (any "46AaqtTXxY"))
                                (seq (any "ilp") (* blank) (+ (any alnum "_.@~/-"))))
                        (+ blank))
                     (any alnum "_") (* (any alnum "_.@-")) (* blank) string-end))
         line)))))

(defun emacsvox-terminal--alternate-prompt-consistent-p (prompt history &optional sending)
  "Check PROMPT against the earliest visible command in HISTORY.
Repeated answers must not outweigh evidence of a different shell.
A visible SSH login can explain a new prompt for speech only.  When
SENDING input, keep the original check against the entire history."
  (and (not (equal (string-trim prompt) ">"))
       (or (emacsvox-terminal--alternate-login-prompt-p prompt)
           (let ((first (seq-find
                         (lambda (line)
                           (or (string-prefix-p prompt line)
                               (string-match-p emacsvox-terminal--shell-history-prefix line)))
                         history)))
             (or (not first) (string-prefix-p prompt first)
                 (and (not sending) (emacsvox-terminal--ssh-prompt-p prompt history)))))))

(defun emacsvox-terminal--application-tail (line &optional column)
  "Strip stale right-hand preview padding from a confirmed return LINE.
Preserve spaces up to the shell cursor COLUMN when it is known."
  (if (string-match (rx (* blank) (or (seq "╰" (+ "─") "╯") (seq (+ "─") "┘"))
                        (* blank) string-end)
                    line)
      (let ((cut (match-beginning 0)))
        (substring line 0 (max cut (or (and column (emacsvox-terminal--column-index line column)) 0))))
    line))

(defun emacsvox-terminal--resumed-field (old new candidate)
  "Locate a shell prompt in NEW drawn over an application in OLD.
CANDIDATE pairs the offset found by a reader with the calling
prompt. Check the unchanged prefix and cursor before accepting the
prompt. Retain the offset as more characters appear after it."
  (when-let* ((row (plist-get new :cursor-row))
              ((emacsvox-terminal--visible-cursor-p new))
              ((equal (plist-get old :size) (plist-get new :size)))
              ((equal (plist-get old :generation) (plist-get new :generation)))
              (prior (nth row (plist-get old :rows)))
              (line (nth row (plist-get new :rows)))
              (continued (or (and (eql row (plist-get old :cursor-row))
                                  (plist-get old :shell-start))
                             candidate))
              (cut (car continued))
              ((<= 0 cut (length prior)))
              (prefix (concat (substring prior 0 cut) (cdr continued)))
              ((string-prefix-p prefix line))
              ((or (plist-get old :shell-start)
                   (= (string-width prefix) (plist-get new :cursor-column)))))
    continued))

(defun emacsvox-terminal--shell-line (screen line)
  "Return LINE as used by the shell in SCREEN after a confirmed handover."
  (if (and line (plist-get screen :shell-start))
      (emacsvox-terminal--application-tail line (plist-get screen :cursor-column))
    line))

(defun emacsvox-terminal--shell-command-line (screen row &optional before)
  "Return ROW for command comparison, ignoring visible padding after input.
After a full-screen application, even a short command can fill the
whole display width with spaces.  For an echo that may have scrolled,
use BEFORE for the original cursor and SCREEN for the current cells."
  (let* ((origin (or before screen))
         (line (emacsvox-terminal--shell-line origin (nth row (plist-get screen :rows)))))
    (if-let* ((line)
              ((string-suffix-p " " line))
              (column (plist-get origin :cursor-column))
              ((not (plist-get origin :cursor-past-margin)))
              ((emacsvox-terminal--visible-cursor-p origin))
              ((eql (string-width line) (car (plist-get screen :size))))
              (end (emacsvox-terminal--column-index line column))
              ((< end (length line)))
              ((not (string-match-p "[^ ]" line end)))
              (start (emacsvox-terminal--snapshot-row-start screen row))
              ((not (emacsvox-terminal--snapshot-range-concealed-p screen start (+ start (length line))))))
        (substring line 0 end)
      line)))

(defun emacsvox-terminal--alternate-prompt (screen &optional command sending)
  "Return a shell-like prompt ending at the visible cursor in SCREEN.
If COMMAND is given, require it between the prompt and the cursor.
SENDING means the caller may send input based on the result.
Require an unobstructed row.  A divider or text beyond the cursor
could belong to another pane."
  (when-let* (((emacsvox-terminal--visible-cursor-p screen))
              ((not (or (plist-get screen :reader-field) (plist-get screen :cursor-past-margin))))
              (row (plist-get screen :cursor-row))
              (input (if (and command (not sending))
                         (emacsvox-terminal--shell-command-line screen row)
                       (emacsvox-terminal--shell-line screen (nth row (plist-get screen :rows)))))
              (cursor (plist-get screen :cursor-column))
              ((or (not command)
                   (and (= cursor (string-width input))
                        (string-suffix-p command input))))
              (line (if command (string-remove-suffix command input) input))
              (column (if command (- cursor (string-width command)) cursor))
              ((not (string-match-p "[│┃║|]" line)))
              (prefix (string-trim-right line))
              ((string-match-p (rx (any "$#%>❯") string-end) prefix))
              ((<= (string-width prefix) column (string-width line)))
              (start (or (car (plist-get screen :shell-start)) 0))
              ((< start (length prefix)))
              (prompt (substring line start (+ (length prefix) (- column (string-width prefix))))))
    (when (emacsvox-terminal--alternate-prompt-consistent-p
           prompt (seq-take (plist-get screen :rows) row) sending)
      prompt)))

(defun emacsvox-terminal--visible-invocation-p (rows top row prompt program)
  "Check the nearest command in ROWS between TOP and ROW for PROMPT and PROGRAM."
  (when-let* ((command (seq-find (lambda (text) (string-match-p emacsvox-terminal--shell-history-prefix text))
                                 (reverse (emacsvox-terminal--list-slice rows top row))))
              ((string-prefix-p prompt command)))
    (equal program (car (split-string (substring command (length prompt)))))))

(defun emacsvox-terminal--restored-shell-prompt (screen area footer &optional program)
  "Find a simple ready prompt in AREA of SCREEN after a control exits.
Accept a prompt replacing the control's FOOTER or repeating the
prompt on the line above. Across intervening output, require that
the nearest command at that prompt invoked PROGRAM."
  (when-let* ((prompt (emacsvox-terminal--alternate-prompt screen))
              ((string-match-p (concat emacsvox-terminal--shell-history-prefix (rx string-end)) prompt))
              (row (plist-get screen :cursor-row))
              (rows (plist-get screen :rows))
              (top (plist-get area :top)))
    (when (or (= row footer)
              (when-let* (((< top row)) (line (nth (1- row) rows)))
                (or (and (string-prefix-p prompt line)
                         (not (string-blank-p (substring line (length prompt)))))
                    (and program (emacsvox-terminal--visible-invocation-p rows top row prompt program)))))
      prompt)))

(defun emacsvox-terminal--shell-input-start (screen)
  "Return the character offset after the shell prompt in SCREEN's cursor row.
Unlike a submitted command the cursor can be in the middle of the row."
  (when-let* (((emacsvox-terminal--visible-cursor-p screen))
              ((not (plist-get screen :activity)))
              ((not (plist-get screen :activity-exit)))
              (row (plist-get screen :cursor-row))
              (line (nth row (plist-get screen :rows)))
              (column (plist-get screen :cursor-column))
              (start (or (car (plist-get screen :shell-start)) 0))
              (end (if-let* ((field (plist-get (plist-get screen :reader-field) :prefix)))
                       (and (string-prefix-p field line) (length field))
                     (and (string-match (rx (any "$#%>❯") blank) line start)
                          (match-end 0))))
              ((>= column (string-width (substring line 0 end))))
              (prompt (substring line start end)))
    (and (not (string-match-p "[│┃║|]" prompt))
         (or (plist-get screen :reader-field)
             (emacsvox-terminal--alternate-prompt-consistent-p prompt (seq-take (plist-get screen :rows) row)))
         end)))

(defun emacsvox-terminal--shell-editing-row-p (screen)
  "Whether the cursor in SCREEN is editing a recognisable shell field."
  (not (null (emacsvox-terminal--shell-input-start screen))))

(defun emacsvox-terminal--alternate-shell-input (screen)
  "Return visible single-line input after a recognised prompt in SCREEN."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row))
              ((string-match (rx (any "$#%>❯") (+ blank)
                                 (group (+ nonl)) string-end)
                             line (car (plist-get screen :shell-start))))
              (input (match-string 1 line))
              ((not (string-match-p "[│┃║|]" input)))
              ((emacsvox-terminal--alternate-prompt screen input)))
    input))

(defun emacsvox-terminal--calling-shell (screen)
  "Identify the shell in SCREEN without saving its command.
Keep the prompt, the submitted row number and a fingerprint of that row.
Require the same command and prompt before speaking intervening results."
  (when-let* ((rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              (line (nth row rows))
              (pattern (rx string-start (group (*? anything) (any "$#%❯") (+ blank)) (not blank)))
              ;; Screen can pad earlier output to the full terminal width.
              ;; Prefer the current command before trying a wrapped one.
              (first (or (and (string-match-p pattern line) line)
                         (when-let* (((> row 0)) (prior (nth (1- row) rows)))
                           (and (= (string-width prior) (car (plist-get screen :size)))
                                (or (not (string-blank-p line)) (not (string-suffix-p " " prior)))
                                prior))))
              ((string-match pattern first))
              (prompt (match-string 1 first))
              ((emacsvox-terminal--alternate-prompt-consistent-p prompt (seq-take rows row))))
    ;; Bash can move to the next empty row after filling the last
    ;; column. The returning prompt can occupy that same empty row.
    (if (and (zerop (plist-get screen :cursor-column)) (string-blank-p line))
        (list :prompt prompt :row (1- row) :fingerprint (secure-hash 'sha256 first))
      (list :prompt prompt :row row :fingerprint (secure-hash 'sha256 line)))))

(provide 'emacsvox-terminal-prompt)
;;; emacsvox-terminal-prompt.el ends here
