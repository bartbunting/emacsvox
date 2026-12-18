;;; emacsvox-eat-shell.el --- Shell prompts and visible replies  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop eat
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

;; Track the command, new complete rows and the prompt within one active
;; view.  The coordinator supplies evidence about input and eligibility.

;;; Code:

(require 'emacsvox-eat-layout)
(require 'emacsvox-eat-question)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-eat--alternate-submission nil
  "Redacted screen for one foreground shell reply.")

(defun emacsvox-eat--expect-shell-reply (screen &optional prompt)
  "Keep SCREEN as the boundary of the next reply or redraw of PROMPT."
  (setq emacsvox-eat--alternate-submission
        (if prompt (cons :clear-prompt (cons prompt screen)) screen)))

(defun emacsvox-eat--cancel-submission ()
  "Release the pending shell reply."
  (setq emacsvox-eat--alternate-submission nil))

(defun emacsvox-eat--alternate-login-prompt-p (prompt)
  "Whether PROMPT includes a login name, host and absolute or home directory."
  (string-match-p (rx string-start (+ (not (any blank "@"))) "@"
                      (+ (not (any blank ":"))) ":" (or "/" "~"))
                  prompt))

(defconst emacsvox-eat--shell-history-prefix
  (rx string-start
      (optional (not (any digit blank "$#%>❯")) (* (not (any blank "$#%>❯"))))
      (any "$#%❯") (+ blank))
  "Start of a simple shell command, excluding percentages and continuations.")

(defun emacsvox-eat--ssh-prompt-p (prompt history)
  "Check for a change to PROMPT after a visible SSH login in HISTORY.
Only the nearest different shell can introduce the new prompt.  Ignore
commands with a remote program or shell operators after the destination."
  (when (string-match-p (concat emacsvox-eat--shell-history-prefix (rx string-end)) prompt)
    (when-let* ((line (seq-find
                       (lambda (row)
                         (and (not (string-prefix-p prompt row))
                              (string-match-p emacsvox-eat--shell-history-prefix row)))
                       (reverse history))))
      (let ((case-fold-search nil))
        (string-match-p
         (concat emacsvox-eat--shell-history-prefix
                 (rx "ssh" (+ blank)
                     (* "-" (or (+ (any "46AaqtTXxY"))
                                (seq (any "ilp") (* blank) (+ (any alnum "_.@~/-"))))
                        (+ blank))
                     (any alnum "_") (* (any alnum "_.@-")) (* blank) string-end))
         line)))))

(defun emacsvox-eat--alternate-prompt-consistent-p (prompt history &optional sending)
  "Check PROMPT against the earliest visible command in HISTORY.
Repeated answers must not outweigh evidence of a different shell.
A visible SSH login can explain a new prompt for speech only.  When
SENDING input, keep the original check against the entire history."
  (and (not (equal (string-trim prompt) ">"))
       (or (emacsvox-eat--alternate-login-prompt-p prompt)
           (let ((first (seq-find
                         (lambda (line)
                           (or (string-prefix-p prompt line)
                               (string-match-p emacsvox-eat--shell-history-prefix line)))
                         history)))
             (or (not first) (string-prefix-p prompt first)
                 (and (not sending) (emacsvox-eat--ssh-prompt-p prompt history)))))))

(defun emacsvox-eat--application-tail (line &optional column)
  "Strip stale right-hand preview padding from a confirmed return LINE.
Preserve spaces up to the shell cursor COLUMN when it is known."
  (if (string-match (rx (* blank) (or (seq "╰" (+ "─") "╯") (seq (+ "─") "┘"))
                        (* blank) string-end)
                    line)
      (let ((cut (match-beginning 0)))
        (substring line 0 (max cut (or (and column (emacsvox-eat--column-index line column)) 0))))
    line))

(defun emacsvox-eat--shell-line (screen line)
  "Return LINE as used by the shell in SCREEN after a confirmed handover."
  (if (and line (plist-get screen :shell-start))
      (emacsvox-eat--application-tail line (plist-get screen :cursor-column))
    line))

(defun emacsvox-eat--alternate-prompt (screen &optional command sending)
  "Return a shell-like prompt ending at the visible cursor in SCREEN.
If COMMAND is given, require it between the prompt and the cursor.
SENDING means the caller may send input based on the result.
Require an unobstructed row.  A divider or text beyond the cursor
could belong to another pane."
  (when-let* (((not (eq (plist-get screen :cursor-type) :invisible)))
              ((not (plist-get screen :cursor-past-margin)))
              (row (plist-get screen :cursor-row))
              (input (emacsvox-eat--shell-line screen (nth row (plist-get screen :rows))))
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
    (when (emacsvox-eat--alternate-prompt-consistent-p
           prompt (seq-take (plist-get screen :rows) row) sending)
      prompt)))

(defun emacsvox-eat--shell-input-start (screen)
  "Return the character offset after the shell prompt in SCREEN's cursor row.
Unlike a submitted command the cursor can be in the middle of the row."
  (when-let* (((not (eq (plist-get screen :cursor-type) :invisible)))
              ((not (plist-get screen :activity)))
              ((not (plist-get screen :activity-exit)))
              (row (plist-get screen :cursor-row))
              (line (nth row (plist-get screen :rows)))
              (column (plist-get screen :cursor-column))
              (start (or (car (plist-get screen :shell-start)) 0))
              ((string-match (rx (any "$#%>❯") blank) line start))
              (end (match-end 0))
              ((>= column (string-width (substring line 0 end))))
              (prompt (substring line start end)))
    (and (not (string-match-p "[│┃║|]" prompt))
         (emacsvox-eat--alternate-prompt-consistent-p prompt (seq-take (plist-get screen :rows) row))
         end)))

(defun emacsvox-eat--shell-editing-row-p (screen)
  "Whether the cursor in SCREEN is editing a recognisable shell field."
  (not (null (emacsvox-eat--shell-input-start screen))))

(defun emacsvox-eat--alternate-shell-input (screen)
  "Return visible single-line input after a recognised prompt in SCREEN."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-eat--shell-line screen (nth row (plist-get screen :rows))))
              ((string-match (rx (any "$#%>❯") (+ blank)
                                 (group (+ nonl)) string-end)
                             line (car (plist-get screen :shell-start))))
              (input (match-string 1 line))
              ((not (string-match-p "[│┃║|]" input)))
              ((emacsvox-eat--alternate-prompt screen input)))
    input))

(defun emacsvox-eat--scroll-position-p (before after area end)
  "Whether END is at the scrolling edge of AREA in AFTER.
A program can reserve the last row for a meter.  If that row
clears, require a visible meter in BEFORE or a confirmed return
to the calling prompt.  A short job may redraw only once."
  (let* ((last (1- (plist-get area :bottom)))
         (line (nth last (plist-get after :rows)))
         (start (plist-get before :cursor-row))
         (old (plist-get before :rows)))
    (cond
     ((= end last) t)
     ((/= end (1- last)) nil)
     ((emacsvox-eat--progress-bar-p line) t)
     ((not (string-blank-p (or line ""))) nil)
     ((and (= end start) (emacsvox-eat--progress-bar-p (nth last old))) t)
     (t (when-let* ((prompt (emacsvox-eat--alternate-prompt after)))
          (equal prompt (emacsvox-eat--reply-prompt before (nth start old))))))))

(defun emacsvox-eat--running-boundary (before after area)
  "Find the last completed row of BEFORE still visible in AFTER.
Compare only completed rows in the same AREA.  Ignore the unfinished
cursor row, the multiplexer status and any meter below the cursor.
Allow scrolling at the bottom, including above a reserved status row."
  (when-let* ((top (plist-get area :top))
              (bottom (plist-get area :bottom))
              (start (plist-get before :cursor-row))
              (end (plist-get after :cursor-row))
              ((and (< top end bottom)
                    (equal (plist-get before :size) (plist-get after :size))
                    (emacsvox-eat--same-area-p (emacsvox-eat--application-area before) area)))
              (old (emacsvox-eat--list-slice (plist-get before :rows) top start))
              (new (emacsvox-eat--list-slice (plist-get after :rows) top end))
              (overlap (emacsvox-eat--suffix-prefix-row-overlap old new))
              ((or (= (+ top overlap) start) (emacsvox-eat--scroll-position-p before after area end)))
              ((seq-some (lambda (line) (not (string-blank-p line))) (seq-take new overlap)))
              ;; Do not read text that was already below the cursor.
              ((seq-every-p #'string-blank-p
                            (seq-take (nthcdr (1+ start) (plist-get before :rows))
                                      (max 0 (- end start 1))))))
    (1- (+ top overlap))))

(defun emacsvox-eat--alternate-command-row (before after area)
  "Find the submitted row from BEFORE on the new screen AFTER.
Allow a final echo to extend the input row.  When the shell scrolls,
require surviving history above the command and a cursor near the bottom.
Use only the application AREA so a clock can change independently."
  (when-let* ((top (plist-get area :top))
              (bottom (plist-get area :bottom))
              (start (plist-get before :cursor-row))
              (end (plist-get after :cursor-row))
              ((and (<= top start (1- bottom)) (<= top end (1- bottom))))
              (old (plist-get before :rows))
              (new (plist-get after :rows))
              (input (emacsvox-eat--shell-line before (nth start old)))
              ((not (string-blank-p input)))
              (row (+ top (emacsvox-eat--suffix-prefix-row-overlap
                           (emacsvox-eat--list-slice old top start)
                           (emacsvox-eat--list-slice new top end))))
              ((or (= row start)
                   (and (> row top)
                        (if (emacsvox-eat--alternate-feedback-p 'automatic area)
                            (emacsvox-eat--scroll-position-p before after area end)
                          (and (>= end start) (>= end (- (cdr (plist-get after :size)) 2)))))))
              (echo (emacsvox-eat--shell-line before (nth row new)))
              ;; A scrolled question can lose the space for an empty
              ;; answer.  Require the entire field up to that space.
              ((or (string-prefix-p input echo)
                   (when-let* (((< row start))
                               (field (plist-get (plist-get before :reply-question) :end)))
                     (and (= field (length echo))
                          (equal echo (string-trim-right input))))))
              ;; A wrapped input could otherwise be read back as output.
              ((< (string-width echo) (car (plist-get after :size))))
              ((seq-every-p #'string-blank-p
                            (seq-take (nthcdr (1+ start) old) (max 0 (- end start))))))
    row))

(defun emacsvox-eat--reply-boundary (before after area)
  "Locate the command or latest completed row in AREA from BEFORE in AFTER."
  (if (plist-get before :running-prompt)
      (emacsvox-eat--running-boundary before after area)
    (emacsvox-eat--alternate-command-row before after area)))

(defun emacsvox-eat--check-alternate-display (old new)
  "Keep the pending reply only across compatible OLD and NEW displays.
An Emacs window can change the height while a shell is answering.
For alternate screens, require the same width and the same rows through
the command, even if the window closes before the prompt returns."
  (let* ((before emacsvox-eat--alternate-submission)
         (previous (plist-get old :size))
         (size (plist-get new :size)))
    (cond
     ((or (and (not (plist-get new :alternate-screen))
               (plist-get old :alternate-screen))
          (not (equal (car previous) (car size))))
      (emacsvox-eat--cancel-submission))
     ;; A direct clear erases its command.  Once the shell has started
     ;; answering, a height change that preserves the entire display
     ;; and cursor leaves that reply intact.
     ((and (plist-get before :clear-prompt)
           (not (plist-get new :alternate-screen))
           (not (equal previous size))
           (not (equal (plist-get before :text) (plist-get old :text)))
           (equal (plist-get old :text) (plist-get new :text))
           (eql (plist-get old :cursor-offset) (plist-get new :cursor-offset)))
      nil)
     ((or (plist-get before :height-changed) (not (equal previous size)))
      (let* ((count (1+ (plist-get before :cursor-row)))
             (rows (seq-take (plist-get before :rows) count)))
        ;; Keep the stricter condition local to the pending reply.
        (setq emacsvox-eat--alternate-submission
              (when (and (equal rows (seq-take (plist-get old :rows) count))
                         (equal rows (seq-take (plist-get new :rows) count)))
                (if (plist-get before :height-changed) before
                  (append '(:height-changed t) before)))))))))

(defun emacsvox-eat--clear-redraw-prompt (before screen)
  "Return the prompt from BEFORE if SCREEN shows its full or partial redraw.
After clear, only the first application row can contain text."
  (when-let* ((prompt (plist-get before :clear-prompt))
              ((not (plist-get before :height-changed)))
              ((eq (plist-get before :alternate-screen) (plist-get screen :alternate-screen)))
              (area (emacsvox-eat--application-area screen))
              (row (plist-get screen :cursor-row))
              ((= row (plist-get area :top)))
              (rows (plist-get screen :rows))
              (line (nth row rows))
              ((string-prefix-p (string-trim-right line) prompt))
              ((seq-every-p #'string-blank-p
                            (seq-take (nthcdr (1+ row) rows)
                                      (- (plist-get area :bottom) row 1)))))
    prompt))

(defun emacsvox-eat--reply-prompt (before echo)
  "Return the calling shell prompt for the command or answer echoed in ECHO."
  (or (plist-get before :running-prompt)
      (plist-get (plist-get before :reply-question) :prompt)
      (when-let* ((start (emacsvox-eat--shell-input-start before))
                  ((and (< start (length echo)) (not (string-blank-p (substring echo start))))))
        (substring echo (or (car (plist-get before :shell-start)) 0) start))))

(defun emacsvox-eat--running-area-p (before screen area)
  "Whether SCREEN can extend a pending reply from BEFORE in AREA."
  (and (not (or (plist-get before :clear-prompt)
                (plist-get before :height-changed) (plist-get screen :activity)
                (plist-get screen :activity-exit) (plist-get screen :mux-control)
                (eq (plist-get screen :cursor-type) :invisible)))
       (emacsvox-eat--alternate-feedback-p 'automatic area)
       (emacsvox-eat--same-area-p (emacsvox-eat--application-area before) area)))

(defun emacsvox-eat--running-delay (screen maximum)
  "Adjust settling time for an active shell in SCREEN, up to MAXIMUM.
Finish a group before scrolling can erase the whole pane.  Allow the
first partial line time to complete a question and its explanation."
  (when-let* ((before emacsvox-eat--alternate-submission)
              ((plist-get screen :alternate-screen))
              (area (emacsvox-eat--application-area screen))
              ((emacsvox-eat--running-area-p before screen area))
              (row (emacsvox-eat--reply-boundary before screen area))
              (end (plist-get screen :cursor-row))
              ((< (1+ row) end))
              ((not (or (emacsvox-eat--alternate-prompt screen)
                        (emacsvox-eat--question-at-cursor screen))))
              (height (- (plist-get area :bottom) (plist-get area :top))))
    (cond ((>= (- end row 1) (min emacsvox-eat--maximum-output-lines (max 1 (/ height 2)))) 0)
          ((and (not (plist-get before :running-prompt))
                (not (string-blank-p (nth end (plist-get screen :rows)))))
           maximum))))

(defun emacsvox-eat--running-reply (before screen area row end)
  "Collect finished output after ROW and before END in SCREEN.
Require a submitted shell command or answer in the same recognised
multiplexer AREA as BEFORE.  Leave questions to the dialogue reader."
  (when-let* (((< (1+ row) end))
              ((emacsvox-eat--running-area-p before screen area))
              (rows (plist-get screen :rows))
              (prompt (emacsvox-eat--reply-prompt before (nth row rows)))
              ((not (emacsvox-eat--question-at-cursor screen)))
              (body (emacsvox-eat--list-slice rows (1+ row) end))
              ((not (emacsvox-eat--divided-area-p screen area (cons (nth end rows) body))))
              ((not (seq-some (lambda (line) (string-prefix-p prompt line)) body))))
    ;; Retain one screen, even after the original command scrolls away.
    (setq emacsvox-eat--alternate-submission (append (list :running-prompt prompt) screen))
    (cons nil body)))

(defun emacsvox-eat--alternate-reply (screen &optional launch inhibit-running)
  "Return the optional prompt and newly completed rows in SCREEN once.
Use LAUNCH as the reply boundary for an application that may have
failed to start.  Only a confirmed shell return can answer it.\nINHIBIT-RUNNING excludes unconfirmed output while input is protected."
  (when-let* ((before (or launch emacsvox-eat--alternate-submission)))
    (let* ((clear-prompt (plist-get before :clear-prompt))
           (area (emacsvox-eat--application-area screen))
           (rows (plist-get screen :rows))
           (end (plist-get screen :cursor-row))
           (alternate (plist-get screen :alternate-screen))
           (row (and alternate (emacsvox-eat--reply-boundary before screen area)))
           (prompt (emacsvox-eat--alternate-prompt screen)))
      (cond
       ;; Clear erases its own command.  Wait for the original prompt
       ;; at the top of the shell with no other application text.
       ((emacsvox-eat--clear-redraw-prompt before screen)
        (when (equal prompt clear-prompt)
          (emacsvox-eat--cancel-submission)
          (list prompt)))
       ;; Bash can echo Return before clear erases the main screen.
       ;; Keep waiting while the cursor is on the command or on
       ;; the empty row immediately below it.
       ((and clear-prompt (not alternate)
             (when-let* ((command-row (emacsvox-eat--alternate-command-row before screen area)))
               (and (equal (nth command-row rows) (concat clear-prompt "clear"))
                    (or (= command-row end)
                        (and (= (1+ command-row) end)
                             (string-blank-p (nth end rows)))))))
        nil)
       ;; On shrink EAT can temporarily move the cursor to the status
       ;; bar.  The command still matches, so wait for a visible prompt.
       ((and (plist-get before :height-changed) (not prompt)) nil)
       ((null row)
        ;; The first part of an opening redraw may erase the input row.
        (unless launch (emacsvox-eat--cancel-submission)))
       ((and prompt (< row end))
        (when-let* ((input (nth (plist-get before :cursor-row) (plist-get before :rows)))
                    (input (substring input (or (car (plist-get before :shell-start)) 0)))
                    ((if-let* ((caller (or (plist-get before :running-prompt)
                                           (plist-get (plist-get before :reply-question) :prompt))))
                         (equal prompt caller)
                       ;; A shell can paint the space after its sign separately.
                       (and (string-prefix-p prompt input)
                            (not (and (not (string-suffix-p " " prompt))
                                      (string-prefix-p (concat prompt " ") input)))))))
          (emacsvox-eat--cancel-submission)
          (let ((rows (emacsvox-eat--list-slice (plist-get screen :rows)
                                                 (1+ row) end)))
            ;; A second command can arrive in the same redraw.
            (unless (seq-some (lambda (line) (string-prefix-p prompt line)) rows)
              (cons prompt rows)))))
       ((not (or launch inhibit-running)) (emacsvox-eat--running-reply before screen area row end))))))

(defun emacsvox-eat--alternate-question (screen)
  "Identify a pending shell reply in SCREEN that stops to ask for input.
The ordinary output collector already handles main-screen questions.
Use the same submitted row as a completed reply.  Keep the question
audible even if the preceding explanation exceeds the output limit."
  (when-let* ((before emacsvox-eat--alternate-submission)
              ((plist-get screen :alternate-screen))
              ((not (or (plist-get before :height-changed)
                        (plist-get screen :mux-control))))
              (boundary (emacsvox-eat--question-at-cursor screen))
              (area (emacsvox-eat--application-area screen))
              ((emacsvox-eat--same-area-p (emacsvox-eat--application-area before) area))
              (row (emacsvox-eat--reply-boundary before screen area))
              (end (plist-get screen :cursor-row))
              ((< row end))
              (rows (plist-get screen :rows))
              (echo (nth row rows))
              (prompt (emacsvox-eat--reply-prompt before echo))
              (body (emacsvox-eat--list-slice rows (1+ row) (1+ end)))
              ((not (emacsvox-eat--divided-area-p screen area body)))
              ((not (seq-some (lambda (line) (string-prefix-p prompt line)) body)))
              (question (list :prompt prompt :start (1+ row) :row end :end boundary)))
    question))

(provide 'emacsvox-eat-shell)
;;; emacsvox-eat-shell.el ends here
