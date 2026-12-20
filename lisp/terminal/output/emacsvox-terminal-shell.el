;;; emacsvox-terminal-shell.el --- Shell prompts and visible replies  -*- lexical-binding: t; -*-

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

;; Track the command, new complete rows and the prompt within one active
;; view.  The coordinator supplies evidence about input and eligibility.

;;; Code:

(require 'emacsvox-terminal-layout)
(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-coverage)
(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-question)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--alternate-submission nil
  "Redacted screen for one foreground shell reply.")

(defun emacsvox-terminal--expect-shell-reply (screen &optional prompt)
  "Keep SCREEN as the boundary of the next reply or redraw of PROMPT."
  (setq emacsvox-terminal--alternate-submission
        (if prompt (cons :clear-prompt (cons prompt screen)) screen)))

(defun emacsvox-terminal--cancel-submission ()
  "Release the pending shell reply."
  (setq emacsvox-terminal--alternate-submission nil))

(defun emacsvox-terminal--scroll-position-p (before after area end)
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
     ((emacsvox-terminal--progress-bar-p line) t)
     ((not (string-blank-p (or line ""))) nil)
     ((and (= end start) (emacsvox-terminal--progress-bar-p (nth last old))) t)
     (t (when-let* ((prompt (emacsvox-terminal--alternate-prompt after)))
          (equal prompt (emacsvox-terminal--reply-prompt before (nth start old))))))))

(defun emacsvox-terminal--shell-history-overlap (old new &optional confirm)
  "Align completed shell rows OLD and NEW across a scroll.
Screen can erase trailing spaces on both text and blank rows.  Retry
a failed comparison without that padding.  Require surviving text
and an exact row match.  CONFIRM can verify the command at the end
of a shifted overlap of the given length if all text lost padding."
  (let ((exact (emacsvox-terminal--suffix-prefix-row-overlap old new)))
    (if (or (> exact 0) (null old) (null new)) exact
      (cl-flet ((unpad (line)
                  (if (and line (string-suffix-p " " line)) (string-trim-right line " +") line)))
        (let ((match (emacsvox-terminal--suffix-prefix-row-overlap (mapcar #'unpad old) (mapcar #'unpad new))))
          (if (or (cl-loop for prior in (last old match) for current in new
                           thereis (and prior (equal prior current) (not (string-blank-p current))))
                  (and confirm (< match (length old))
                       (seq-some (lambda (line) (and line (not (string-blank-p line))))
                                 (seq-take new match))
                       (funcall confirm match)))
              match 0))))))

(defun emacsvox-terminal--running-boundary (before after area)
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
                    (emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area)))
              (old (emacsvox-terminal--reply-history before top start))
              (new (emacsvox-terminal--reply-history after top end))
              (overlap (emacsvox-terminal--shell-history-overlap old new))
              ((or (= (+ top overlap) start) (emacsvox-terminal--scroll-position-p before after area end)))
              ((seq-some (lambda (line) (not (string-blank-p line))) (seq-take new overlap)))
              ;; Do not read text that was already below the cursor.
              ((seq-every-p #'string-blank-p
                            (seq-take (nthcdr (1+ start) (plist-get before :rows))
                                      (max 0 (- end start 1))))))
    (1- (+ top overlap))))

(defun emacsvox-terminal--alternate-command-row (before after area)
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
              (input (emacsvox-terminal--shell-command-line before start))
              ((not (string-blank-p input)))
              (row (+ top (emacsvox-terminal--shell-history-overlap
                           (emacsvox-terminal--reply-history before top start)
                           (emacsvox-terminal--reply-history after top end)
                           (lambda (count)
                             (emacsvox-terminal--confirmed-echo-p before after area (+ top count))))))
              ((or (= row start)
                   (and (> row top)
                        (if (emacsvox-terminal--alternate-feedback-p 'automatic area)
                            (emacsvox-terminal--scroll-position-p before after area end)
                          (and (>= end start) (>= end (- (cdr (plist-get after :size)) 2)))))))
              (echo (emacsvox-terminal--shell-command-line after row before))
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

(defun emacsvox-terminal--reply-boundary (before after area)
  "Locate the command or latest completed row in AREA from BEFORE in AFTER."
  (when (emacsvox-terminal--compatible-coverage-p before after)
    (if (plist-get before :running-prompt)
        (emacsvox-terminal--running-boundary before after area)
      (emacsvox-terminal--alternate-command-row before after area))))

(defun emacsvox-terminal--check-alternate-display (old new)
  "Keep the pending reply only across compatible OLD and NEW displays.
An Emacs window can change the height while a shell is answering.
For alternate screens, require the same width and the same rows through
the command, even if the window closes before the prompt returns."
  (let* ((before emacsvox-terminal--alternate-submission)
         (previous (plist-get old :size))
         (size (plist-get new :size)))
    (cond
     ((or (and (not (plist-get new :alternate-screen))
               (plist-get old :alternate-screen))
          (not (equal (car previous) (car size))))
      (emacsvox-terminal--cancel-submission))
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
        (setq emacsvox-terminal--alternate-submission
              (when (and (equal rows (seq-take (plist-get old :rows) count))
                         (equal rows (seq-take (plist-get new :rows) count)))
                (if (plist-get before :height-changed) before
                  (append '(:height-changed t) before)))))))))

(defun emacsvox-terminal--clear-redraw-prompt (before screen)
  "Return the prompt from BEFORE if SCREEN shows its full or partial redraw.
After clear, only the first application row can contain text."
  (when-let* ((prompt (plist-get before :clear-prompt))
              ((not (plist-get before :height-changed)))
              ((eq (plist-get before :alternate-screen) (plist-get screen :alternate-screen)))
              (area (emacsvox-terminal--application-area screen))
              (row (plist-get screen :cursor-row))
              ((= row (plist-get area :top)))
              (rows (plist-get screen :rows))
              (line (nth row rows))
              ((string-prefix-p (string-trim-right line) prompt))
              ((seq-every-p #'string-blank-p
                            (seq-take (nthcdr (1+ row) rows)
                                      (- (plist-get area :bottom) row 1)))))
    prompt))

(defun emacsvox-terminal--reply-prompt (before echo)
  "Return the calling shell prompt for the command or answer echoed in ECHO."
  (or (plist-get before :running-prompt)
      (plist-get (plist-get before :reply-question) :prompt)
      (when-let* ((start (emacsvox-terminal--shell-input-start before))
                  ((and (< start (length echo)) (not (string-blank-p (substring echo start))))))
        (substring echo (or (car (plist-get before :shell-start)) 0) start))))

(defun emacsvox-terminal--running-area-p (before screen area)
  "Whether SCREEN can extend a pending reply from BEFORE in AREA."
  (and (not (or (plist-get before :clear-prompt)
                (plist-get before :height-changed) (plist-get screen :activity)
                (plist-get screen :activity-exit) (plist-get screen :mux-control)
                (eq (plist-get screen :cursor-type) :invisible)))
       (emacsvox-terminal--alternate-feedback-p 'automatic area)
       (emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area)))

(defun emacsvox-terminal--progress-row (screen old row)
  "Read a changed, unconcealed progress ROW in SCREEN relative to OLD."
  (when-let* ((line (nth row (plist-get screen :rows)))
              ((not (equal line (nth row old))))
              (reading (emacsvox-terminal--read-percentage line))
              (start (emacsvox-terminal--snapshot-row-start screen row))
              ((not (emacsvox-terminal--snapshot-range-concealed-p
                     screen start (+ start (length line))))))
    (append (list :row row) reading)))

(defun emacsvox-terminal--reserved-meter (screen old cursor bottom)
  "Check for one changed bar between CURSOR and exclusive BOTTOM.
Some programs leave blank lines around a reserved progress bar."
  (let (reading)
    (cl-loop for line in (nthcdr (1+ cursor) (plist-get screen :rows))
             for row from (1+ cursor) below bottom
             unless (string-blank-p line)
             do (when reading (cl-return nil))
             (setq reading (emacsvox-terminal--progress-row screen old row))
             (unless (plist-get reading :bar) (cl-return nil))
             finally return reading)))

(defun emacsvox-terminal--shell-progress (diff screen status)
  "Look for progress at the cursor or in a reserved bottom row.
Require a new output row or a confirmed STATUS in DIFF on SCREEN.
In a multiplexer,
verify the same command and pane as for a completed line.  A percentage
in a status bar, input echo or neighbouring pane cannot claim a result."
  (when-let* (((plist-get diff :text-changed))
              ((not (or (plist-get diff :size-changed)
                        (plist-get diff :alternate-screen-changed)
                        (plist-get diff :prompt-output)
                        (plist-get screen :mux-control) (plist-get screen :reader-field)
                        (eq (plist-get screen :cursor-type) :invisible))))
              (end (plist-get screen :cursor-row))
              (old (plist-get diff :old-rows))
              (area (emacsvox-terminal--application-area screen))
              (bottom (plist-get area :bottom))
              (reading (or (emacsvox-terminal--progress-row screen old end)
                           (emacsvox-terminal--reserved-meter screen old end bottom))))
    ;; The main grid tracks echoes with an input marker.  A multiplexer
    ;; can keep that marker for the entire command.  Require its visible
    ;; submission above the cursor instead.
    (if (plist-get screen :alternate-screen)
        (when-let* ((before emacsvox-terminal--alternate-submission)
                    ((emacsvox-terminal--running-area-p before screen area))
                    (row (emacsvox-terminal--reply-boundary before screen area))
                    ((< row end))
                    ((not (emacsvox-terminal--divided-area-p
                           screen area (list (nth end (plist-get screen :rows)))))))
          reading)
      (when (and (not (plist-get diff :user-input))
                 (or (plist-get diff :output-observed)
                     (and (= end (plist-get reading :row)) status)))
        reading))))

(defun emacsvox-terminal--confirmed-echo-p (before after area row)
  "Check the complete command at ROW and its returning prompt in AREA.
After a short document scrolls away, the echo can be the only
unchanged text linking BEFORE and AFTER in a recognised window."
  (when-let* (((not (or (plist-get before :reply-question) (plist-get before :reader-field))))
              ((emacsvox-terminal--running-area-p before after area))
              (command (nth (plist-get before :cursor-row) (plist-get before :rows)))
              ((equal command (nth row (plist-get after :rows))))
              (prompt (emacsvox-terminal--alternate-prompt after)))
    (equal prompt (emacsvox-terminal--reply-prompt before command))))

(defun emacsvox-terminal--running-delay (screen maximum)
  "Adjust settling time for an active shell in SCREEN, up to MAXIMUM.
Finish a group before scrolling can erase the whole pane.  Allow the
first partial line time to complete a question and its explanation."
  (when-let* ((before emacsvox-terminal--alternate-submission)
              ((plist-get screen :alternate-screen))
              (area (emacsvox-terminal--application-area screen))
              ((emacsvox-terminal--running-area-p before screen area))
              (row (emacsvox-terminal--reply-boundary before screen area))
              (end (plist-get screen :cursor-row))
              ((< (1+ row) end))
              ((not (or (plist-get (plist-get screen :reader-field) :answer)
                        (emacsvox-terminal--alternate-prompt screen)
                        (emacsvox-terminal--question-at-cursor screen))))
              (height (- (plist-get area :bottom) (plist-get area :top))))
    (cond ((>= (- end row 1) (min emacsvox-terminal--maximum-output-lines (max 1 (/ height 2)))) 0)
          ((and (not (plist-get before :running-prompt))
                (not (string-blank-p (nth end (plist-get screen :rows)))))
           maximum))))

(defun emacsvox-terminal--running-reply (before screen area row end)
  "Collect finished output after ROW and before END in SCREEN.
Require a submitted shell command or answer in the same recognised
multiplexer AREA as BEFORE.  Leave questions to the dialogue reader."
  (when-let* (((< (1+ row) end))
              ((emacsvox-terminal--running-area-p before screen area))
              (rows (plist-get screen :rows))
              (prompt (emacsvox-terminal--reply-prompt before (nth row rows)))
              ((not (emacsvox-terminal--question-at-cursor screen)))
              (body (emacsvox-terminal--list-slice rows (1+ row) end))
              ((not (emacsvox-terminal--divided-area-p screen area (cons (nth end rows) body))))
              ((not (seq-some (lambda (line) (string-prefix-p prompt line)) body))))
    ;; Retain one screen, even after the original command scrolls away.
    (setq emacsvox-terminal--alternate-submission (append (list :running-prompt prompt) screen))
    (cons nil body)))

(defun emacsvox-terminal--alternate-reply (screen &optional launch inhibit-running)
  "Return the optional prompt and newly completed rows in SCREEN once.
Use LAUNCH as the reply boundary for an application that may have
failed to start.  Only a confirmed shell return can answer it.\nINHIBIT-RUNNING excludes unconfirmed output while input is protected."
  (when-let* ((before (or launch emacsvox-terminal--alternate-submission)))
    (let* ((clear-prompt (plist-get before :clear-prompt))
           (area (emacsvox-terminal--application-area screen))
           (rows (plist-get screen :rows))
           (end (plist-get screen :cursor-row))
           (alternate (plist-get screen :alternate-screen))
           (row (and alternate (emacsvox-terminal--reply-boundary before screen area)))
           (prompt (emacsvox-terminal--alternate-prompt screen)))
      (cond
       ;; Clear erases its own command.  Wait for the original prompt
       ;; at the top of the shell with no other application text.
       ((emacsvox-terminal--clear-redraw-prompt before screen)
        (when (equal prompt clear-prompt)
          (emacsvox-terminal--cancel-submission)
          (list prompt)))
       ;; Bash can echo Return before clear erases the main screen.
       ;; Keep waiting while the cursor is on the command or on
       ;; the empty row immediately below it.
       ((and clear-prompt (not alternate)
             (when-let* ((command-row (emacsvox-terminal--alternate-command-row before screen area)))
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
        (unless launch (emacsvox-terminal--cancel-submission)))
       ((and (< row end) (plist-get (plist-get screen :reader-field) :answer))
        (emacsvox-terminal--cancel-submission)
        (cons nil (emacsvox-terminal--list-slice rows (1+ row) end)))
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
          (emacsvox-terminal--cancel-submission)
          (let ((rows (emacsvox-terminal--list-slice (plist-get screen :rows)
                                                 (1+ row) end)))
            ;; A second command can arrive in the same redraw.
            (unless (seq-some (lambda (line) (string-prefix-p prompt line)) rows)
              (cons prompt rows)))))
       ((not (or launch inhibit-running)) (emacsvox-terminal--running-reply before screen area row end))))))

(defun emacsvox-terminal--alternate-question (screen)
  "Identify a pending shell reply in SCREEN that stops to ask for input.
The ordinary output collector already handles main-screen questions.
Use the same submitted row as a completed reply.  Keep the question
audible even if the preceding explanation exceeds the output limit."
  (when-let* ((before emacsvox-terminal--alternate-submission)
              ((plist-get screen :alternate-screen))
              ((not (or (plist-get before :height-changed)
                        (plist-get screen :mux-control))))
              (boundary (emacsvox-terminal--question-at-cursor screen))
              (area (emacsvox-terminal--application-area screen))
              ((emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area))
              (row (emacsvox-terminal--reply-boundary before screen area))
              (end (plist-get screen :cursor-row))
              ((< row end))
              (rows (plist-get screen :rows))
              (echo (nth row rows))
              (prompt (emacsvox-terminal--reply-prompt before echo))
              (body (emacsvox-terminal--list-slice rows (1+ row) (1+ end)))
              ((not (emacsvox-terminal--divided-area-p screen area body)))
              ((not (seq-some (lambda (line) (string-prefix-p prompt line)) body)))
              (question (list :prompt prompt :start (1+ row) :row end :end boundary)))
    question))

(provide 'emacsvox-terminal-shell)
;;; emacsvox-terminal-shell.el ends here
