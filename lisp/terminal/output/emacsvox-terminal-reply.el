;;; emacsvox-terminal-reply.el --- Identify visible shell replies  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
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

;; Compare two redacted views of a shell.  Automatic speech and explicit
;; review supply independent starting points.  Neither advances the other
;; or decides how the other will present a reply.

;;; Code:

(require 'emacsvox-terminal-area)
(require 'emacsvox-terminal-comparison)
(require 'emacsvox-terminal-coverage)
(require 'emacsvox-terminal-prompt)
(require 'emacsvox-terminal-output)
(eval-when-compile (require 'cl-lib))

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

(defun emacsvox-terminal--interrupt-echo-p (before input echo)
  "Match visible INPUT from BEFORE against ECHO after an interrupt.
Bash can replace the text after the cursor with a control marker."
  (or (equal input echo)
      (when-let* ((end (emacsvox-terminal--column-index input (plist-get before :cursor-column))))
        (equal echo (concat (substring input 0 end) "^C")))))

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
              ((or (if (plist-get before :interrupt-prompt)
                       (emacsvox-terminal--interrupt-echo-p before input echo)
                     (string-prefix-p input echo))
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

(defun emacsvox-terminal--redrawn-prompt (before screen)
  "Return the expected prompt during a redraw from BEFORE to SCREEN.
After an interrupt return waiting while the cursor remains on the input
row.  Require the prompt on the following row.  After clear the prompt
must be at the top.  In either case wait for the full prompt to speak."
  (if-let* ((prompt (plist-get before :interrupt-prompt)))
      (when-let* (((plist-get screen :size))
                  ((not (or (plist-get before :height-changed)
                            (plist-get screen :mux-control) (plist-get screen :activity)
                            (plist-get screen :reader-field))))
                  ((eq (plist-get before :alternate-screen) (plist-get screen :alternate-screen)))
                  (area (emacsvox-terminal--application-area screen))
                  ((emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area))
                  (row (emacsvox-terminal--reply-boundary before screen area))
                  (cursor (plist-get screen :cursor-row))
                  (line (nth cursor (plist-get screen :rows))))
        (cond ((= cursor row) 'waiting)
              ((and (= cursor (1+ row)) (string-prefix-p (string-trim-right line) prompt))
               prompt)))
    (emacsvox-terminal--clear-redraw-prompt before screen)))

(defun emacsvox-terminal--reply-joined-prompt (screen joined tail &optional at-end)
  "Check whether SCREEN still shows TAIL followed by a JOINED prompt.
Compare only the visible end on this row, even when the prompt wraps.
AT-END requires the cursor just after the prompt and no following draft."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row))
              (end (car joined))
              (prompt (cdr joined))
              ((<= 1 end (+ (length tail) (length prompt))))
              (prefix (substring (concat tail prompt) (- end)))
              ((string-prefix-p prefix line))
              ((emacsvox-terminal--visible-cursor-p screen))
              (column (plist-get screen :cursor-column))
              ((if at-end (and (= end (length line)) (= column (string-width prefix)))
                 (>= column (string-width prefix)))))
    joined))

(defun emacsvox-terminal--reply-submitted-prompt (screen unpainted joined marked)
  "Identify the prompt before a submitted command in SCREEN.
UNPAINTED allows unseen input.  JOINED identifies a prompt after output.
MARKED is the last prompt identified by shell integration."
  (when-let* ((row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row)))
    (if joined
        (and (or unpainted (< (car joined) (length line))) (cdr joined))
      (or (and (not (plist-get screen :alternate-screen)) marked
               (let ((prefix (car (last (split-string marked "\n")))))
                 (and (not (string-blank-p prefix)) (string-prefix-p prefix line) prefix)))
          (when-let* ((offset (emacsvox-terminal--shell-input-start screen)))
            (substring line (or (car (plist-get screen :shell-start)) 0) offset))))))

(defun emacsvox-terminal--joined-view (screen joined)
  "Locate the prompt in SCREEN when JOINED also contains the last reply.
Keep the full row for comparison with the command's echo.  A wrapped
prompt can start on an earlier row."
  (if-let* ((joined)
            (prompt (cdr joined))
            (start (- (car joined) (length prompt)))
            ((> start 0))
            ((not (plist-get screen :shell-start))))
      (append (list :shell-start (cons start prompt)) screen)
    screen))

(defun emacsvox-terminal--reply-final-text (screen prompt line)
  "Return text before PROMPT ending at the visible cursor on LINE of SCREEN.
An empty string means the prompt appeared on a row of its own."
  (when (and prompt (not (string-empty-p prompt))
             (emacsvox-terminal--visible-cursor-p screen) (string-suffix-p prompt line)
             (= (string-width line) (plist-get screen :cursor-column)))
    (substring line 0 (- (length line) (length prompt)))))

(defun emacsvox-terminal--reply-ready (screen prompt marked)
  "Find the output before a returned PROMPT on SCREEN.
A newly MARKED prompt can change, wrap or already have input after it.
An empty string means that the prompt occupies a row of its own."
  (when-let* ((prompt)
              ((emacsvox-terminal--visible-cursor-p screen))
              (row (plist-get screen :cursor-row))
              (line (emacsvox-terminal--shell-command-line screen row))
              (prefix (if marked (car (last (split-string marked "\n"))) prompt)))
    (or (emacsvox-terminal--reply-final-text screen prefix line)
        (and marked (string-prefix-p prefix line) "")
        (when-let* ((next (emacsvox-terminal--alternate-prompt screen)))
          (and (emacsvox-terminal--alternate-login-prompt-p next) "")))))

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

(defun emacsvox-terminal--repainted-reply (before screen area row prompt)
  "Compare the command on ROW in BEFORE with SCREEN after a repaint in AREA.
Return `lost' if the command can no longer be identified or `returned'
if PROMPT reappeared on a previously blank waiting row.  A nil PROMPT
disables the second check.  Return nil while the reply is unresolved."
  (when-let* ((row) (before)
              (top (plist-get area :top))
              (end (plist-get before :cursor-row))
              (waiting (nth end (plist-get before :rows))))
    (cond
     ((not (and (equal (plist-get before :size) (plist-get screen :size))
                (emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area)
                (emacsvox-terminal--compatible-coverage-p before screen)
                (equal (emacsvox-terminal--reply-history before top (1+ row))
                       (emacsvox-terminal--reply-history screen top (1+ row)))))
      'lost)
     ((and prompt
           (< (1+ row) end) (eql end (plist-get screen :cursor-row))
           (string-blank-p waiting)
           (equal prompt (emacsvox-terminal--alternate-prompt screen)))
      'returned))))

(defun emacsvox-terminal--reply-gap-p (before screen area top end)
  "Check for a complete scroll from BEFORE to SCREEN between TOP and END.
Without any common rows in AREA only the visible tail can be recovered."
  (and (= end (1- (plist-get area :bottom)))
       (emacsvox-terminal--same-area-p (emacsvox-terminal--application-area before) area)
       (let ((old (emacsvox-terminal--reply-history before top (plist-get before :cursor-row)))
             (new (emacsvox-terminal--reply-history screen top end)))
         (and (not (equal old new)) (zerop (emacsvox-terminal--shell-history-overlap old new))))))

(defun emacsvox-terminal--reply-span (before screen area &optional caller)
  "Find completed reply rows between BEFORE and SCREEN in AREA.
CALLER is a prompt already confirmed at submission.  The source is
`aligned' for a continuous reply, `echo' for a command left alone at
the top after a scroll, or `gap' when all common rows disappeared.
`waiting' means the cursor is still on the command.  A nil span has
no safe comparison.  Exclude the cursor row and stop at a possible
second command, marking the result mixed. A cancelled draft has no reply."
  (when-let* (((not (plist-get before :interrupt-prompt)))
              (top (plist-get area :top))
              (end (plist-get screen :cursor-row))
              ((<= top end (1- (plist-get area :bottom))))
              (rows (plist-get screen :rows)))
    (let ((row (emacsvox-terminal--reply-boundary before screen area)))
      (cond
       ((and row (>= row end)) '(:source waiting))
       (row
        (let ((prompt (or caller (emacsvox-terminal--reply-prompt before (nth row rows)))))
          (emacsvox-terminal--reply-rows screen area (1+ row) end prompt 'aligned)))
       ((not (and (< top end) (emacsvox-terminal--compatible-coverage-p before screen))) nil)
       ((and (not (plist-get before :running-prompt))
             (emacsvox-terminal--confirmed-echo-p before screen area top))
        (emacsvox-terminal--reply-rows screen area (1+ top) end
                      (or caller (emacsvox-terminal--reply-prompt before (nth top rows))) 'echo))
       ((emacsvox-terminal--reply-gap-p before screen area top end)
        (emacsvox-terminal--reply-rows screen area top end caller 'gap))))))

(defun emacsvox-terminal--reply-rows (screen area start end prompt source)
  "Keep completed SCREEN rows from START up to END in AREA.
PROMPT can identify another input row.  SOURCE records what located START."
  (let* ((rows (emacsvox-terminal--list-slice (plist-get screen :rows) start end))
         ;; A reader can confirm the end of an answer.  A line quoting
         ;; its prompt is then ordinary output inside that answer.
         (answer (plist-get (plist-get screen :reader-field) :answer))
         (next (and prompt (not answer)
                    (cl-position-if (lambda (line) (string-prefix-p prompt line)) rows))))
    (unless (emacsvox-terminal--divided-area-p screen area rows start)
      (list :source source :start start :end end :prompt prompt
            :rows (if next (seq-take rows next) rows) :mixed (and next t)))))

(provide 'emacsvox-terminal-reply)
;;; emacsvox-terminal-reply.el ends here
