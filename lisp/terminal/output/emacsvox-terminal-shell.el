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

(require 'emacsvox-terminal-reply)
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

(defun emacsvox-terminal--continuous-reply-p (span)
  "Whether SPAN has uninterrupted evidence for automatic feedback."
  (and (eq (plist-get span :source) 'aligned) (not (plist-get span :mixed))))

(defun emacsvox-terminal--reply-cursor-line (screen area)
  "Return the unfinished row of SCREEN if it belongs to one AREA."
  (when-let* ((end (plist-get screen :cursor-row))
              (line (nth end (plist-get screen :rows)))
              ((not (emacsvox-terminal--divided-area-p screen area (list line) end))))
    line))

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
                    ((emacsvox-terminal--continuous-reply-p (emacsvox-terminal--reply-span before screen area)))
                    ((emacsvox-terminal--reply-cursor-line screen area)))
          reading)
      (when (and (not (plist-get diff :user-input))
                 (or (plist-get diff :output-observed)
                     (and (= end (plist-get reading :row)) status)))
        reading))))

(defun emacsvox-terminal--running-delay (screen maximum)
  "Adjust settling time for an active shell in SCREEN, up to MAXIMUM.
Finish a group before scrolling can erase the whole pane.  Allow the
first partial line time to complete a question and its explanation."
  (when-let* ((before emacsvox-terminal--alternate-submission)
              ((plist-get screen :alternate-screen))
              (area (emacsvox-terminal--application-area screen))
              ((emacsvox-terminal--running-area-p before screen area))
              (span (emacsvox-terminal--reply-span before screen area))
              ((emacsvox-terminal--continuous-reply-p span))
              (rows (plist-get span :rows))
              (end (plist-get span :end))
              ((not (or (plist-get (plist-get screen :reader-field) :answer)
                        (emacsvox-terminal--alternate-prompt screen)
                        (emacsvox-terminal--question-at-cursor screen))))
              (height (- (plist-get area :bottom) (plist-get area :top))))
    (cond ((>= (length rows) (min emacsvox-terminal--maximum-output-lines (max 1 (/ height 2)))) 0)
          ((and (not (plist-get before :running-prompt))
                (not (string-blank-p (nth end (plist-get screen :rows)))))
           maximum))))

(defun emacsvox-terminal--running-reply (before screen area span)
  "Collect the completed rows of SPAN in SCREEN from BEFORE.
Require a command or answer in the same recognised multiplexer AREA.
Leave questions to the dialogue reader."
  (when-let* ((body (plist-get span :rows))
              ((emacsvox-terminal--running-area-p before screen area))
              (prompt (plist-get span :prompt))
              ((not (emacsvox-terminal--question-at-cursor screen)))
              ((emacsvox-terminal--reply-cursor-line screen area)))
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
           (span (and alternate (emacsvox-terminal--reply-span before screen area)))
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
             (when-let* ((command-row (emacsvox-terminal--alternate-command-row before screen area))
                         (echo (emacsvox-terminal--shell-command-line screen command-row before))
                         (start (or (car (plist-get before :shell-start)) 0)))
               (and (equal (substring echo start) (concat clear-prompt "clear"))
                    (or (= command-row end)
                        (and (= (1+ command-row) end)
                             (string-blank-p (nth end rows)))))))
        nil)
       ;; On shrink EAT can temporarily move the cursor to the status
       ;; bar.  The command still matches, so wait for a visible prompt.
       ((and (plist-get before :height-changed) (not prompt)) nil)
       ((eq (plist-get span :source) 'waiting) nil)
       ((not (emacsvox-terminal--continuous-reply-p span))
        ;; The first part of an opening redraw may erase the input row.
        (unless launch (emacsvox-terminal--cancel-submission)))
       ((plist-get (plist-get screen :reader-field) :answer)
        (emacsvox-terminal--cancel-submission)
        (cons nil (plist-get span :rows)))
       ((when-let* ((caller (plist-get span :prompt))
                    ((not (or (plist-get screen :reader-field) (plist-get before :reply-question))))
                    (line (emacsvox-terminal--shell-command-line screen end))
                    (tail (emacsvox-terminal--reply-final-text screen caller line))
                    ((not (string-empty-p tail)))
                    ((emacsvox-terminal--running-area-p before screen area))
                    ((emacsvox-terminal--reply-cursor-line screen area)))
          (emacsvox-terminal--cancel-submission)
          (cons caller (append (plist-get span :rows) (list tail)))))
       (prompt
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
          (cons prompt (plist-get span :rows))))
       ((not (or launch inhibit-running)) (emacsvox-terminal--running-reply before screen area span))))))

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
              (span (emacsvox-terminal--reply-span before screen area))
              ((emacsvox-terminal--continuous-reply-p span))
              (prompt (plist-get span :prompt))
              (end (plist-get span :end))
              (line (emacsvox-terminal--reply-cursor-line screen area))
              ((not (string-prefix-p prompt line))))
    (list :prompt prompt :start (plist-get span :start) :row end :end boundary)))

(provide 'emacsvox-terminal-shell)
;;; emacsvox-terminal-shell.el ends here
