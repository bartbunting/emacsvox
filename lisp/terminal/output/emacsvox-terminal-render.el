;;; emacsvox-terminal-render.el --- Collect output across appends and repaints  -*- lexical-binding: t; -*-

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

;; Keep one owner for the output markers, soft wraps and unfinished row.
;; Use observations from the adapter before scrollback can be trimmed.
;; Only redacted, bounded results leave the collector.

;;; Code:

(require 'emacsvox-terminal-feedback)
(require 'emacsvox-terminal-focus)
(require 'emacsvox-preamble)
(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-action)
(require 'emacsvox-terminal-shell)
(require 'emacsvox-terminal-marked-prompt)
(require 'emacsvox-terminal-paste)
(require 'emacsvox-terminal-progress)
(eval-when-compile (require 'cl-lib))

(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-running-output)

(defvar-local emacsvox-terminal--output-frontier nil
  "Owned marker at the first unfinished rendered output row.")

(defvar-local emacsvox-terminal--redraw-boundary nil
  "Marker, position and fingerprint of the last consumed output boundary.")

(defvar-local emacsvox-terminal--interrupted-row nil
  "Marker at the first cell of a row partly drawn before speech resumed.")

(defvar-local emacsvox-terminal--foreground-start nil
  "Marker separating earlier terminal content from new foreground output.")

(defvar-local emacsvox-terminal--output-skip-row-p nil
  "Non-nil when the unfinished rendered row belongs to terminal input.
The value `protected' also excludes delayed echo from screen observation.")

(defvar-local emacsvox-terminal--output-partial ""
  "Bounded redacted soft-wrapped prefix of the unfinished logical line.")

(defvar-local emacsvox-terminal--output-partial-truncated-p nil
  "Non-nil when the unfinished logical line exceeded the collection budget.")

(defvar-local emacsvox-terminal--collected-output nil
  "Bounded redacted rows awaiting presentation, newest first.
Each row holds text or (TEXT . CUT) while a possible meter is unconfirmed.")

(defvar-local emacsvox-terminal--collected-output-lines 0
  "Number of completed output rows observed in the pending burst.")

(defvar-local emacsvox-terminal--collected-output-characters 0
  "Number of output characters retained in the pending burst.")

(defvar-local emacsvox-terminal--collected-output-truncated-p nil
  "Non-nil when the pending burst exceeded its character budget.")

(defvar-local emacsvox-terminal--latest-output-row nil
  "Last complete line in the pending burst when sampling running output.")

(defvar-local emacsvox-terminal--output-series 0
  "Identity of output collected continuously since the last input boundary.")

(defvar-local emacsvox-terminal--unfinished-output nil
  "Cached unfinished output: bounded redacted text, truncation flag, end marker.")

(defvar-local emacsvox-terminal--output-observed-p nil
  "Non-nil when the pending burst has a rendered-output observation.")

(defvar-local emacsvox-terminal--output-continuity-lost-p nil
  "Non-nil when the pending burst can no longer be collected as appended output.")

(defvar-local emacsvox-terminal--submitted-menu nil
  "Question marker, expected rendered answer and deadline for a submitted menu.")

(defun emacsvox-terminal--remember-menu (origin)
  "Ask ORIGIN for the display start when a menu needs confirmation."
  (when-let* (((emacsvox-terminal--live-p))
              ((not emacsvox-terminal--secure-input-active-p))
              (snapshot emacsvox-terminal--screen-snapshot)
              ((not (plist-get snapshot :alternate-screen)))
              ((emacsvox-terminal--automatic-eligible-p))
              (menu (emacsvox-terminal--question-menu
                     (plist-get snapshot :rows) (plist-get snapshot :cursor-row)
                     (car (plist-get snapshot :size))))
              ((plist-get menu :expo)))
    (emacsvox-terminal--forget-submitted-menu)
    (save-excursion
      (goto-char (funcall origin))
      (forward-line (plist-get menu :question-row))
      (setq emacsvox-terminal--submitted-menu
            (list (point-marker)
                  (concat "✔ " (plist-get menu :question) " › "
                          (nth (plist-get menu :index) (plist-get menu :choices)))
                  (+ (float-time) emacsvox-terminal--navigation-timeout))))))

(defun emacsvox-terminal--forget-submitted-menu ()
  "Release the marker for the last submitted terminal menu."
  (when emacsvox-terminal--submitted-menu
    (set-marker (car emacsvox-terminal--submitted-menu) nil)
    (setq emacsvox-terminal--submitted-menu nil)))

(defun emacsvox-terminal--running-eligible-p ()
  "Whether a shell can speak completed rows before its final prompt."
  (not (or emacsvox-terminal--interaction-interrupted emacsvox-terminal--secure-input-active-p
           emacsvox-terminal--submitted-paste emacsvox-terminal--paste-echo)))

(defun emacsvox-terminal--clear-collected-output ()
  "Discard the pending bounded output collection."
  (emacsvox-terminal--clear-unfinished-output)
  (emacsvox-terminal--clear-submitted-paste)
  (emacsvox-terminal--clear-meter-evidence)
  (setq emacsvox-terminal--collected-output nil
        emacsvox-terminal--latest-output-row nil
        emacsvox-terminal--collected-output-lines 0
        emacsvox-terminal--collected-output-characters 0
        emacsvox-terminal--collected-output-truncated-p nil
        emacsvox-terminal--output-continuity-lost-p nil
        emacsvox-terminal--output-observed-p nil))

(defun emacsvox-terminal--clear-output-frontier (&optional keep-paste)
  "Discard rendered-output continuity and its pending collection.
With KEEP-PASTE, keep only the evidence needed to exclude an input echo."
  (emacsvox-terminal--forget-submitted-menu)
  (emacsvox-terminal--forget-progress-tail)
  (cl-incf emacsvox-terminal--output-series)
  (when (markerp emacsvox-terminal--output-frontier)
    (set-marker emacsvox-terminal--output-frontier nil))
  (when emacsvox-terminal--foreground-start
    (set-marker emacsvox-terminal--foreground-start nil)
    (setq emacsvox-terminal--foreground-start nil))
  (when emacsvox-terminal--interrupted-row
    (set-marker emacsvox-terminal--interrupted-row nil)
    (setq emacsvox-terminal--interrupted-row nil))
  ;; A pending input echo still belongs to the command after a focus
  ;; change or a pause in automatic speech. Keep the row excluded.
  (emacsvox-terminal--clear-collected-output)
  (emacsvox-terminal--cancel-submission)
  (unless keep-paste (emacsvox-terminal--reset-paste))
  (setq emacsvox-terminal--output-frontier nil
        emacsvox-terminal--redraw-boundary nil
        emacsvox-terminal--output-partial ""
        emacsvox-terminal--output-partial-truncated-p nil))

(defun emacsvox-terminal--submitted-paste-boundary ()
  "Return the input boundary when a verified paste ends at the live cursor."
  (when (emacsvox-terminal--paste-input-p)
    (save-restriction
      (widen)
      (pcase (emacsvox-terminal--call :paste-bounds)
        (`(,begin ,display ,end)
         (emacsvox-terminal--submit-paste begin display end emacsvox-terminal--output-skip-row-p))))))

(defun emacsvox-terminal--protected-row-p ()
  "Whether the terminal could still echo a protected value on this row.
The protected send can finish before the next prompt or line break."
  (eq emacsvox-terminal--output-skip-row-p 'protected))

(defun emacsvox-terminal--begin-input-echo (&optional submit insert)
  "Exclude the current input row from output collection.
A SUBMIT can arrive before the terminal echoes a preceding paste.
INSERT means more input may extend the last pasted row."
  (emacsvox-terminal--forget-submitted-menu)
  (emacsvox-terminal--cancel-submission)
  (cl-incf emacsvox-terminal--output-series)
  (emacsvox-terminal--forget-progress-tail)
  (emacsvox-terminal--clear-unfinished-output)
  ;; Another key can arrive before the program finishes echoing protected
  ;; input. Only a line boundary or identified prompt can release that row.
  (emacsvox-terminal--clear-submitted-paste)
  (unless (emacsvox-terminal--protected-row-p)
    (if-let* ((boundary (and submit (emacsvox-terminal--submitted-paste-boundary))))
        ;; An empty final row can already receive the reply.
        (progn
          (unless emacsvox-terminal--output-frontier
            (setq emacsvox-terminal--output-frontier (make-marker)))
          (set-marker emacsvox-terminal--output-frontier (plist-get boundary :through))
          (setq emacsvox-terminal--output-skip-row-p (plist-get boundary :occupied)))
      (setq emacsvox-terminal--output-skip-row-p t)))
  (emacsvox-terminal--paste-input insert)
  (setq emacsvox-terminal--output-partial ""
        emacsvox-terminal--output-partial-truncated-p nil))

(defun emacsvox-terminal--forget-input-echo (&optional protected)
  "Drop paste evidence and exclude any delayed PROTECTED input through wraps."
  (emacsvox-terminal--reset-paste)
  (setq emacsvox-terminal--output-skip-row-p (and protected 'protected)))

(defun emacsvox-terminal--render-eligible-p ()
  "Whether foreground rendering can contribute to automatic speech."
  (and emacsvox-eat-autospeak (not emacsvox-terminal--interpretation-paused)
       (emacsvox-terminal--foreground-p)))

(defun emacsvox-terminal--observe-shell-mark (command)
  "Apply a parsed shell prompt COMMAND to the current input boundary."
  (pcase (emacsvox-terminal--observe-prompt-command
          command emacsvox-terminal--output-frontier (emacsvox-terminal--render-eligible-p))
    ('start
     ;; The marked prompt owns feedback even before its end arrives.
     (emacsvox-terminal--cancel-submission)
     (emacsvox-terminal--cancel-tracked-action))
    ('end
     ;; A prompt can follow protected input without a newline.
     (when (emacsvox-terminal--protected-row-p)
       (setq emacsvox-terminal--output-skip-row-p t)))))

(defun emacsvox-terminal--clear-unfinished-output ()
  "Discard the bounded unfinished row and its owned end marker."
  (when emacsvox-terminal--unfinished-output
    (set-marker (nth 2 emacsvox-terminal--unfinished-output) nil))
  (setq emacsvox-terminal--unfinished-output nil))

(defun emacsvox-terminal--capture-unfinished-output (begin cursor limit alternate)
  "Cache the row at CURSOR between BEGIN and LIMIT outside the ALTERNATE grid."
  (emacsvox-terminal--clear-unfinished-output)
  (when (and emacsvox-terminal--output-frontier
             (not emacsvox-terminal--prompt-overflow-p)
             (not (emacsvox-terminal--matching-paste-p))
             (not emacsvox-terminal--output-skip-row-p)
             (not alternate))
    (let ((end (min (emacsvox-terminal--rendered-cursor-end cursor) limit)))
      (when (and (<= begin
                     emacsvox-terminal--output-frontier end)
                 (or (< emacsvox-terminal--output-frontier end)
                     (not (string-empty-p emacsvox-terminal--output-partial))))
        (emacsvox-terminal--cache-row end)))))

(defun emacsvox-terminal--cache-row (end)
  "Retain one unfinished output row up to END until the display settles."
  ;; Give a possible question its own budget.  Charge ordinary
  ;; unfinished text to the burst only when it settles.
  (let ((emacsvox-terminal--collected-output nil)
        (emacsvox-terminal--latest-output-row nil)
        (emacsvox-terminal--collected-output-lines 0)
        (emacsvox-terminal--collected-output-characters 0)
        (emacsvox-terminal--collected-output-truncated-p nil)
        (emacsvox-terminal--output-partial emacsvox-terminal--output-partial)
        (emacsvox-terminal--output-partial-truncated-p
         emacsvox-terminal--output-partial-truncated-p))
    (emacsvox-terminal--collect-output-row emacsvox-terminal--output-frontier end nil 'unfinished)
    (unless emacsvox-terminal--collected-output
      ;; An identified prompt occupied the whole tail.  Advance past
      ;; it even though there is no ordinary text to retain.
      (set-marker emacsvox-terminal--output-frontier end))
    (when (and emacsvox-terminal--collected-output
               (not (emacsvox-terminal--progress-bar-p (car emacsvox-terminal--collected-output))))
      (setq emacsvox-terminal--unfinished-output
            (list (car emacsvox-terminal--collected-output)
                  emacsvox-terminal--collected-output-truncated-p
                  (copy-marker end))))))

(defun emacsvox-terminal--retain-output-row (text truncated &optional cut)
  "Count redacted TEXT, respecting TRUNCATED and a potential meter CUT.
The meter may finish rendering in a later chunk of the same burst."
  (when (and cut (not truncated)
             (emacsvox-terminal--confirmed-meter-cut-p text cut emacsvox-terminal--collected-output))
    (setq text (substring text 0 cut) cut nil))
  (when (and (eq emacsvox-eat-running-output 'latest) (not (string-blank-p text)))
    (setq emacsvox-terminal--latest-output-row
          (cond (truncated (concat text " … output truncated"))
                (cut (cons text cut))
                (t text))))
  (cl-incf emacsvox-terminal--collected-output-lines)
  (when (<= emacsvox-terminal--collected-output-lines
            (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-lines))
    (let ((room (max 0 (- (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-characters)
                          emacsvox-terminal--collected-output-characters))))
      (when (> (length text) room)
        (setq text (substring text 0 room) truncated t))
      (push (if (and cut (not truncated)) (cons text cut) text) emacsvox-terminal--collected-output)
      (cl-incf emacsvox-terminal--collected-output-characters (1+ (length text)))
      (when truncated (setq emacsvox-terminal--collected-output-truncated-p t)))))

(defun emacsvox-terminal--boundary-fingerprint (position)
  "Identify up to 512 characters before POSITION without retaining text."
  (secure-hash 'sha256 (current-buffer) (max (point-min) (- position 512)) position t))

(defun emacsvox-terminal--remember-boundary ()
  "Keep evidence of consumed output if a redraw can erase the marker."
  (when (emacsvox-terminal--property :replaces-rows)
    (let ((end (and emacsvox-terminal--output-frontier
                    (marker-position emacsvox-terminal--output-frontier))))
      (setq emacsvox-terminal--redraw-boundary
            (and end (> end (point-min))
                 (list emacsvox-terminal--output-frontier end
                       (emacsvox-terminal--boundary-fingerprint end)))))))

(defun emacsvox-terminal--collect-unfinished-output (question)
  "Finish the cached row once, keeping a waiting QUESTION separate."
  (when emacsvox-terminal--unfinished-output
    (let* ((screen emacsvox-terminal--screen-snapshot)
           (prompt (emacsvox-terminal--clear-redraw-prompt emacsvox-terminal--alternate-submission screen)))
      ;; A prompt on a separately erased screen can look like new output.
      ;; Leave its prefix unconsumed until we can tell the two apart.
      (unless (or prompt question)
        (emacsvox-terminal--retain-output-row (car emacsvox-terminal--unfinished-output)
                                        (cadr emacsvox-terminal--unfinished-output)))
      (when (and emacsvox-terminal--output-frontier
                 (or (not prompt) (equal prompt (emacsvox-terminal--alternate-prompt screen))))
        (emacsvox-terminal--forget-progress-tail)
        (set-marker emacsvox-terminal--output-frontier
                    (nth 2 emacsvox-terminal--unfinished-output))
        (emacsvox-terminal--remember-boundary)))
    (setq emacsvox-terminal--output-partial ""
          emacsvox-terminal--output-partial-truncated-p nil)
    (emacsvox-terminal--clear-unfinished-output))
  (emacsvox-terminal--prune-prompt-ranges emacsvox-terminal--output-frontier))

(defun emacsvox-terminal--collect-output-row (begin end wrapped &optional unfinished)
  "Collect rendered BEGIN through END.  WRAPPED marks a soft line break.
UNFINISHED caches a cursor row without advancing past a progress bar.
Use the wrap information supplied by the adapter before redisplay joins
scrollback lines.  This keeps escape sequences out of the reader."
  (let* ((pieces (emacsvox-terminal--output-pieces begin end))
         (room (max 0 (- (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-characters)
                         (if (eq emacsvox-eat-running-output 'latest) 0
                           emacsvox-terminal--collected-output-characters)
                         (length emacsvox-terminal--output-partial)))))
    (when (or pieces (not (string-empty-p emacsvox-terminal--output-partial))
              ;; Preserve genuine empty output rows, but never count a row
              ;; occupied solely by an identified prompt.
              (and (= begin end) (null emacsvox-terminal--prompt-ranges)))
      (dolist (piece pieces)
        (let* ((visible (emacsvox-terminal--visible-output (car piece) (cdr piece) room))
               (text (car visible)))
          (setq emacsvox-terminal--output-partial
                (concat emacsvox-terminal--output-partial
                        (emacsvox-terminal--sanitize-output-row text))
                emacsvox-terminal--output-partial-truncated-p
                (or emacsvox-terminal--output-partial-truncated-p (cdr visible))
                room (- room (length text)))))
      (unless wrapped
        (when (or unfinished (not (emacsvox-terminal--progress-bar-p emacsvox-terminal--output-partial)))
          (emacsvox-terminal--retain-output-row
           emacsvox-terminal--output-partial emacsvox-terminal--output-partial-truncated-p
           (unless unfinished
             (emacsvox-terminal--meter-fill-start begin end emacsvox-terminal--output-partial))))
        (setq emacsvox-terminal--output-partial ""
              emacsvox-terminal--output-partial-truncated-p nil)))))

(defun emacsvox-terminal--rendered-rows ()
  "Return the completed count and retained redacted rows in display order.
Only whole rows can corroborate a scrolled view.  Keep live markers,
style evidence and the collection buffer private."
  (when (and emacsvox-terminal--collected-output (not emacsvox-terminal--collected-output-truncated-p))
    (let (rows)
      (dolist (row emacsvox-terminal--collected-output)
        (push (emacsvox-terminal--finish-output-row row) rows))
      (cons emacsvox-terminal--collected-output-lines rows))))

(defun emacsvox-terminal--collected-output-text (&optional question)
  "Return pending output with QUESTION after any omission notice."
  (let ((text (mapconcat #'emacsvox-terminal--finish-output-row
                         (reverse emacsvox-terminal--collected-output) "\n"))
        (omitted (- emacsvox-terminal--collected-output-lines
                    (length emacsvox-terminal--collected-output))))
    (setq text (emacsvox-terminal--with-output-notices
                text emacsvox-terminal--collected-output-truncated-p omitted))
    (when question
      (setq text (if (string-blank-p text) question (concat text "\n" question))))
    (unless (string-empty-p (string-trim text)) text)))

(defun emacsvox-terminal--complete-output-rows (diff snapshot)
  "Return conservative complete output rows represented by DIFF and SNAPSHOT.
Only newly inserted main-screen rows before the terminal cursor qualify."
  (when (and (plist-get diff :text-changed)
             (not (plist-get diff :size-changed))
             (not (plist-get diff :alternate-screen-changed))
             (not (plist-get snapshot :alternate-screen)))
    (when-let* ((change (plist-get diff :row-change))
                (cursor-row (plist-get snapshot :cursor-row)))
      (let* ((old-rows (plist-get diff :old-rows))
             (new-rows (plist-get diff :new-rows))
             (changed-old-rows (plist-get change :old-rows))
             (changed-new-rows (plist-get change :new-rows))
             (overlap
              (and old-rows new-rows
                   (emacsvox-terminal--suffix-prefix-row-overlap
                    old-rows new-rows)))
             (start
              (cond
               ((null changed-old-rows)
                (plist-get change :start))
               ;; Some terminals append output by replacing one trailing
               ;; empty placeholder.  Its match with a leading empty screen
               ;; row is not useful evidence of scrolling.
               ((and
                 (= (length changed-old-rows) 1)
                 (> (length changed-new-rows) 1)
                 (string-empty-p (car changed-old-rows)))
                (plist-get change :start))
               ;; A final echoed input character and the command output can
               ;; arrive in the same burst.  Skip only that continued row.
               ((and
                 (plist-get diff :user-input)
                 (= (length changed-old-rows) 1)
                 (> (length changed-new-rows) 1)
                 (not (string-empty-p (car changed-old-rows)))
                 (string-prefix-p
                  (car changed-old-rows) (car changed-new-rows)))
                (1+ (plist-get change :start)))
               ((and overlap (> overlap 0)) overlap)))
             (end (and start (min cursor-row (length new-rows)))))
        (when (and start end (> end start))
          (emacsvox-terminal--list-slice new-rows start end))))))

(defun emacsvox-terminal--earlier-rows (snapshot)
  "Count rows in SNAPSHOT that began before foreground speech resumed."
  (or (when-let* ((boundary emacsvox-terminal--foreground-start)
                  (begin (plist-get snapshot :display-beginning))
                  ((< begin boundary)))
        (save-restriction
          (widen)
          (count-lines begin boundary)))
      0))

(defun emacsvox-terminal--take-rendered-output (screen)
  "Finish one burst in SCREEN and return its prompt and output facts.
An unfinished row or a marked prompt keeps its explanation in Latest mode."
  (emacsvox-terminal--check-rendered-output)
  (let* ((observed emacsvox-terminal--output-observed-p)
         (completed emacsvox-terminal--collected-output-lines)
         (latest (and (eq emacsvox-eat-running-output 'latest)
                      (not (or emacsvox-terminal--unfinished-output emacsvox-terminal--pending-prompt))
                      (emacsvox-terminal--finish-output-row emacsvox-terminal--latest-output-row)))
         (marked (and emacsvox-terminal--prompt-ranges t))
         (question (and emacsvox-terminal--unfinished-output (not emacsvox-terminal--interrupted-row)
                        (emacsvox-terminal--question-at-cursor screen)
                        (car emacsvox-terminal--unfinished-output)))
         (field (plist-get screen :reader-field))
         (answered (and (plist-get field :answer) emacsvox-terminal--unfinished-output
                        (equal (string-trim-right (plist-get field :prefix))
                               (string-trim-right (car emacsvox-terminal--unfinished-output)))))
         (_ (emacsvox-terminal--collect-unfinished-output (or question answered)))
         (prompt emacsvox-terminal--pending-prompt)
         (text (or latest (emacsvox-terminal--collected-output-text question))))
    (emacsvox-terminal--discard-prompt)
    (emacsvox-terminal--clear-collected-output)
    (cons prompt
          (append (when marked '(:prompt-output t))
                  (when (and observed (zerop completed)) '(:unfinished-output-only t))
                  (when observed '(:output-observed t))
                  (when (and question (not (or answered prompt)))
                    (list :shell-question question))
                  (when text (list :collected-output text))
                  (when latest '(:running-output t))))))

(defun emacsvox-terminal--resume-after-menu (begin cursor width)
  "Check a submitted menu between BEGIN and CURSOR at the current WIDTH."
  (when emacsvox-terminal--submitted-menu
    (pcase-let ((`(,start ,answer ,deadline) emacsvox-terminal--submitted-menu))
      (cond
       ((or (> (float-time) deadline) (< start begin))
        (emacsvox-terminal--forget-submitted-menu)
        nil)
       (t
        (save-excursion
          (goto-char start)
          ;; Only a completed logical line proves the new boundary. A terminal can
          ;; split that line at the right margin or deliver it in fragments.
          (let ((limit (min cursor
                            (+ start (* 2 (1+ (length answer)))))))
            (when (and (emacsvox-terminal--forward-output-line
                        limit width)
                       (equal answer (string-replace
                                      "\n" "" (car (emacsvox-terminal--display-content
                                                    start (1- (point)) nil)))))
              (emacsvox-terminal--clear-collected-output)
              (set-marker emacsvox-terminal--output-frontier (point))
              (setq emacsvox-terminal--output-observed-p t
                    emacsvox-terminal--output-partial ""
                    emacsvox-terminal--output-partial-truncated-p nil
                    emacsvox-terminal--output-skip-row-p nil)
              (emacsvox-terminal--forget-submitted-menu)
              t))))))))

(defun emacsvox-terminal--observe-output-progress (cursor display row-end end tail)
  "Check TAIL between DISPLAY and END before the next write at CURSOR.
An ordinary status can explain a change at ROW-END.  It cannot
authorise a redraw above that row."
  (let* ((frontier emacsvox-terminal--output-frontier)
         (ordinary (and frontier
                        (not (or emacsvox-terminal--output-skip-row-p emacsvox-terminal--paste-echo
                                 emacsvox-terminal--submitted-paste emacsvox-terminal--interrupted-row))))
         (rows (and ordinary (emacsvox-terminal--meter-rows display end frontier)))
         (status (and ordinary (not (consp tail)) (not emacsvox-terminal--prompt-ranges)
                      (string-empty-p emacsvox-terminal--output-partial)
                      (eql row-end (plist-get emacsvox-terminal--last-changed-screen :display-end))
                      (emacsvox-terminal--changed-cursor-row
                       emacsvox-terminal--last-screen-diff emacsvox-terminal--last-changed-screen)))
         (position (and (or status (consp tail)) (emacsvox-terminal--rendered-cursor-end cursor)))
         (progress (emacsvox-terminal--progress-start position row-end tail frontier status)))
    (when-let* ((above (plist-get progress :above)) ((not emacsvox-terminal--output-skip-row-p)))
      (set-marker frontier above))
    (when (or rows progress) (list :rows rows :start (plist-get progress :start)))))

(defun emacsvox-terminal--resume-output (begin cursor anchor tail progress)
  "Check continuity from BEGIN after CURSOR moved with ANCHOR.
Check the previous TAIL and PROGRESS evidence before moving the
output boundary.  A tentative meter must be confirmed before speech."
  (let ((frontier emacsvox-terminal--output-frontier)
        (rows (plist-get progress :rows)))
    (or (when-let* ((start (emacsvox-terminal--resume-progress-row
                            (plist-get progress :start) anchor frontier)))
          (set-marker frontier start))
        (and (= anchor cursor) (or (not rows) (= (car rows) frontier)))
        (and (consp tail) (= (car tail) anchor frontier))
        (emacsvox-terminal--padded-paste-p cursor anchor frontier)
        ;; The cursor can move into a blank row one chunk before writing.
        (when-let* ((rows) (start (emacsvox-terminal--resume-meter-row
                                   begin rows frontier)))
          (set-marker frontier start)))))

(defun emacsvox-terminal--collect-rows (limit width collect &optional before end)
  "Advance to the last complete row before LIMIT at terminal WIDTH.
When COLLECT is nil advance only past input.  BEFORE and END optionally
identify a progress bar and the limit of its repaint."
  (save-excursion
    (goto-char emacsvox-terminal--output-frontier)
    (let ((status (and emacsvox-terminal--progress-tail
                       (emacsvox-terminal--status-row emacsvox-terminal--last-screen-diff
                                                      emacsvox-terminal--last-changed-screen))))
      (when (and collect end) (emacsvox-terminal--observe-meter-width before limit end))
      (when-let* ((paste (emacsvox-terminal--match-paste-echo limit width)))
        (set-marker emacsvox-terminal--output-frontier (plist-get paste :through))
        (when (plist-get paste :complete)
          (setq emacsvox-terminal--output-partial ""
                emacsvox-terminal--output-partial-truncated-p nil
                emacsvox-terminal--output-skip-row-p (plist-get paste :occupied))))
      ;; Advance through the initial input row.  Leave any
      ;; possible continuation in the buffer until it is identified.
      (while (and (or emacsvox-terminal--output-skip-row-p
                      (and collect
                           (not (emacsvox-terminal--matching-paste-p))))
                  (<= (point) limit)
                  (search-forward "\n" limit t))
        (let* ((begin emacsvox-terminal--output-frontier)
               (end (emacsvox-terminal--completed-row-end begin (1- (point)) status))
               (wrapped (emacsvox-terminal--output-wrap-p (1- (point)) width)))
          (if emacsvox-terminal--output-skip-row-p
              (unless wrapped
                (setq emacsvox-terminal--output-skip-row-p nil))
            (unless (and (= begin end)
                         (string-empty-p emacsvox-terminal--output-partial)
                         (or (< end (1- (point)))
                             (zerop emacsvox-terminal--collected-output-lines)))
              (emacsvox-terminal--collect-output-row begin end wrapped))))
        (set-marker emacsvox-terminal--output-frontier (point))))))

(defun emacsvox-terminal--anchor (position)
  "Track new main-screen output from POSITION through repaint and scrolling."
  (unless emacsvox-terminal--output-frontier
    (setq emacsvox-terminal--output-frontier (make-marker)))
  (set-marker emacsvox-terminal--output-frontier position))

(defun emacsvox-terminal--anchor-input-row (cursor)
  "Exclude input from the start of CURSOR's row even if a repaint moves it."
  (emacsvox-terminal--anchor (save-excursion (goto-char cursor) (pos-bol)))
  (emacsvox-terminal--remember-boundary))

(defun emacsvox-terminal--resume-redraw (position)
  "Resume ordinary output collection at POSITION after a break in observation."
  (setq emacsvox-terminal--output-observed-p t
        emacsvox-terminal--output-skip-row-p nil)
  (emacsvox-terminal--anchor position))

(defun emacsvox-terminal--restore-boundary (limit)
  "Recover a displaced marker before LIMIT only if its preceding text matches."
  (when-let* ((saved emacsvox-terminal--redraw-boundary)
              ((eq (car saved) emacsvox-terminal--output-frontier))
              (end (nth 1 saved))
              ((< emacsvox-terminal--output-frontier end))
              ((<= end limit))
              ((equal (nth 2 saved) (emacsvox-terminal--boundary-fingerprint end))))
    (emacsvox-terminal--anchor end)))

(defun emacsvox-terminal--skip-marked-input (limit marked-p)
  "Pass over command rows ending by LIMIT where MARKED-P identifies input.
A bracketed paste or an Emacs draft can span several hard breaks.
Leave an unfinished input row anchored until its echo is complete."
  (save-excursion
    (goto-char emacsvox-terminal--output-frontier)
    (while (and (< (point) limit)
                (funcall marked-p (point)))
      (if (search-forward "\n" limit 'move)
          (progn
            (emacsvox-terminal--anchor (point))
            (setq emacsvox-terminal--output-skip-row-p nil))
        (setq emacsvox-terminal--output-skip-row-p t)))))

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
    (setq emacsvox-terminal--output-observed-p t)
    (emacsvox-terminal--clear-unfinished-output)
    (when (< limit from)
      (emacsvox-terminal--anchor limit))
    (when (> (- limit from) (emacsvox-terminal--burst-limit emacsvox-terminal--scan-limit))
      (save-excursion
        (goto-char limit)
        (forward-line (- (emacsvox-terminal--burst-limit emacsvox-terminal--maximum-output-lines)))
        (when (> (point) from)
          (setq emacsvox-terminal--collected-output-truncated-p t
                emacsvox-terminal--output-skip-row-p nil
                emacsvox-terminal--output-partial "")
          (emacsvox-terminal--anchor (point)))))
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
      (emacsvox-terminal--cache-row limit)))))

(defun emacsvox-terminal--observe-redraw (cursor width alternate &optional prompt marked-p)
  "Collect text up to CURSOR on a grid of WIDTH columns that replaces rows.
ALTERNATE hands output to the active application.  Only release the
ordinary output boundary on entry, preserving subsequent pane replies.
PROMPT and MARKED-P identify shell marks when the terminal supplies them."
  (let ((previous (plist-get emacsvox-terminal--screen-snapshot :alternate-screen)))
    (cond
     (alternate
      (unless previous (emacsvox-terminal--clear-output-frontier)))
     ((emacsvox-terminal--automatic-eligible-p)
      (if (or previous (not emacsvox-terminal--output-frontier))
          (emacsvox-terminal--resume-redraw (or prompt cursor))
        (emacsvox-terminal--restore-boundary (or prompt cursor))
        (emacsvox-terminal--collect-redraw cursor width prompt (or marked-p #'ignore)))
      (emacsvox-terminal--remember-boundary)))))

(defun emacsvox-terminal--discard-rendered-output (reason)
  "Discard a redraw for REASON, including its tail until the burst settles."
  (emacsvox-terminal--diagnose-output 'discarded reason)
  (emacsvox-terminal--clear-collected-output)
  (emacsvox-terminal--forget-progress-tail)
  (emacsvox-terminal--forget-paste-end)
  (setq emacsvox-terminal--output-observed-p t
        emacsvox-terminal--output-continuity-lost-p t
        emacsvox-terminal--output-partial ""
        emacsvox-terminal--output-partial-truncated-p nil))

(defun emacsvox-terminal--check-rendered-output ()
  "Confirm a provisional redraw before speech, after all its chunks arrive."
  (when (emacsvox-terminal--unconfirmed-meter-p)
    ;; The next newline must not turn this redraw into fresh output.
    (when (and emacsvox-terminal--output-frontier emacsvox-terminal--unfinished-output)
      (set-marker emacsvox-terminal--output-frontier (nth 2 emacsvox-terminal--unfinished-output)))
    (emacsvox-terminal--discard-rendered-output 'continuity-unproven)))

(defun emacsvox-terminal--begin-append (display display-cursor end size alternate)
  "Capture the output boundary just before an incremental write.
DISPLAY marks the top of the grid, DISPLAY-CURSOR its cursor and END
the last buffer position.  Keep SIZE and the ALTERNATE grid flag for
comparison after the write.  Release the returned anchor on every exit."
  (let* (;; A shell can move up to remove paste highlighting in pieces.
         (cursor (if (emacsvox-terminal--submitted-paste-at-p end emacsvox-terminal--output-frontier)
                     end
                   ;; A carriage return can back up into the old prompt.
                   (save-excursion (goto-char display-cursor) (min end (pos-eol)))))
         (collect (emacsvox-terminal--render-eligible-p))
         ;; Check the end of a paste even if the terminal is muted.
         (tail (and (or collect (emacsvox-terminal--paste-input-p))
                    (not alternate)
                    (emacsvox-terminal--output-tail
                     cursor end (unless emacsvox-terminal--output-skip-row-p
                                  emacsvox-terminal--output-frontier))))
         (progress (and collect tail
                        (emacsvox-terminal--observe-output-progress
                         display-cursor display cursor end tail))))
    (unless emacsvox-terminal--output-frontier
      (emacsvox-terminal--anchor cursor)
      (when (and collect (not alternate))
        (save-excursion
          ;; Menu choices can finish several bursts after the question.
          (goto-char end)
          (skip-chars-backward " \t\n" cursor)
          (setq emacsvox-terminal--foreground-start (copy-marker (point)))
          (goto-char cursor)
          ;; Inserting at the start of this row distinguishes a repaint.
          (let ((start (max (pos-bol) (marker-position display))))
            (when (< start cursor)
              (setq emacsvox-terminal--interrupted-row (copy-marker start t)))))))
    (list :display display :cursor cursor :size size :alternate alternate
          :anchor (copy-marker cursor) :tail tail :collect collect :progress progress)))

(defun emacsvox-terminal--observe-append (before begin display cursor end size alternate)
  "Compare BEFORE with the new grid and collect completed rows.
BEGIN and END bound the buffer.  DISPLAY, CURSOR, SIZE and ALTERNATE
describe the grid after the emulator has finished writing."
  (let ((tail (plist-get before :tail))
        (anchor (plist-get before :anchor))
        (collect (plist-get before :collect))
        (width (car (plist-get before :size))))
    (setq emacsvox-terminal--output-observed-p t)
    (when (and emacsvox-terminal--interrupted-row
               (or alternate
                   (save-excursion
                     (goto-char cursor)
                     (/= (max (pos-bol) display) emacsvox-terminal--interrupted-row))))
      (set-marker emacsvox-terminal--interrupted-row nil)
      (setq emacsvox-terminal--interrupted-row nil))
    (when (and emacsvox-terminal--paste-ended-at
               (/= emacsvox-terminal--paste-ended-at (emacsvox-terminal--rendered-cursor-end cursor)))
      (emacsvox-terminal--forget-paste-end))
    (if (and tail (not emacsvox-terminal--prompt-overflow-p)
             (eq display (plist-get before :display))
             (equal size (plist-get before :size))
             (not alternate)
             (<= begin emacsvox-terminal--output-frontier end)
             (or (emacsvox-terminal--resume-after-menu begin cursor width)
                 (and (not emacsvox-terminal--output-continuity-lost-p)
                      (emacsvox-terminal--resume-output
                       begin (plist-get before :cursor) anchor tail
                       (plist-get before :progress)))))
        (emacsvox-terminal--collect-rows cursor width collect tail end)
      (emacsvox-terminal--discard-rendered-output
       (if tail 'continuity-unproven 'collection-ineligible))
      ;; A full-window paste can relocate its own prompt.
      (emacsvox-terminal--reset-paste (and tail (not alternate)))
      ;; A hard break or a new screen can end a muted input echo.
      (when (and emacsvox-terminal--output-skip-row-p
                 (or (xor (plist-get before :alternate) alternate)
                     (save-excursion
                       (goto-char anchor)
                       (emacsvox-terminal--forward-output-line cursor width))))
        (setq emacsvox-terminal--output-skip-row-p nil))
      (set-marker emacsvox-terminal--output-frontier cursor))
    (if collect
        (emacsvox-terminal--capture-unfinished-output begin cursor end alternate)
      (set-marker emacsvox-terminal--output-frontier cursor))))

(defun emacsvox-terminal--append-failed ()
  "Discard the unverified output and remember that the grid changed."
  (emacsvox-terminal--clear-output-frontier)
  (setq emacsvox-terminal--output-observed-p t))

(provide 'emacsvox-terminal-render)
;;; emacsvox-terminal-render.el ends here
