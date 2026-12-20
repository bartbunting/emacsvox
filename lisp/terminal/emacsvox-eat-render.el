;;; emacsvox-eat-render.el --- EAT rendered output and prompt markers  -*- lexical-binding: t; -*-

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

;; Observe rendered cells before redisplay trims scrollback.  Follow
;; soft wraps, marked prompts, paste echoes and unfinished rows in EAT.
;; Only redacted, bounded results leave the collector.

;;; Code:

(require 'emacsvox-eat-feedback)
(require 'emacsvox-eat-focus)
(require 'emacsvox-preamble)
(require 'emacsvox-eat-capture)
(require 'emacsvox-eat-action)
(require 'emacsvox-eat-shell)
(require 'emacsvox-eat-marked-prompt)
(require 'emacsvox-eat-paste)
(require 'emacsvox-eat-progress)
(eval-when-compile (require 'cl-lib))
(defvar eat-terminal)

(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-running-output)
(declare-function eat-term-beginning "eat" (terminal))
(declare-function eat-term-display-beginning "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(declare-function eat-term-size "eat" (terminal))
(declare-function eat-term-parameter "eat" (terminal parameter))

(defvar-local emacsvox-eat--output-frontier nil
  "Owned marker at the first unfinished rendered output row.")

(defvar-local emacsvox-terminal--redraw-boundary nil
  "Marker, position and fingerprint of the last consumed output boundary.")

(defvar-local emacsvox-eat--interrupted-row nil
  "Marker at the first cell of a row partly drawn before speech resumed.")

(defvar-local emacsvox-eat--foreground-start nil
  "Marker separating earlier terminal content from new foreground output.")

(defvar-local emacsvox-eat--output-skip-row-p nil
  "Non-nil when the unfinished rendered row belongs to terminal input.
The value `protected' also excludes delayed echo from screen observation.")

(defvar-local emacsvox-eat--output-partial ""
  "Bounded redacted soft-wrapped prefix of the unfinished logical line.")

(defvar-local emacsvox-eat--output-partial-truncated-p nil
  "Non-nil when the unfinished logical line exceeded the collection budget.")

(defvar-local emacsvox-eat--collected-output nil
  "Bounded redacted rows awaiting presentation, newest first.
Each row holds text or (TEXT . CUT) while a possible meter is unconfirmed.")

(defvar-local emacsvox-eat--collected-output-lines 0
  "Number of completed output rows observed in the pending burst.")

(defvar-local emacsvox-eat--collected-output-characters 0
  "Number of output characters retained in the pending burst.")

(defvar-local emacsvox-eat--collected-output-truncated-p nil
  "Non-nil when the pending burst exceeded its character budget.")

(defvar-local emacsvox-eat--latest-output-row nil
  "Last complete line in the pending burst when sampling running output.")

(defvar-local emacsvox-eat--output-series 0
  "Identity of output collected continuously since the last input boundary.")

(defvar-local emacsvox-eat--unfinished-output nil
  "Cached unfinished output: bounded redacted text, truncation flag, end marker.")

(defvar-local emacsvox-eat--output-observed-p nil
  "Non-nil when the pending burst has a rendered-output observation.")

(defvar-local emacsvox-eat--output-continuity-lost-p nil
  "Non-nil when the pending burst can no longer be collected as appended output.")

(defvar-local emacsvox-eat--submitted-menu nil
  "Question marker, expected rendered answer and deadline for a submitted menu.")

(defun emacsvox-eat--remember-menu-submit ()
  "Track EAT's expected menu confirmation at the rendered question marker."
  (when-let* (((emacsvox-terminal--live-p))
              ((not emacsvox-eat--secure-input-active-p))
              (snapshot emacsvox-eat--screen-snapshot)
              ((not (plist-get snapshot :alternate-screen)))
              ((emacsvox-eat--automatic-eligible-p))
              (menu (emacsvox-eat--question-menu
                     (plist-get snapshot :rows) (plist-get snapshot :cursor-row)
                     (car (plist-get snapshot :size))))
              ((plist-get menu :expo)))
    (emacsvox-eat--forget-submitted-menu)
    (save-excursion
      (goto-char (eat-term-display-beginning eat-terminal))
      (forward-line (plist-get menu :question-row))
      (setq emacsvox-eat--submitted-menu
            (list (point-marker)
                  (concat "✔ " (plist-get menu :question) " › "
                          (nth (plist-get menu :index) (plist-get menu :choices)))
                  (+ (float-time) emacsvox-eat--navigation-timeout))))))

(defun emacsvox-eat--forget-submitted-menu ()
  "Release the marker for the last submitted terminal menu."
  (when emacsvox-eat--submitted-menu
    (set-marker (car emacsvox-eat--submitted-menu) nil)
    (setq emacsvox-eat--submitted-menu nil)))

(defun emacsvox-eat--running-eligible-p ()
  "Whether a shell can speak completed rows before its final prompt."
  (not (or emacsvox-eat--interaction-interrupted emacsvox-eat--secure-input-active-p
           emacsvox-eat--submitted-paste emacsvox-eat--paste-echo)))

(defun emacsvox-eat--clear-collected-output ()
  "Discard the pending bounded output collection."
  (emacsvox-eat--clear-unfinished-output)
  (emacsvox-eat--clear-submitted-paste)
  (emacsvox-eat--clear-meter-evidence)
  (setq emacsvox-eat--collected-output nil
        emacsvox-eat--latest-output-row nil
        emacsvox-eat--collected-output-lines 0
        emacsvox-eat--collected-output-characters 0
        emacsvox-eat--collected-output-truncated-p nil
        emacsvox-eat--output-continuity-lost-p nil
        emacsvox-eat--output-observed-p nil))

(defun emacsvox-eat--clear-output-frontier (&optional keep-paste)
  "Discard rendered-output continuity and its pending collection.
With KEEP-PASTE, keep only the evidence needed to exclude an input echo."
  (emacsvox-eat--forget-submitted-menu)
  (emacsvox-eat--forget-progress-tail)
  (cl-incf emacsvox-eat--output-series)
  (when (markerp emacsvox-eat--output-frontier)
    (set-marker emacsvox-eat--output-frontier nil))
  (when emacsvox-eat--foreground-start
    (set-marker emacsvox-eat--foreground-start nil)
    (setq emacsvox-eat--foreground-start nil))
  (when emacsvox-eat--interrupted-row
    (set-marker emacsvox-eat--interrupted-row nil)
    (setq emacsvox-eat--interrupted-row nil))
  ;; A pending input echo still belongs to the command after a focus
  ;; change or a pause in automatic speech. Keep the row excluded.
  (emacsvox-eat--clear-collected-output)
  (emacsvox-eat--cancel-submission)
  (unless keep-paste (emacsvox-eat--reset-paste))
  (setq emacsvox-eat--output-frontier nil
        emacsvox-terminal--redraw-boundary nil
        emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil))

(defun emacsvox-eat--submitted-paste-boundary ()
  "Return the input boundary when a verified paste ends at the live cursor."
  (when (emacsvox-eat--paste-input-p)
    (save-restriction
      (widen)
      (pcase (emacsvox-terminal--call :paste-bounds)
        (`(,begin ,display ,end)
         (emacsvox-eat--submit-paste begin display end emacsvox-eat--output-skip-row-p))))))

(defun emacsvox-eat--begin-input-echo (&optional submit insert)
  "Exclude the current input row from output collection.
A SUBMIT can arrive before the terminal echoes a preceding paste.
INSERT means more input may extend the last pasted row."
  (emacsvox-eat--forget-submitted-menu)
  (emacsvox-eat--cancel-submission)
  (cl-incf emacsvox-eat--output-series)
  (emacsvox-eat--forget-progress-tail)
  (emacsvox-eat--clear-unfinished-output)
  ;; Another key can arrive before the program finishes echoing protected
  ;; input. Only a line boundary or identified prompt can release that row.
  (emacsvox-eat--clear-submitted-paste)
  (unless (eq emacsvox-eat--output-skip-row-p 'protected)
    (if-let* ((boundary (and submit (emacsvox-eat--submitted-paste-boundary))))
        ;; An empty final row can already receive the reply.
        (progn
          (unless emacsvox-eat--output-frontier
            (setq emacsvox-eat--output-frontier (make-marker)))
          (set-marker emacsvox-eat--output-frontier (plist-get boundary :through))
          (setq emacsvox-eat--output-skip-row-p (plist-get boundary :occupied)))
      (setq emacsvox-eat--output-skip-row-p t)))
  (emacsvox-eat--paste-input insert)
  (setq emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil))

(defun emacsvox-eat--forget-input-echo (&optional protected)
  "Drop paste evidence and exclude any delayed PROTECTED input through wraps."
  (emacsvox-eat--reset-paste)
  (setq emacsvox-eat--output-skip-row-p (and protected 'protected)))

(defun emacsvox-eat--render-eligible-p ()
  "Whether foreground rendering can contribute to automatic speech."
  (and emacsvox-eat-autospeak (not emacsvox-eat--interpretation-paused)
       (emacsvox-eat--foreground-p)))

(defun emacsvox-eat--prompt-ui-command (terminal command)
  "Preserve TERMINAL's UI callback and observe its parsed prompt COMMAND."
  (let ((original (eat-term-parameter terminal 'emacsvox-eat-original-ui-command)))
    (prog1 (funcall original terminal command)
      (when (and (eq terminal eat-terminal)
                 (local-variable-p 'emacsvox-eat--generation))
        (condition-case nil
            (unless (or emacsvox-eat--secure-input-active-p
                        (eat-term-in-alternative-display-p terminal))
              (pcase (emacsvox-eat--observe-prompt-command
                      command emacsvox-eat--output-frontier (emacsvox-eat--render-eligible-p))
                ('start
                 ;; The marked prompt owns feedback even before its end arrives.
                 (emacsvox-eat--cancel-submission)
                 (emacsvox-eat--cancel-tracked-action))
                ('end
                 ;; A prompt can follow protected input without a newline.
                 (when (eq emacsvox-eat--output-skip-row-p 'protected)
                   (setq emacsvox-eat--output-skip-row-p t)))))
          (error
           (emacsvox-eat--clear-prompt-state)
           (emacsvox-aural-diagnostic-log-event
            'eat-prompt-observation :decision 'discarded :reason 'observation-error
            :generation emacsvox-eat--generation)))))))

(defun emacsvox-eat--clear-unfinished-output ()
  "Discard the bounded unfinished row and its owned end marker."
  (when emacsvox-eat--unfinished-output
    (set-marker (nth 2 emacsvox-eat--unfinished-output) nil))
  (setq emacsvox-eat--unfinished-output nil))

(defun emacsvox-eat--capture-unfinished-output ()
  "Cache bounded, redacted unfinished output before redisplay can trim it."
  (emacsvox-eat--clear-unfinished-output)
  (when (and emacsvox-eat--output-frontier
             (not emacsvox-eat--prompt-overflow-p)
             (not (emacsvox-eat--matching-paste-p))
             (not emacsvox-eat--output-skip-row-p)
             (not (eat-term-in-alternative-display-p eat-terminal)))
    (let* ((cursor (eat-term-display-cursor eat-terminal))
           (end (min (emacsvox-eat--rendered-cursor-end cursor) (eat-term-end eat-terminal))))
      (when (and (<= (eat-term-beginning eat-terminal)
                     emacsvox-eat--output-frontier end)
                 (or (< emacsvox-eat--output-frontier end)
                     (not (string-empty-p emacsvox-eat--output-partial))))
        (emacsvox-terminal--cache-row end)))))

(defun emacsvox-terminal--cache-row (end)
  "Retain one unfinished output row up to END until the display settles."
  ;; Give a possible question its own budget.  Charge ordinary
  ;; unfinished text to the burst only when it settles.
  (let ((emacsvox-eat--collected-output nil)
        (emacsvox-eat--latest-output-row nil)
        (emacsvox-eat--collected-output-lines 0)
        (emacsvox-eat--collected-output-characters 0)
        (emacsvox-eat--collected-output-truncated-p nil)
        (emacsvox-eat--output-partial emacsvox-eat--output-partial)
        (emacsvox-eat--output-partial-truncated-p
         emacsvox-eat--output-partial-truncated-p))
    (emacsvox-eat--collect-output-row emacsvox-eat--output-frontier end nil 'unfinished)
    (unless emacsvox-eat--collected-output
      ;; An identified prompt occupied the whole tail.  Advance past
      ;; it even though there is no ordinary text to retain.
      (set-marker emacsvox-eat--output-frontier end))
    (when (and emacsvox-eat--collected-output
               (not (emacsvox-eat--progress-bar-p (car emacsvox-eat--collected-output))))
      (setq emacsvox-eat--unfinished-output
            (list (car emacsvox-eat--collected-output)
                  emacsvox-eat--collected-output-truncated-p
                  (copy-marker end))))))

(defun emacsvox-eat--retain-output-row (text truncated &optional cut)
  "Count redacted TEXT, respecting TRUNCATED and a potential meter CUT.
The meter may finish rendering in a later chunk of the same burst."
  (when (and cut (not truncated)
             (emacsvox-eat--confirmed-meter-cut-p text cut emacsvox-eat--collected-output))
    (setq text (substring text 0 cut) cut nil))
  (when (and (eq emacsvox-eat-running-output 'latest) (not (string-blank-p text)))
    (setq emacsvox-eat--latest-output-row
          (cond (truncated (concat text " … output truncated"))
                (cut (cons text cut))
                (t text))))
  (cl-incf emacsvox-eat--collected-output-lines)
  (when (<= emacsvox-eat--collected-output-lines
            (emacsvox-eat--burst-limit emacsvox-eat--maximum-output-lines))
    (let ((room (max 0 (- (emacsvox-eat--burst-limit emacsvox-eat--maximum-output-characters)
                          emacsvox-eat--collected-output-characters))))
      (when (> (length text) room)
        (setq text (substring text 0 room) truncated t))
      (push (if (and cut (not truncated)) (cons text cut) text) emacsvox-eat--collected-output)
      (cl-incf emacsvox-eat--collected-output-characters (1+ (length text)))
      (when truncated (setq emacsvox-eat--collected-output-truncated-p t)))))

(defun emacsvox-terminal--boundary-fingerprint (position)
  "Identify up to 512 characters before POSITION without retaining text."
  (secure-hash 'sha256 (current-buffer) (max (point-min) (- position 512)) position t))

(defun emacsvox-terminal--remember-boundary ()
  "Keep evidence of consumed output if a redraw can erase the marker."
  (when (emacsvox-terminal--property :replaces-rows)
    (let ((end (and emacsvox-eat--output-frontier
                    (marker-position emacsvox-eat--output-frontier))))
      (setq emacsvox-terminal--redraw-boundary
            (and end (> end (point-min))
                 (list emacsvox-eat--output-frontier end
                       (emacsvox-terminal--boundary-fingerprint end)))))))

(defun emacsvox-eat--collect-unfinished-output (question)
  "Finish the cached row once, keeping a waiting QUESTION separate."
  (when emacsvox-eat--unfinished-output
    (let* ((screen emacsvox-eat--screen-snapshot)
           (prompt (emacsvox-eat--clear-redraw-prompt emacsvox-eat--alternate-submission screen)))
      ;; A prompt on a separately erased screen can look like new output.
      ;; Leave its prefix unconsumed until we can tell the two apart.
      (unless (or prompt question)
        (emacsvox-eat--retain-output-row (car emacsvox-eat--unfinished-output)
                                        (cadr emacsvox-eat--unfinished-output)))
      (when (and emacsvox-eat--output-frontier
                 (or (not prompt) (equal prompt (emacsvox-eat--alternate-prompt screen))))
        (emacsvox-eat--forget-progress-tail)
        (set-marker emacsvox-eat--output-frontier
                    (nth 2 emacsvox-eat--unfinished-output))
        (emacsvox-terminal--remember-boundary)))
    (setq emacsvox-eat--output-partial ""
          emacsvox-eat--output-partial-truncated-p nil)
    (emacsvox-eat--clear-unfinished-output))
  (emacsvox-eat--prune-prompt-ranges emacsvox-eat--output-frontier))

(defun emacsvox-eat--collect-output-row (begin end wrapped &optional unfinished)
  "Collect rendered BEGIN through END.  WRAPPED marks a soft line break.
UNFINISHED caches a cursor row without advancing past a progress bar.
EAT marks inserted wrap newlines in the rendered buffer.  Read this property
before redisplay joins scrollback lines, without parsing terminal escapes."
  (let* ((pieces (emacsvox-eat--output-pieces begin end))
         (room (max 0 (- (emacsvox-eat--burst-limit emacsvox-eat--maximum-output-characters)
                         (if (eq emacsvox-eat-running-output 'latest) 0
                           emacsvox-eat--collected-output-characters)
                         (length emacsvox-eat--output-partial)))))
    (when (or pieces (not (string-empty-p emacsvox-eat--output-partial))
              ;; Preserve genuine empty output rows, but never count a row
              ;; occupied solely by an identified prompt.
              (and (= begin end) (null emacsvox-eat--prompt-ranges)))
      (dolist (piece pieces)
        (let* ((visible (emacsvox-eat--visible-output (car piece) (cdr piece) room))
               (text (car visible)))
          (setq emacsvox-eat--output-partial
                (concat emacsvox-eat--output-partial
                        (emacsvox-eat--sanitize-output-row text))
                emacsvox-eat--output-partial-truncated-p
                (or emacsvox-eat--output-partial-truncated-p (cdr visible))
                room (- room (length text)))))
      (unless wrapped
        (when (or unfinished (not (emacsvox-eat--progress-bar-p emacsvox-eat--output-partial)))
          (emacsvox-eat--retain-output-row
           emacsvox-eat--output-partial emacsvox-eat--output-partial-truncated-p
           (unless unfinished
             (emacsvox-eat--meter-fill-start begin end emacsvox-eat--output-partial))))
        (setq emacsvox-eat--output-partial ""
              emacsvox-eat--output-partial-truncated-p nil)))))

(defun emacsvox-eat--rendered-rows ()
  "Return the completed count and retained redacted rows in display order.
Only whole rows can corroborate a scrolled view.  Keep live markers,
style evidence and the collection buffer private."
  (when (and emacsvox-eat--collected-output (not emacsvox-eat--collected-output-truncated-p))
    (let (rows)
      (dolist (row emacsvox-eat--collected-output)
        (push (emacsvox-eat--finish-output-row row) rows))
      (cons emacsvox-eat--collected-output-lines rows))))

(defun emacsvox-eat--collected-output-text (&optional question)
  "Return pending output with QUESTION after any omission notice."
  (let ((text (mapconcat #'emacsvox-eat--finish-output-row
                         (reverse emacsvox-eat--collected-output) "\n"))
        (omitted (- emacsvox-eat--collected-output-lines
                    (length emacsvox-eat--collected-output))))
    (setq text (emacsvox-eat--with-output-notices
                text emacsvox-eat--collected-output-truncated-p omitted))
    (when question
      (setq text (if (string-blank-p text) question (concat text "\n" question))))
    (unless (string-empty-p (string-trim text)) text)))

(defun emacsvox-eat--complete-output-rows (diff snapshot)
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
                   (emacsvox-eat--suffix-prefix-row-overlap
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
          (emacsvox-eat--list-slice new-rows start end))))))

(defun emacsvox-eat--earlier-rows (snapshot)
  "Count rows in SNAPSHOT that began before foreground speech resumed."
  (or (when-let* ((boundary emacsvox-eat--foreground-start)
                  (begin (plist-get snapshot :display-beginning))
                  ((< begin boundary)))
        (save-restriction
          (widen)
          (count-lines begin boundary)))
      0))

(defun emacsvox-eat--take-rendered-output (screen)
  "Finish one burst in SCREEN and return its prompt and output facts.
An unfinished row or a marked prompt keeps its explanation in Latest mode."
  (emacsvox-eat--check-rendered-output)
  (let* ((observed emacsvox-eat--output-observed-p)
         (completed emacsvox-eat--collected-output-lines)
         (latest (and (eq emacsvox-eat-running-output 'latest)
                      (not (or emacsvox-eat--unfinished-output emacsvox-eat--pending-prompt))
                      (emacsvox-eat--finish-output-row emacsvox-eat--latest-output-row)))
         (marked (and emacsvox-eat--prompt-ranges t))
         (question (and emacsvox-eat--unfinished-output (not emacsvox-eat--interrupted-row)
                        (emacsvox-eat--question-at-cursor screen)
                        (car emacsvox-eat--unfinished-output)))
         (field (plist-get screen :reader-field))
         (answered (and (plist-get field :answer) emacsvox-eat--unfinished-output
                        (equal (string-trim-right (plist-get field :prefix))
                               (string-trim-right (car emacsvox-eat--unfinished-output)))))
         (_ (emacsvox-eat--collect-unfinished-output (or question answered)))
         (prompt emacsvox-eat--pending-prompt)
         (text (or latest (emacsvox-eat--collected-output-text question))))
    (emacsvox-eat--discard-prompt)
    (emacsvox-eat--clear-collected-output)
    (cons prompt
          (append (when marked '(:prompt-output t))
                  (when (and observed (zerop completed)) '(:unfinished-output-only t))
                  (when observed '(:output-observed t))
                  (when (and question (not (or answered prompt)))
                    (list :shell-question question))
                  (when text (list :collected-output text))
                  (when latest '(:running-output t))))))

(defun emacsvox-eat--resume-after-menu (terminal)
  "Resume ordinary output after TERMINAL replaces a submitted menu with its answer."
  (when emacsvox-eat--submitted-menu
    (pcase-let ((`(,start ,answer ,deadline) emacsvox-eat--submitted-menu))
      (cond
       ((or (> (float-time) deadline) (< start (eat-term-beginning terminal)))
        (emacsvox-eat--forget-submitted-menu)
        nil)
       (t
        (save-excursion
          (goto-char start)
          ;; Only a completed logical line proves the new boundary. EAT may
          ;; split that line at the right margin or deliver it in fragments.
          (let ((limit (min (eat-term-display-cursor terminal)
                            (+ start (* 2 (1+ (length answer)))))))
            (when (and (emacsvox-eat--forward-output-line
                        limit (car (eat-term-size terminal)))
                       (equal answer (string-replace
                                      "\n" "" (car (emacsvox-eat--display-content
                                                    start (1- (point)) nil)))))
              (emacsvox-eat--clear-collected-output)
              (set-marker emacsvox-eat--output-frontier (point))
              (setq emacsvox-eat--output-observed-p t
                    emacsvox-eat--output-partial ""
                    emacsvox-eat--output-partial-truncated-p nil
                    emacsvox-eat--output-skip-row-p nil)
              (emacsvox-eat--forget-submitted-menu)
              t))))))))

(defun emacsvox-eat--observe-output-progress (cursor display row-end end tail)
  "Check TAIL between DISPLAY and END before the next write at CURSOR.
An ordinary status can explain a change at ROW-END.  It cannot
authorise a redraw above that row."
  (let* ((frontier emacsvox-eat--output-frontier)
         (ordinary (and frontier
                        (not (or emacsvox-eat--output-skip-row-p emacsvox-eat--paste-echo
                                 emacsvox-eat--submitted-paste emacsvox-eat--interrupted-row))))
         (rows (and ordinary (emacsvox-eat--meter-rows display end frontier)))
         (status (and ordinary (not (consp tail)) (not emacsvox-eat--prompt-ranges)
                      (string-empty-p emacsvox-eat--output-partial)
                      (eql row-end (plist-get emacsvox-eat--last-changed-screen :display-end))
                      (emacsvox-eat--changed-cursor-row
                       emacsvox-eat--last-screen-diff emacsvox-eat--last-changed-screen)))
         (position (and (or status (consp tail)) (emacsvox-eat--rendered-cursor-end cursor)))
         (progress (emacsvox-eat--progress-start position row-end tail frontier status)))
    (when-let* ((above (plist-get progress :above)) ((not emacsvox-eat--output-skip-row-p)))
      (set-marker frontier above))
    (when (or rows progress) (list :rows rows :start (plist-get progress :start)))))

(defun emacsvox-eat--resume-output (terminal cursor anchor tail progress)
  "Confirm a continuous write in TERMINAL after CURSOR moved with ANCHOR.
Check the previous TAIL and PROGRESS evidence before moving the
output boundary.  A tentative meter must be confirmed before speech."
  (let ((frontier emacsvox-eat--output-frontier)
        (rows (plist-get progress :rows)))
    (or (when-let* ((start (emacsvox-eat--resume-progress-row
                            (plist-get progress :start) anchor frontier)))
          (set-marker frontier start))
        (and (= anchor cursor) (or (not rows) (= (car rows) frontier)))
        (and (consp tail) (= (car tail) anchor frontier))
        (emacsvox-eat--padded-paste-p cursor anchor frontier)
        ;; The cursor can move into a blank row one chunk before writing.
        (when-let* ((rows) (start (emacsvox-eat--resume-meter-row
                                   (eat-term-beginning terminal) rows frontier)))
          (set-marker frontier start)))))

(defun emacsvox-eat--collect-completed-rows (terminal width before collect)
  "Follow output in TERMINAL at WIDTH from the tail seen BEFORE rendering.
When COLLECT is nil, advance only through input echo."
  (emacsvox-terminal--collect-rows
   (eat-term-display-cursor terminal) width collect before (eat-term-end terminal)))

(defun emacsvox-terminal--collect-rows (limit width collect &optional before end)
  "Advance to the last complete row before LIMIT at terminal WIDTH.
When COLLECT is nil advance only past input.  BEFORE and END optionally
identify a progress bar and the limit of its repaint."
  (save-excursion
    (goto-char emacsvox-eat--output-frontier)
    (let ((status (and emacsvox-eat--progress-tail
                       (emacsvox-eat--status-row emacsvox-eat--last-screen-diff
                                                 emacsvox-eat--last-changed-screen))))
      (when (and collect end) (emacsvox-eat--observe-meter-width before limit end))
      (when-let* ((paste (emacsvox-eat--match-paste-echo limit width)))
        (set-marker emacsvox-eat--output-frontier (plist-get paste :through))
        (when (plist-get paste :complete)
          (setq emacsvox-eat--output-partial ""
                emacsvox-eat--output-partial-truncated-p nil
                emacsvox-eat--output-skip-row-p (plist-get paste :occupied))))
      ;; Advance through the initial input row.  Leave any
      ;; possible continuation in the buffer until it is identified.
      (while (and (or emacsvox-eat--output-skip-row-p
                      (and collect
                           (not (emacsvox-eat--matching-paste-p))))
                  (<= (point) limit)
                  (search-forward "\n" limit t))
        (let* ((begin emacsvox-eat--output-frontier)
               (end (emacsvox-eat--completed-row-end begin (1- (point)) status))
               (wrapped (emacsvox-eat--output-wrap-p (1- (point)) width)))
          (if emacsvox-eat--output-skip-row-p
              (unless wrapped
                (setq emacsvox-eat--output-skip-row-p nil))
            (unless (and (= begin end)
                         (string-empty-p emacsvox-eat--output-partial)
                         (or (< end (1- (point)))
                             (zerop emacsvox-eat--collected-output-lines)))
              (emacsvox-eat--collect-output-row begin end wrapped))))
        (set-marker emacsvox-eat--output-frontier (point))))))

(defun emacsvox-terminal--anchor (position)
  "Track new main-screen output from POSITION through repaint and scrolling."
  (unless emacsvox-eat--output-frontier
    (setq emacsvox-eat--output-frontier (make-marker)))
  (set-marker emacsvox-eat--output-frontier position))

(defun emacsvox-terminal--resume-redraw (position)
  "Resume ordinary output collection at POSITION after a break in observation."
  (setq emacsvox-eat--output-observed-p t
        emacsvox-eat--output-skip-row-p nil)
  (emacsvox-terminal--anchor position))

(defun emacsvox-terminal--restore-boundary (limit)
  "Recover a displaced marker before LIMIT only if its preceding text matches."
  (when-let* ((saved emacsvox-terminal--redraw-boundary)
              ((eq (car saved) emacsvox-eat--output-frontier))
              (end (nth 1 saved))
              ((< emacsvox-eat--output-frontier end))
              ((<= end limit))
              ((equal (nth 2 saved) (emacsvox-terminal--boundary-fingerprint end))))
    (emacsvox-terminal--anchor end)))

(defun emacsvox-terminal--skip-marked-input (limit marked-p)
  "Pass over command rows ending by LIMIT where MARKED-P identifies input.
A bracketed paste or an Emacs draft can span several hard breaks.
Leave an unfinished input row anchored until its echo is complete."
  (save-excursion
    (goto-char emacsvox-eat--output-frontier)
    (while (and (< (point) limit)
                (funcall marked-p (point)))
      (if (search-forward "\n" limit 'move)
          (progn
            (emacsvox-terminal--anchor (point))
            (setq emacsvox-eat--output-skip-row-p nil))
        (setq emacsvox-eat--output-skip-row-p t)))))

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
        (from (marker-position emacsvox-eat--output-frontier)))
    (setq emacsvox-eat--output-observed-p t)
    (emacsvox-eat--clear-unfinished-output)
    (when (< limit from)
      (emacsvox-terminal--anchor limit))
    (when (> (- limit from) (emacsvox-eat--burst-limit emacsvox-terminal--scan-limit))
      (save-excursion
        (goto-char limit)
        (forward-line (- (emacsvox-eat--burst-limit emacsvox-eat--maximum-output-lines)))
        (when (> (point) from)
          (setq emacsvox-eat--collected-output-truncated-p t
                emacsvox-eat--output-skip-row-p nil
                emacsvox-eat--output-partial "")
          (emacsvox-terminal--anchor (point)))))
    (when-let* ((end (emacsvox-terminal--repainted-paste-end emacsvox-eat--output-frontier limit)))
      (emacsvox-terminal--anchor end))
    (emacsvox-eat--clear-submitted-paste)
    (unless (emacsvox-eat--matching-paste-p)
      (emacsvox-terminal--skip-marked-input limit marked-p))
    (emacsvox-terminal--collect-rows limit width t)
    (cond
     (prompt (emacsvox-terminal--resume-redraw prompt))
     ((and (not emacsvox-eat--output-skip-row-p)
           (not (emacsvox-eat--matching-paste-p))
           (< emacsvox-eat--output-frontier limit))
      (emacsvox-terminal--cache-row limit)))))

(defun emacsvox-terminal--observe-redraw (cursor width alternate &optional prompt marked-p)
  "Collect text up to CURSOR on a grid of WIDTH columns that replaces rows.
ALTERNATE hands output to the active application.  Only release the
ordinary output boundary on entry, preserving subsequent pane replies.
PROMPT and MARKED-P identify shell marks when the terminal supplies them."
  (let ((previous (plist-get emacsvox-eat--screen-snapshot :alternate-screen)))
    (cond
     (alternate
      (unless previous (emacsvox-eat--clear-output-frontier)))
     ((emacsvox-eat--automatic-eligible-p)
      (if (or previous (not emacsvox-eat--output-frontier))
          (emacsvox-terminal--resume-redraw (or prompt cursor))
        (emacsvox-terminal--restore-boundary (or prompt cursor))
        (emacsvox-terminal--collect-redraw cursor width prompt (or marked-p #'ignore)))
      (emacsvox-terminal--remember-boundary)))))

(defun emacsvox-eat--discard-rendered-output (reason)
  "Discard a redraw for REASON, including its tail until the burst settles."
  (emacsvox-eat--diagnose-output 'discarded reason)
  (emacsvox-eat--clear-collected-output)
  (emacsvox-eat--forget-progress-tail)
  (emacsvox-eat--forget-paste-end)
  (setq emacsvox-eat--output-observed-p t
        emacsvox-eat--output-continuity-lost-p t
        emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil))

(defun emacsvox-eat--check-rendered-output ()
  "Confirm a provisional redraw before speech, after all its chunks arrive."
  (when (emacsvox-eat--unconfirmed-meter-p)
    ;; The next newline must not turn this redraw into fresh output.
    (when (and emacsvox-eat--output-frontier emacsvox-eat--unfinished-output)
      (set-marker emacsvox-eat--output-frontier (nth 2 emacsvox-eat--unfinished-output)))
    (emacsvox-eat--discard-rendered-output 'continuity-unproven)))

(defun emacsvox-eat--process-rendered-output (original terminal output)
  "Call ORIGINAL on TERMINAL and OUTPUT, collecting before redisplay trims.
Use only rendered text and fresh public terminal bounds.  A copied tail
marker must survive unchanged except for verified paste padding.
Screen replacements cannot establish a new output boundary."
  (if (or (not (eq terminal eat-terminal))
          (not (local-variable-p 'emacsvox-eat--generation))
          emacsvox-eat--secure-input-active-p)
      (funcall original terminal output)
    (save-restriction
      (widen)
      (when (derived-mode-p 'eat-mode)
        (emacsvox-eat--remember-exit-position))
      (let* ((end (+ 0 (eat-term-end terminal)))
             (display-cursor (eat-term-display-cursor terminal))
             ;; A shell can move up to remove paste highlighting in pieces.
             ;; Keep testing the original tail marker while it survives.
             (cursor (if (emacsvox-eat--submitted-paste-at-p end emacsvox-eat--output-frontier)
                         end
                       ;; A carriage return can move back into the old prompt
                       ;; field before EAT marks the newly appended characters.
                       (save-excursion
                         (goto-char display-cursor)
                         (min end (pos-eol)))))
             (anchor (copy-marker cursor))
             (display (eat-term-display-beginning terminal))
             (size (eat-term-size terminal))
             (alternate (eat-term-in-alternative-display-p terminal))
             (collect (emacsvox-eat--render-eligible-p))
             ;; A paste can echo while the terminal is muted or in the
             ;; background. Verify its boundary without collecting output.
             (eligible (and (or collect (emacsvox-eat--paste-input-p))
                            (not alternate)
                            (emacsvox-eat--output-tail
                             cursor end (unless emacsvox-eat--output-skip-row-p emacsvox-eat--output-frontier))))
             (progress (and collect eligible
                            (emacsvox-eat--observe-output-progress display-cursor display cursor end eligible)))
             (generation emacsvox-eat--generation))
        (unless emacsvox-eat--output-frontier
          (setq emacsvox-eat--output-frontier (copy-marker cursor))
          ;; Track an old prefix without copying it. Writing at the first
          ;; cell advances this marker, distinguishing a redraw from an append.
          (when (and collect (not alternate))
            (save-excursion
              ;; Menu choices can finish several bursts after the question.
              ;; Keep the boundary even after the interrupted row ends.
              (goto-char end)
              (skip-chars-backward " \t\n" cursor)
              (setq emacsvox-eat--foreground-start (copy-marker (point)))
              (goto-char cursor)
              (let ((start (max (pos-bol) (marker-position display))))
                (when (< start cursor)
                  (setq emacsvox-eat--interrupted-row (copy-marker start t)))))))
        (unwind-protect
            (prog1 (funcall original terminal output)
              (condition-case nil
                  (when (= generation emacsvox-eat--generation)
                    (setq emacsvox-eat--output-observed-p t)
                    (when (and emacsvox-eat--interrupted-row
                               (or (eat-term-in-alternative-display-p terminal)
                                   (save-excursion
                                     (goto-char (eat-term-display-cursor terminal))
                                     (/= (max (pos-bol) (eat-term-display-beginning terminal))
                                         emacsvox-eat--interrupted-row))))
                      (set-marker emacsvox-eat--interrupted-row nil)
                      (setq emacsvox-eat--interrupted-row nil))
                    (when (and emacsvox-eat--paste-ended-at
                               (/= emacsvox-eat--paste-ended-at
                                   (emacsvox-eat--rendered-cursor-end
                                    (eat-term-display-cursor terminal))))
                      (emacsvox-eat--forget-paste-end))
                    (if (and eligible
                             (not emacsvox-eat--prompt-overflow-p)
                             (eq display (eat-term-display-beginning terminal))
                             (equal size (eat-term-size terminal))
                             (not (eat-term-in-alternative-display-p terminal))
                             (<= (eat-term-beginning terminal)
                                 emacsvox-eat--output-frontier
                                 (eat-term-end terminal))
                             (or (emacsvox-eat--resume-after-menu terminal)
                                 (and (not emacsvox-eat--output-continuity-lost-p)
                                      (emacsvox-eat--resume-output terminal cursor anchor eligible progress))))
                        (emacsvox-eat--collect-completed-rows terminal (car size) eligible collect)
                      (emacsvox-eat--discard-rendered-output
                       (if eligible 'continuity-unproven 'collection-ineligible))
                      ;; A full-window paste can relocate its own prompt.
                      ;; Keep only the fingerprint for the next Return.
                      (emacsvox-eat--reset-paste
                       (and eligible (not (eat-term-in-alternative-display-p terminal))))
                      ;; A redraw can still be input echo. End the row
                      ;; at a hard break or a new screen even when
                      ;; automatic speech is off.
                      (when (and emacsvox-eat--output-skip-row-p
                                 (or (xor alternate (eat-term-in-alternative-display-p terminal))
                                     (save-excursion
                                       (goto-char anchor)
                                       (emacsvox-eat--forward-output-line
                                        (eat-term-display-cursor terminal) (car size)))))
                        (setq emacsvox-eat--output-skip-row-p nil))
                      (set-marker emacsvox-eat--output-frontier
                                  (eat-term-display-cursor terminal)))
                    (if collect
                        (emacsvox-eat--capture-unfinished-output)
                      (set-marker emacsvox-eat--output-frontier
                                  (eat-term-display-cursor terminal))))
                (error
                 ;; Observation must never interrupt terminal rendering.
                 (emacsvox-eat--clear-output-frontier)
                 (setq emacsvox-eat--output-observed-p t)
                 (emacsvox-aural-diagnostic-log-event
                  'eat-output-observation :decision 'discarded
                  :reason 'observation-error :generation generation
                  :terminal-id emacsvox-eat--terminal-id))))
          (set-marker anchor nil)
          (emacsvox-eat--finish-prompt-chunk emacsvox-eat--output-frontier))))))

(provide 'emacsvox-eat-render)
;;; emacsvox-eat-render.el ends here
