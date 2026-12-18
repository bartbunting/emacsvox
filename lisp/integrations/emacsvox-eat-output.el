;;; emacsvox-eat-output.el --- EAT rendered output collection  -*- lexical-binding: t; -*-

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
;; EAT rendered output collection.
;; Load `emacsvox-eat' rather than requiring this module directly.

;;; Code:

(require 'emacsvox-eat-layout)
(eval-when-compile (require 'cl-lib))
(defvar eat-terminal)

;; Core owns terminal generations, foreground eligibility and observation timing.
(defvar emacsvox-eat-autospeak)
(defvar emacsvox-eat-running-output)
(defvar emacsvox-eat--generation)
(defvar emacsvox-eat--update-serial)
(defvar emacsvox-eat--screen-snapshot)
(defvar emacsvox-eat--navigation-timeout)
(defvar emacsvox-eat--terminal-id)
(defvar emacsvox-eat--secure-input-active-p)
(declare-function emacsvox-eat--foreground-p "emacsvox-eat-core" ())
(declare-function emacsvox-eat--unconfirmed-entry "emacsvox-eat-core" (action))
(declare-function emacsvox-eat--remember-exit-position "emacsvox-eat-core" ())
(declare-function eat-term-beginning "eat" (terminal))
(declare-function eat-term-display-beginning "eat" (terminal))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-in-alternative-display-p "eat" (terminal))
(declare-function eat-term-size "eat" (terminal))
(declare-function eat-term-parameter "eat" (terminal parameter))

(defconst emacsvox-eat--maximum-output-lines 8
  "Maximum terminal output rows spoken in one automatic presentation.")

(defconst emacsvox-eat--maximum-output-characters 1000
  "Maximum terminal content characters before a bounded truncation notice.")

(defun emacsvox-eat--burst-limit (limit)
  "Return the collection LIMIT for one burst of ordinary output.
In ordered mode, allow up to 32 times the normal volume.  A fast
producer must never create an unbounded queue in the process filter."
  (if (eq emacsvox-eat-running-output 'all) (* 32 limit) limit))

(defvar-local emacsvox-eat--output-frontier nil
  "Owned marker at the first unfinished rendered output row.")

(defvar-local emacsvox-eat--progress-tail nil
  "Marker pair around cells remaining from a rendered progress bar.")

(defvar-local emacsvox-eat--interrupted-row nil
  "Marker at the first cell of a row partly drawn before speech resumed.")

(defvar-local emacsvox-eat--foreground-start nil
  "Marker separating earlier terminal content from new foreground output.")

(defvar-local emacsvox-eat--output-skip-row-p nil
  "Non-nil when the unfinished rendered row belongs to terminal input.
The value `protected' also excludes delayed echo from screen observation.")

(defvar-local emacsvox-eat--paste-echo nil
  "Fingerprints for a possible multiline paste at the live cursor.
After a screen replacement only the size and digest remain for Return.")

(defvar-local emacsvox-eat--paste-ended-at nil
  "Marker at the end of a recognised multiline paste.")

(defvar-local emacsvox-eat--submitted-paste nil
  "Screen bounds and fingerprint while the shell repaints a submitted paste.")

(defvar-local emacsvox-eat--output-partial ""
  "Bounded redacted soft-wrapped prefix of the unfinished logical line.")

(defvar-local emacsvox-eat--output-partial-truncated-p nil
  "Non-nil when the unfinished logical line exceeded the collection budget.")

(defvar-local emacsvox-eat--collected-output nil
  "Bounded redacted rows awaiting presentation, newest first.
Each row holds text or (TEXT . CUT) while a possible meter is unconfirmed.")

(defvar-local emacsvox-eat--collected-meter-width nil
  "Width of a visible progress bar in the pending burst.")

(defvar-local emacsvox-eat--needs-meter-p nil
  "Whether following this redraw depends on confirming a progress bar.")

(defvar-local emacsvox-eat--collected-output-lines 0
  "Number of completed output rows observed in the pending burst.")

(defvar-local emacsvox-eat--collected-output-characters 0
  "Number of output characters retained in the pending burst.")

(defvar-local emacsvox-eat--collected-output-truncated-p nil
  "Non-nil when the pending burst exceeded its character budget.")

(defvar-local emacsvox-eat--latest-output-row nil
  "Last complete line in the pending burst when sampling running output.")

(defvar-local emacsvox-eat--last-running-update nil
  "Time of the last sampled line for this command.")

(defvar-local emacsvox-eat--unfinished-output nil
  "Cached unfinished output: bounded redacted text, truncation flag, end marker.")

(defvar-local emacsvox-eat--output-observed-p nil
  "Non-nil when the pending burst has a rendered-output observation.")

(defvar-local emacsvox-eat--output-continuity-lost-p nil
  "Non-nil when the pending burst can no longer be collected as appended output.")

(defvar-local emacsvox-eat--alternate-screen-output 'automatic
  "Policy for alternate output, automatic, t to opt in, or nil to opt out.")

(defvar-local emacsvox-eat--interpretation-paused nil
  "Whether automatic screen and raw input feedback are paused for this process.")

(defvar-local emacsvox-eat--interaction-interrupted nil
  "Withhold delayed application feedback until the next terminal input.")

(defvar-local emacsvox-eat--last-decision nil
  "Fixed reason for the latest EAT speech decision, without terminal text.")

(defvar-local emacsvox-eat--alternate-multiline-input-p nil
  "Whether the next reply may contain a multiline input echo.")

(defvar-local emacsvox-eat--alternate-submission nil
  "Redacted screen for one foreground shell reply or pager action.")

(defun emacsvox-eat--cancel-submission ()
  "Release the pending terminal reply and its deadline, if any."
  (when-let* ((timer (plist-get emacsvox-eat--alternate-submission :timer)))
    (cancel-timer timer))
  (setq emacsvox-eat--alternate-submission nil))

(defvar-local emacsvox-eat--submitted-menu nil
  "Question marker, expected rendered answer and deadline for a submitted menu.")

(defun emacsvox-eat--forget-submitted-menu ()
  "Release the marker for the last submitted terminal menu."
  (when emacsvox-eat--submitted-menu
    (set-marker (car emacsvox-eat--submitted-menu) nil)
    (setq emacsvox-eat--submitted-menu nil)))

(defun emacsvox-eat--row-prefix-table (rows)
  "Return the KMP prefix table for the row sequence ROWS."
  (let* ((sequence (vconcat rows))
         (table (make-vector (length sequence) 0))
         (index 1)
         matched)
    (while (< index (length sequence))
      (setq matched (aref table (1- index)))
      (while (and (> matched 0)
                  (not (equal (aref sequence index)
                              (aref sequence matched))))
        (setq matched (aref table (1- matched))))
      (when (equal (aref sequence index) (aref sequence matched))
        (setq matched (1+ matched)))
      (aset table index matched)
      (setq index (1+ index)))
    table))

(defun emacsvox-eat--suffix-prefix-row-overlap (old-rows new-rows)
  "Return how many leading NEW-ROWS are an unchanged suffix of OLD-ROWS."
  (let* ((old (vconcat old-rows))
         (new (vconcat new-rows))
         (new-length (length new))
         (table (emacsvox-eat--row-prefix-table new-rows))
         (matched 0)
         (index 0))
    (while (and (> new-length 0) (< index (length old)))
      (while (and (> matched 0)
                  (or (= matched new-length)
                      (not (equal (aref old index) (aref new matched)))))
        (setq matched (aref table (1- matched))))
      (when (and (< matched new-length)
                 (equal (aref old index) (aref new matched)))
        (setq matched (1+ matched)))
      (setq index (1+ index)))
    matched))

(defun emacsvox-eat--clear-collected-output ()
  "Discard the pending bounded output collection."
  (emacsvox-eat--clear-unfinished-output)
  (setq emacsvox-eat--submitted-paste nil
        emacsvox-eat--collected-output nil
        emacsvox-eat--collected-meter-width nil
        emacsvox-eat--needs-meter-p nil
        emacsvox-eat--latest-output-row nil
        emacsvox-eat--collected-output-lines 0
        emacsvox-eat--collected-output-characters 0
        emacsvox-eat--collected-output-truncated-p nil
        emacsvox-eat--output-continuity-lost-p nil
        emacsvox-eat--output-observed-p nil))

(defun emacsvox-eat--forget-progress-tail ()
  "Release any markers tracking the remaining cells of a meter."
  (when emacsvox-eat--progress-tail
    (set-marker (car emacsvox-eat--progress-tail) nil)
    (set-marker (cdr emacsvox-eat--progress-tail) nil)
    (setq emacsvox-eat--progress-tail nil)))

(defun emacsvox-eat--clear-output-frontier (&optional keep-paste)
  "Discard rendered-output continuity and its pending collection.
With KEEP-PASTE, keep only the evidence needed to exclude an input echo."
  (emacsvox-eat--forget-submitted-menu)
  (emacsvox-eat--forget-progress-tail)
  (setq emacsvox-eat--last-running-update nil)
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
  (unless keep-paste
    (setq emacsvox-eat--paste-echo nil emacsvox-eat--paste-ended-at nil))
  (setq emacsvox-eat--output-frontier nil
        emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil))

(defun emacsvox-eat--paste-cursor-position (cursor)
  "Return the buffer position after the text preceding EAT's CURSOR.
At a pending wrap the integer cursor still points at the last cell."
  (if (integerp cursor) (1+ cursor) (marker-position cursor)))

(defun emacsvox-eat--check-redrawn-paste (terminal)
  "Check a relocated paste at the end of TERMINAL just before Return.
A screen clear can move the prompt. Only a full match can establish a
fresh boundary, and the replacement screen itself stays silent."
  (when-let* ((paste emacsvox-eat--paste-echo)
              ((null (plist-get paste :start)))
              (size (plist-get paste :size))
              (end (emacsvox-eat--paste-cursor-position
                    (eat-term-display-cursor terminal)))
              ((= end (eat-term-end terminal)))
              ;; Allow a padding cell and a wrap per pasted character.
              (start (max (eat-term-beginning terminal) (- end (* 3 size))))
              ((>= (- end start) size))
              (text (car (emacsvox-eat--visible-output start end (- end start))))
              ((>= (length text) size))
              ((equal (plist-get paste :digest)
                      (secure-hash 'sha256 (substring text (- size))))))
    (setq emacsvox-eat--paste-ended-at (copy-marker end)
          emacsvox-eat--output-skip-row-p (not (string-suffix-p "\n" text)))))

(defun emacsvox-eat--paste-screen-digest (start end)
  "Fingerprint the visible screen from START to END before the reply.
Moving up can extend a short row with spaces. Ignore only padding
before a row separator."
  (save-restriction
    (widen)
    (let ((text (car (emacsvox-eat--display-content start end nil))))
      (secure-hash 'sha256 (replace-regexp-in-string " +\n" "\n" text t t)))))

(defun emacsvox-eat--padded-paste-p (cursor anchor)
  "Check whether padding moved the original paste end from CURSOR to ANCHOR."
  (when-let* ((paste emacsvox-eat--submitted-paste)
              ((= cursor (plist-get paste :end)))
              ((> anchor cursor))
              ((= anchor emacsvox-eat--output-frontier))
              (start (plist-get paste :start))
              ((equal (plist-get paste :digest)
                      (emacsvox-eat--paste-screen-digest start anchor))))
    ;; Subsequent chunks can move up through more short rows.
    (setf (plist-get paste :end) (marker-position anchor))
    t))

(defun emacsvox-eat--output-input-boundary (&optional submit insert)
  "Exclude the current input row from output collection.
A SUBMIT can arrive before the terminal echoes a preceding paste.
INSERT means more input may extend the last pasted row."
  ;; A status refresh can leave the last decision relevant. A new
  ;; input cannot inherit a result from an earlier key.
  (setq emacsvox-eat--last-decision nil
        emacsvox-eat--last-running-update nil
        emacsvox-eat--pending-window-origin nil
        emacsvox-eat--interaction-interrupted emacsvox-eat--interpretation-paused)
  ;; A fresh key can replace the document before its resize completes.
  (when (plist-get emacsvox-eat--screen-snapshot :pager-resize)
    (setf (plist-get emacsvox-eat--screen-snapshot :pager-resize) nil))
  (emacsvox-eat--forget-submitted-menu)
  (emacsvox-eat--cancel-submission)
  (emacsvox-eat--forget-progress-tail)
  (emacsvox-eat--clear-unfinished-output)
  ;; Another key can arrive before the program finishes echoing protected
  ;; input. Only a line boundary or identified prompt can release that row.
  (setq emacsvox-eat--submitted-paste nil)
  (unless (eq emacsvox-eat--output-skip-row-p 'protected)
    (when (and submit eat-terminal emacsvox-eat--paste-echo)
      (save-restriction
        (widen)
        (emacsvox-eat--check-redrawn-paste eat-terminal)))
    (if (and submit emacsvox-eat--paste-ended-at eat-terminal
             (= emacsvox-eat--paste-ended-at (eat-term-end eat-terminal)
                (emacsvox-eat--paste-cursor-position
                 (eat-term-display-cursor eat-terminal))))
        ;; Keep the verified boundary across a repaint. If the paste ended
        ;; with a newline, the empty last row can already receive the reply.
        (let ((start (marker-position (eat-term-display-beginning eat-terminal)))
              (end (marker-position emacsvox-eat--paste-ended-at)))
          (setq emacsvox-eat--submitted-paste
                (list :start start :end end
                      :digest (emacsvox-eat--paste-screen-digest start end)))
          (unless emacsvox-eat--output-frontier
            (setq emacsvox-eat--output-frontier (make-marker)))
          (set-marker emacsvox-eat--output-frontier end))
      (setq emacsvox-eat--output-skip-row-p t)))
  (cond
   ((not (plist-get emacsvox-eat--paste-echo :start)) (setq emacsvox-eat--paste-echo nil))
   (insert (setf (plist-get emacsvox-eat--paste-echo :edited) t)))
  (setq emacsvox-eat--paste-ended-at nil
        emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil))

(defvar-local emacsvox-eat--prompt-ranges nil
  "Bounded rendered prompt ranges, newest first, as owned marker pairs.
An unfinished prompt has a nil end marker.")

(defvar-local emacsvox-eat--prompt-overflow-p nil
  "Non-nil when too many prompts make the current output burst ambiguous.")

(defvar-local emacsvox-eat--prompt-eligible-p nil
  "Non-nil when the current shell prompt began in eligible foreground state.")

(defvar-local emacsvox-eat--pending-prompt nil
  "Bounded, redacted ready prompt awaiting foreground presentation.")

(defvar-local emacsvox-eat--last-prompt nil
  "Most recently identified prompt, bounded and concealed-redacted.")

(defvar-local emacsvox-eat--prompt-result-pending-p nil
  "Non-nil between a parsed shell result and the end of the next prompt.")

(defvar-local emacsvox-eat--prompt-identity nil
  "Owned start marker and redacted text for deduplicating prompt redraws.")

(defun emacsvox-eat--forget-prompt-range (range)
  "Release owned markers in prompt RANGE."
  (set-marker (car range) nil)
  (when (cdr range) (set-marker (cdr range) nil)))

(defun emacsvox-eat--clear-prompt-state ()
  "Discard retained prompt content and owned marker ranges."
  (mapc #'emacsvox-eat--forget-prompt-range emacsvox-eat--prompt-ranges)
  (when emacsvox-eat--prompt-identity
    (set-marker (car emacsvox-eat--prompt-identity) nil))
  (setq emacsvox-eat--prompt-result-serial 0
        emacsvox-eat--prompt-result-pending-p nil
        emacsvox-eat--prompt-identity nil
        emacsvox-eat--prompt-ranges nil
        emacsvox-eat--prompt-overflow-p nil
        emacsvox-eat--prompt-eligible-p nil
        emacsvox-eat--pending-prompt nil
        emacsvox-eat--last-prompt nil))

(defun emacsvox-eat--prune-prompt-ranges ()
  "Release completed prompt ranges already passed by the output frontier."
  (setq emacsvox-eat--prompt-ranges
        (cl-delete-if
         (lambda (range)
           (when (and (cdr range)
                      (or (not (marker-buffer (car range)))
                          (and emacsvox-eat--output-frontier
                               (<= (cdr range) emacsvox-eat--output-frontier))))
             (emacsvox-eat--forget-prompt-range range)
             t))
         emacsvox-eat--prompt-ranges)))

(defun emacsvox-eat--visible-output (begin end room)
  "Return (TEXT . TRUNCATED) for at most ROOM visible characters in BEGIN..END.
Check soft breaks at buffer positions before removing wide glyph padding.
A piece of ordinary output stays within one row.  Prompts can span rows."
  (save-excursion
    (goto-char begin)
    (let ((length 0) pieces)
      (while (and (< (point) end) (< length room))
        (let* ((start (point))
               ;; Allow a padding cell per double-width character without
               ;; copying an unbounded prompt or an oversized terminal row.
               (limit (min end (+ start (* 2 (- room length)))))
               (newline (search-forward "\n" limit 'move))
               (stop (if (and newline (get-text-property (1- newline) 'eat--t-wrap-line))
                         (1- newline) (point)))
               (piece (car (emacsvox-eat--display-content start stop nil))))
          (push piece pieces)
          (cl-incf length (length piece))))
      (let ((text (apply #'concat (nreverse pieces))))
        (cons (if (> length room) (substring text 0 room) text)
              (or (> length room) (< (point) end)))))))

(defun emacsvox-eat--observe-prompt-command (command)
  "Observe a parsed EAT shell-integration COMMAND at the rendered cursor.
B and C are EAT's prompt-start and prompt-end UI commands.  No terminal
escape parsing or shell-prompt guessing is performed here."
  (unless (or emacsvox-eat--secure-input-active-p
              (eat-term-in-alternative-display-p eat-terminal))
    (pcase command
      ("e;G" (setq emacsvox-eat--prompt-result-pending-p nil))
      ((rx string-start "e;H;" (+ digit) string-end)
       ;; A fast command can start and finish between screen updates.
       ;; Only count its result once EAT updates the prompt annotations.
       (setq emacsvox-eat--prompt-result-pending-p t))
      ("e;J"
       ;; A new shell cycle differs from Readline repainting the same prompt.
       (when emacsvox-eat--prompt-identity
         (set-marker (car emacsvox-eat--prompt-identity) nil))
       (setq emacsvox-eat--prompt-identity nil))
      ("e;B"
       ;; A marked prompt owns its feedback, even when its end marker
       ;; arrives after the visible text has already settled.
       (emacsvox-eat--cancel-submission)
       (emacsvox-eat--prune-prompt-ranges)
       (when (>= (length emacsvox-eat--prompt-ranges)
                 emacsvox-eat--maximum-output-lines)
         (mapc #'emacsvox-eat--forget-prompt-range emacsvox-eat--prompt-ranges)
         (setq emacsvox-eat--prompt-ranges nil
               emacsvox-eat--prompt-overflow-p t))
       (push (cons (point-marker) nil) emacsvox-eat--prompt-ranges)
       (setq emacsvox-eat--last-prompt nil
             emacsvox-eat--prompt-eligible-p
             (and emacsvox-eat-autospeak (not emacsvox-eat--interpretation-paused)
                  (emacsvox-eat--foreground-p))))
      ("e;C"
       (when-let* ((range (car emacsvox-eat--prompt-ranges))
                   ((null (cdr range)))
                   ((<= (car range) (point))))
         (when emacsvox-eat--prompt-result-pending-p
           (setq emacsvox-eat--prompt-result-pending-p nil)
           (cl-incf emacsvox-eat--prompt-result-serial))
         (setcdr range (point-marker))
         (when (eq emacsvox-eat--output-skip-row-p 'protected)
           ;; An identified prompt can follow input without a newline.
           ;; Keep the input row excluded from ordinary output.
           (setq emacsvox-eat--output-skip-row-p t))
         (let* ((begin (car range))
                (visible (emacsvox-eat--visible-output
                          begin (point) emacsvox-eat--maximum-output-characters)))
           (setq emacsvox-eat--last-prompt
                 (emacsvox-eat--bounded-output
                  (split-string (concat (car visible) (when (cdr visible) " … prompt truncated"))
                                "\n")))
           (let ((repeated
                  (and emacsvox-eat--prompt-identity
                       (= begin (car emacsvox-eat--prompt-identity))
                       (equal emacsvox-eat--last-prompt
                              (cdr emacsvox-eat--prompt-identity)))))
             (when emacsvox-eat--prompt-identity
               (set-marker (car emacsvox-eat--prompt-identity) nil))
             (setq emacsvox-eat--prompt-identity
                   (cons (copy-marker begin) emacsvox-eat--last-prompt))
             (when (and (not repeated) emacsvox-eat--prompt-eligible-p
                        emacsvox-eat-autospeak (not emacsvox-eat--interpretation-paused)
                        (emacsvox-eat--foreground-p))
               (setq emacsvox-eat--pending-prompt
                     (or emacsvox-eat--last-prompt ""))))))))))

(defun emacsvox-eat--prompt-ui-command (terminal command)
  "Preserve TERMINAL's UI callback and observe its parsed prompt COMMAND."
  (let ((original (eat-term-parameter terminal 'emacsvox-eat-original-ui-command)))
    (prog1 (funcall original terminal command)
      (when (and (eq terminal eat-terminal)
                 (local-variable-p 'emacsvox-eat--generation))
        (condition-case nil
            (emacsvox-eat--observe-prompt-command command)
          (error
           (emacsvox-eat--clear-prompt-state)
           (emacsvox-aural-diagnostic-log-event
            'eat-prompt-observation :decision 'discarded :reason 'observation-error
            :generation emacsvox-eat--generation)))))))

(defun emacsvox-eat--output-pieces (begin end)
  "Return BEGIN through END with known prompt ranges removed.
The result contains buffer-bound pairs only, with at most one more piece than
the bounded prompt-range list.  Text is redacted separately before retention."
  (let ((cursor begin) pieces)
    (dolist (range (reverse emacsvox-eat--prompt-ranges))
      (let ((start (max begin (min end (car range))))
            (finish (max begin (min end (or (cdr range) end)))))
        (when (> start cursor) (push (cons cursor start) pieces))
        (setq cursor (max cursor finish))))
    (when (< cursor end) (push (cons cursor end) pieces))
    (nreverse pieces)))

(defun emacsvox-eat--clear-unfinished-output ()
  "Discard the bounded unfinished row and its owned end marker."
  (when emacsvox-eat--unfinished-output
    (set-marker (nth 2 emacsvox-eat--unfinished-output) nil))
  (setq emacsvox-eat--unfinished-output nil))

(defun emacsvox-eat--question-ending-p (text)
  "Whether TEXT ends with a question or field followed by an answer space."
  (let ((case-fold-search t))
    (string-match-p (rx (or (any "?:") "[y/n]" "(y/n)" "[yes/no]" "(yes/no)")
                        (+ blank) string-end)
                    text)))

(defconst emacsvox-eat--progress-fill
  (rx (>= 3 (any "#=.█▓▒░▏▎▍▌▋▊▉-")) (* (any "#=.> █▓▒░▏▎▍▌▋▊▉-")) (or "]" "|"))
  "Graphical fill and closing edge of a terminal progress bar.")

(defun emacsvox-eat--progress-bar-p (line)
  "Whether LINE contains a percentage and a graphical progress bar.
Keep plain percentages, completion messages and questions audible."
  (and line
       (string-match-p (rx digit "%") line)
       (string-match-p (concat (rx (or "[" "|") (* blank)) emacsvox-eat--progress-fill) line)
       (not (emacsvox-eat--question-ending-p line))))

(defun emacsvox-eat--capture-unfinished-output ()
  "Cache bounded, redacted unfinished output before redisplay can trim it."
  (emacsvox-eat--clear-unfinished-output)
  (when (and emacsvox-eat--output-frontier
             (not emacsvox-eat--prompt-overflow-p)
             (not (plist-get emacsvox-eat--paste-echo :start))
             (not emacsvox-eat--output-skip-row-p)
             (not (eat-term-in-alternative-display-p eat-terminal)))
    (let* ((cursor (eat-term-display-cursor eat-terminal))
           ;; At a pending wrap EAT reports an integer on the last cell.
           ;; Include that cell before advancing the spoken boundary.
           (end (if (integerp cursor) (min (1+ cursor) (eat-term-end eat-terminal))
                  cursor)))
      (when (and (<= (eat-term-beginning eat-terminal)
                     emacsvox-eat--output-frontier end)
                 (or (< emacsvox-eat--output-frontier end)
                     (not (string-empty-p emacsvox-eat--output-partial))))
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
                        (copy-marker end)))))))))

(defun emacsvox-eat--meter-fill-start (begin end text)
  "Find a possible meter remnant in redacted TEXT from BEGIN to END.
Require a distinct style run containing only fill and a closing
edge.  Ignore wrapped, shortened and joined lines."
  (when-let* (((= (length text) (- end begin)))
              ((string-match-p (rx (or "]" "|") (* blank) string-end) text))
              (cut (previous-single-property-change end 'face nil begin))
              ((> cut begin))
              (index (- cut begin))
              ((not (memq (aref text (1- index)) '(?\[ ?|))))
              ((string-match-p (concat "\\`" emacsvox-eat--progress-fill "[[:blank:]]*\\'")
                               (substring text index))))
    index))

(defun emacsvox-eat--meter-edge-p (text)
  "Whether TEXT reaches the observed meter's right edge, excluding padding."
  (eql (length (string-trim-right text)) emacsvox-eat--collected-meter-width))

(defun emacsvox-eat--moving-fill-width (text cut)
  "Check for a moving fill boundary after CUT in TEXT and an earlier row.
An entire meter can appear and disappear in one update.  Require two
distinct style runs with a change inside their overlapping fill, then
at least three unchanged cells and the same closing edge."
  (when-let* ((previous (seq-find #'consp emacsvox-eat--collected-output))
              (old (string-trim-right (car previous)))
              (new (string-trim-right text))
              (width (length new))
              ((= width (length old)))
              (start (max cut (cdr previous)))
              (change (cl-mismatch old new :start1 start :start2 start :from-end t))
              ((and (<= (+ change 5) width)
                    (= (aref old change) (aref old (1+ change))))))
    width))

(defun emacsvox-eat--finish-output-row (row)
  "Read ROW through its last new cell if a meter confirmed the right edge."
  (if (consp row)
      (if (emacsvox-eat--meter-edge-p (car row)) (substring (car row) 0 (cdr row)) (car row))
    row))

(defun emacsvox-eat--retain-output-row (text truncated &optional cut)
  "Count redacted TEXT, respecting TRUNCATED and a potential meter CUT.
The meter may finish rendering in a later chunk of the same burst."
  (when (and cut (not truncated))
    (unless emacsvox-eat--collected-meter-width
      (setq emacsvox-eat--collected-meter-width (emacsvox-eat--moving-fill-width text cut)))
    (when (emacsvox-eat--meter-edge-p text)
      (setq text (substring text 0 cut) cut nil)))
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
        (set-marker emacsvox-eat--output-frontier
                    (nth 2 emacsvox-eat--unfinished-output))))
    (setq emacsvox-eat--output-partial ""
          emacsvox-eat--output-partial-truncated-p nil)
    (emacsvox-eat--clear-unfinished-output))
  (emacsvox-eat--prune-prompt-ranges))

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

(defun emacsvox-eat--with-output-notices (text truncated omitted)
  "Add notices to TEXT for TRUNCATED content and OMITTED lines."
  (when truncated (setq text (concat text " … output truncated")))
  (if (> omitted 0)
      (concat text (format "\n%d additional %s not spoken"
                           omitted (if (= omitted 1) "line" "lines")))
    text))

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

(defun emacsvox-eat--diagnose-output (decision reason)
  "Record content-free output DECISION and REASON when diagnostics are enabled.
These adapter decisions establish neither successful transport nor playback."
  ;; Collection can be ineligible on every alternate-screen refresh.
  ;; Preserve the last meaningful result across those routine checks.
  (unless (memq reason '(collection-ineligible no-ordinary-output))
    (setq emacsvox-eat--last-decision reason))
  (emacsvox-aural-diagnostic-log-event
   'eat-output-decision :decision decision :reason reason
   :terminal-id emacsvox-eat--terminal-id
   :generation emacsvox-eat--generation :update-serial emacsvox-eat--update-serial))

(defun emacsvox-eat--output-wrap-p (newline width)
  "Return non-nil when the rendered row at NEWLINE wrapped at WIDTH.
EAT can retain an old wrap property when a menu erases and rewrites a
shorter row. Its rendered buffer uses one position per terminal cell."
  (and (get-text-property newline 'eat--t-wrap-line)
       (save-excursion
         (goto-char newline)
         ;; EAT marks existing text as a field between updates.  The
         ;; newly appended part alone can be shorter than the row.
         (let ((room (- width (- newline (pos-bol)))))
           (or (<= room 0)
               ;; EAT wraps early if the next glyph cannot fit. The
               ;; invisible leading cells carry its full display width.
               (and (< (1+ newline) (point-max))
                    (get-text-property (1+ newline) 'invisible)
                    (> (or (get-text-property (1+ newline) 'eat--t-char-width) 1)
                       room)))))))

(defun emacsvox-eat--forward-output-line (limit width)
  "Move past one hard line break by LIMIT, ignoring soft wraps at WIDTH.
Return non-nil if a complete line was found."
  (cl-loop while (and (< (point) limit) (search-forward "\n" limit t))
           unless (emacsvox-eat--output-wrap-p (1- (point)) width)
           return t))

(defun emacsvox-eat--paste-display-text (text start)
  "Predict the visible echo of multiline TEXT pasted at START.
Readline expands tabs to eight-column stops, counting the prompt
on the first row.  Only a complete match can confirm the echo."
  (let ((input (string-replace "\r" "\n" text)))
    (if (not (string-search "\t" input))
        input
      (save-match-data
        (let ((column (save-excursion (goto-char start) (- start (pos-bol))))
              (from 0) next pieces)
          (while (setq next (string-match "[\t\n]" input from))
            (push (substring-no-properties input from next) pieces)
            (if (eq (aref input next) ?\n)
                (push "\n" pieces)
              (cl-incf column (string-width input from next))
              (push (make-string (- 8 (% column 8)) ?\s) pieces))
            ;; Both a tab stop and a new line start at a multiple of eight.
            (setq column 0 from (1+ next)))
          (push (substring-no-properties input from) pieces)
          (apply #'concat (nreverse pieces)))))))

(defun emacsvox-eat--paste-digest (text end)
  "Fingerprint the first END characters of visible TEXT.
Take the substring before hashing so multibyte characters count once."
  (secure-hash 'sha256 (if (= end (length text)) text (substring text 0 end))))

(defun emacsvox-eat--paste-prefixes (input first)
  "Fingerprint prefixes of INPUT at and after the FIRST hard break.
Check the first continuation character promptly.  Space later checks
geometrically to bound the total work even for a long first line."
  (let ((end first) (step 1) checks)
    (while (< end (length input))
      (push (cons end (emacsvox-eat--paste-digest input end)) checks)
      (setq end (+ first step)
            step (max (* 2 step) (/ first 4))))
    (nreverse checks)))

(defun emacsvox-eat--remember-paste-echo (terminal text)
  "Remember how to recognize a multiline echo of TEXT in TERMINAL."
  (when (and (stringp text) (string-match-p "[\r\n]" text)
             (not emacsvox-eat--secure-input-active-p)
             (not (eq emacsvox-eat--output-skip-row-p 'protected)))
    (cond
     ((eat-term-in-alternative-display-p terminal)
      (setq emacsvox-eat--alternate-multiline-input-p t))
     ((plist-get emacsvox-eat--paste-echo :start)
      ;; The cursor still belongs to an earlier paste.  Keep its evidence
      ;; and count subsequent input rows without retaining clipboard text.
      (let ((input (emacsvox-eat--paste-display-text text (plist-get emacsvox-eat--paste-echo :start))))
        (cl-incf (plist-get emacsvox-eat--paste-echo :following) (cl-count ?\n input))
        (setf (plist-get emacsvox-eat--paste-echo :edited) nil
              (plist-get emacsvox-eat--paste-echo :tail)
              (- (length input) (1+ (cl-position ?\n input :from-end t))))))
     (t
      (let* ((cursor (eat-term-display-cursor terminal))
             (start (emacsvox-eat--paste-cursor-position cursor))
             (input (emacsvox-eat--paste-display-text text start))
             (first (1+ (string-search "\n" input))))
        (setq emacsvox-eat--paste-echo
              (list :start (copy-marker start)
                    :through (copy-marker start) :seen 0
                    :size (length input) :digest (secure-hash 'sha256 input)
                    :following 0 :first first
                    :checks (emacsvox-eat--paste-prefixes input first))))))))

(defun emacsvox-eat--paste-progress (paste end chunk)
  "Check PASTE through END, including the latest rendered CHUNK.
Return nil for a possible prefix, `different' for an unrelated reply,
or `end' at the paste boundary.  If scrollback lost the start, count
visible characters to avoid reading the unverified tail."
  (let* ((seen (+ (plist-get paste :seen) (length chunk)))
         (size (plist-get paste :size))
         (checks (plist-get paste :checks))
         latest)
    (setf (plist-get paste :seen) seen)
    (while (and checks (<= (caar checks) seen))
      (setq latest (pop checks)))
    (setf (plist-get paste :checks) checks)
    (cond
     ((and (< seen (plist-get paste :first)) (string-search "\n" chunk))
      'different)
     ((or latest (>= seen size))
      (let ((text (if (= seen (length chunk)) chunk
                    (car (emacsvox-eat--visible-output (plist-get paste :start) end seen)))))
        (cond
         ((< (length text) seen) (and (>= seen size) 'end))
         ((>= seen size)
          (if (and (or (= seen size) (eq (aref text (1- size)) ?\n)
                       (eq (aref text size) ?\n) (plist-get paste :edited)
                       (> (plist-get paste :following) 0))
                   (equal (plist-get paste :digest) (emacsvox-eat--paste-digest text size)))
              'end
            'different))
         ((not (equal (cdr latest) (emacsvox-eat--paste-digest text (car latest)))) 'different)))))))

(defun emacsvox-eat--finish-paste-echo (paste occupied cursor)
  "Resume ordinary output from point after PASTE.
OCCUPIED means the last row still belongs to input.  CURSOR is the
paste end when the terminal has not yet printed a reply."
  (setq emacsvox-eat--paste-echo nil
        emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil
        emacsvox-eat--output-skip-row-p (or occupied (plist-get paste :edited))
        emacsvox-eat--paste-ended-at (and cursor (copy-marker cursor)))
  (set-marker emacsvox-eat--output-frontier (point)))

(defun emacsvox-eat--skip-following-pastes (paste limit width)
  "Skip further input after PASTE up to LIMIT at WIDTH.
The last hard break starts the final input row.  Its size is
independent of the cursor position where the next paste began."
  (goto-char (plist-get paste :through))
  (while (and (> (plist-get paste :following) 0)
              (emacsvox-eat--forward-output-line limit width))
    (cl-decf (plist-get paste :following)))
  (set-marker (plist-get paste :through) (point))
  (set-marker emacsvox-eat--output-frontier (point))
  (when (zerop (plist-get paste :following))
    ;; The final row can itself resemble a question or a completion.
    (let* ((left (plist-get paste :tail))
           (end (emacsvox-eat--paste-cursor-position limit))
           (tail (car (emacsvox-eat--visible-output (point) end (1+ left)))))
      (if (and (< (length tail) left) (not (string-search "\n" tail)))
          (progn
            (cl-decf (plist-get paste :tail) (length tail))
            (set-marker (plist-get paste :through) end))
        (emacsvox-eat--finish-paste-echo paste (> left 0) (and (= left (length tail)) end))))))

(defun emacsvox-eat--match-paste-echo (limit width)
  "Exclude a multiline echo before LIMIT at terminal WIDTH.
Leave the ordinary output frontier behind until the echo is identified
so a different reply remains available for normal presentation."
  (when-let* ((paste emacsvox-eat--paste-echo))
    (let ((from (plist-get paste :through))
          (end (emacsvox-eat--paste-cursor-position limit)))
      (cond
       ((not (and from (<= (point-min) from end))) (setq emacsvox-eat--paste-echo nil))
       ;; A matched first paste can be followed by more input in a later burst.
       ((>= (plist-get paste :seen) (plist-get paste :size))
        (emacsvox-eat--skip-following-pastes paste limit width))
       (t
        (let* ((left (- (plist-get paste :size) (plist-get paste :seen)))
               (chunk (car (emacsvox-eat--visible-output from end (1+ left)))))
          (pcase (emacsvox-eat--paste-progress paste end chunk)
            ('different (setq emacsvox-eat--paste-echo nil))
            ('end
             (goto-char from)
             (dotimes (_ (cl-count ?\n chunk :end left))
               (emacsvox-eat--forward-output-line limit width))
             (if (> (plist-get paste :following) 0)
                 (progn
                   (set-marker from (point))
                   (emacsvox-eat--skip-following-pastes paste limit width))
               (emacsvox-eat--finish-paste-echo
                paste (not (eq (aref chunk (1- left)) ?\n)) (and (= left (length chunk)) end))))
            (_ (set-marker from end)))))))))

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

(defun emacsvox-eat--meter-bounds (end)
  "Return the bounds of a visible progress bar on this row up to END."
  (let ((begin (pos-bol)) (stop (min end (pos-eol))))
    (and (< begin stop)
         (save-excursion (goto-char begin) (search-forward "%" stop t))
         (emacsvox-eat--progress-bar-p (car (emacsvox-eat--display-content begin stop nil)))
         (save-excursion
           (goto-char stop)
           (skip-chars-backward " \t" begin)
           (cons begin (point))))))

(defun emacsvox-eat--output-tail (cursor end)
  "Check the rendered tail from the cursor row's end CURSOR to END.
Return t for padding, the bounds of a single progress bar at the
frontier or below, or nil for an unrelated redraw."
  (save-excursion
    (goto-char cursor)
    (skip-chars-forward " \t\n" end)
    (if (= (point) end)
        (progn
          (goto-char cursor)
          (or (and emacsvox-eat--output-frontier
                   (= (pos-bol) emacsvox-eat--output-frontier)
                   (not emacsvox-eat--output-skip-row-p)
                   (emacsvox-eat--meter-bounds end))
              t))
      (when-let* ((bar (emacsvox-eat--meter-bounds end)))
        (goto-char (cdr bar))
        (skip-chars-forward " \t\n" end)
        (and (= (point) end) bar)))))

(defun emacsvox-eat--meter-width (before cursor end)
  "Width of the meter seen BEFORE rendering or now between CURSOR and END."
  (when-let* ((bar (if (consp before) before
                     (when (< cursor end)
                       (save-excursion
                         (goto-char end)
                         (skip-chars-backward " \t\n" cursor)
                         (when (> (point) cursor) (emacsvox-eat--meter-bounds end)))))))
    (- (cdr bar) (car bar))))

(defun emacsvox-eat--track-progress-tail (bounds cursor)
  "Track a meter at BOUNDS through writes at CURSOR in several chunks.
The first marker follows inserted text.  The second stays at the
old right edge, so a replacement can itself end in dots or hashes."
  ;; If the program reserved the last row after reaching it, its
  ;; next output starts on the empty row immediately above the meter.
  (when (and emacsvox-eat--output-frontier
             (= (1+ cursor) (car bounds) emacsvox-eat--output-frontier)
             (not emacsvox-eat--output-skip-row-p)
             (save-excursion (goto-char cursor) (and (bolp) (eolp))))
    (set-marker emacsvox-eat--output-frontier cursor))
  (unless (and emacsvox-eat--progress-tail
               (= (cdr emacsvox-eat--progress-tail) (cdr bounds))
               (<= (car bounds) (car emacsvox-eat--progress-tail))
               (< (car emacsvox-eat--progress-tail) (cdr bounds)))
    (emacsvox-eat--forget-progress-tail)
    ;; A chunk can already have overwritten the first few cells.
    (let ((cut (if (< (car bounds) cursor (cdr bounds)) cursor (car bounds))))
      (setq emacsvox-eat--progress-tail
            (cons (copy-marker cut t) (copy-marker (cdr bounds)))))))

(defun emacsvox-eat--meter-rows (display end)
  "Remember possible meter rows in DISPLAY before rendering up to END.
The program can start on the unfinished row, reserve it and write
above it, or clear the final bar and reuse that row for output."
  (when (and emacsvox-eat--output-frontier
             (not (or emacsvox-eat--output-skip-row-p emacsvox-eat--paste-echo
                      emacsvox-eat--submitted-paste emacsvox-eat--interrupted-row))
             (< display emacsvox-eat--output-frontier))
    (save-excursion
      (goto-char (1- emacsvox-eat--output-frontier))
      (when (eq (char-after) ?\n)
        (cons (1+ (point))
              (cond ((bolp) (point))
                    ((= end emacsvox-eat--output-frontier)
                     (car (emacsvox-eat--meter-bounds end)))))))))

(defun emacsvox-eat--resume-meter-row (terminal rows)
  "Try the surviving boundary in ROWS after TERMINAL redraws its tail.
The collector must still confirm a meter within this burst."
  (when rows
    (let ((above (cdr rows)))
      (or (= (car rows) emacsvox-eat--output-frontier)
          (and above (<= (eat-term-beginning terminal) above)
               (save-excursion
                 (goto-char above)
                 (and (bolp)
                      (or (= above emacsvox-eat--output-frontier)
                          (and (< (1+ above) emacsvox-eat--output-frontier)
                               (= (1+ (pos-eol)) emacsvox-eat--output-frontier)
                               (set-marker emacsvox-eat--output-frontier above))))))))))

(defun emacsvox-eat--completed-row-end (begin end)
  "Exclude untouched meter cells at the end of a completed row BEGIN to END."
  (let ((tail emacsvox-eat--progress-tail))
    (if (and tail (<= (cdr tail) end))
        (prog1 (if (and (<= begin (car tail) (cdr tail))
                        (save-excursion
                          (goto-char (cdr tail))
                          (skip-chars-forward " \t" end)
                          (= (point) end)))
                   (marker-position (car tail))
                 end)
          (emacsvox-eat--forget-progress-tail))
      end)))

(defun emacsvox-eat--collect-completed-rows (terminal width before collect)
  "Follow output in TERMINAL at WIDTH from the tail seen BEFORE rendering.
When COLLECT is nil, advance only through input echo."
  (save-excursion
    (goto-char emacsvox-eat--output-frontier)
    (let* ((limit (eat-term-display-cursor terminal))
           (meter-width (and collect (emacsvox-eat--meter-width
                                      before limit (eat-term-end terminal)))))
      (when meter-width (setq emacsvox-eat--collected-meter-width meter-width))
      (emacsvox-eat--match-paste-echo limit width)
      ;; Advance through the initial input row.  Leave any
      ;; possible continuation in EAT until it is identified.
      (while (and (or emacsvox-eat--output-skip-row-p
                      (and collect
                           (not (plist-get emacsvox-eat--paste-echo :start))))
                  (<= (point) limit)
                  (search-forward "\n" limit t))
        (let* ((begin emacsvox-eat--output-frontier)
               (end (emacsvox-eat--completed-row-end begin (1- (point))))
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

(defun emacsvox-eat--discard-rendered-output (reason)
  "Discard a redraw for REASON, including its tail until the burst settles."
  (emacsvox-eat--diagnose-output 'discarded reason)
  (emacsvox-eat--clear-collected-output)
  (emacsvox-eat--forget-progress-tail)
  (setq emacsvox-eat--output-observed-p t
        emacsvox-eat--paste-ended-at nil
        emacsvox-eat--output-continuity-lost-p t
        emacsvox-eat--output-partial ""
        emacsvox-eat--output-partial-truncated-p nil))

(defun emacsvox-eat--check-rendered-output ()
  "Confirm a provisional redraw before speech, after all its chunks arrive."
  (when (and emacsvox-eat--needs-meter-p (not emacsvox-eat--collected-meter-width))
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
      (emacsvox-eat--remember-exit-position)
      (let* ((end (+ 0 (eat-term-end terminal)))
             ;; A shell can move up to remove paste highlighting in pieces.
             ;; Keep testing the original tail marker while it survives.
             (cursor (if (and emacsvox-eat--submitted-paste
                              (= end (plist-get emacsvox-eat--submitted-paste :end)
                                 emacsvox-eat--output-frontier))
                         end
                       ;; A carriage return can move back into the old prompt
                       ;; field before EAT marks the newly appended characters.
                       (save-excursion
                         (goto-char (eat-term-display-cursor terminal))
                         (min end (pos-eol)))))
             (anchor (copy-marker cursor))
             (display (eat-term-display-beginning terminal))
             (size (eat-term-size terminal))
             (alternate (eat-term-in-alternative-display-p terminal))
             (collect (and emacsvox-eat-autospeak (not emacsvox-eat--interpretation-paused)
                           (emacsvox-eat--foreground-p)))
             ;; A paste can echo while the terminal is muted or in the
             ;; background. Verify its boundary without collecting output.
             (eligible (and (or collect emacsvox-eat--paste-echo
                                emacsvox-eat--paste-ended-at)
                            (not alternate)
                            (emacsvox-eat--output-tail cursor end)))
             ;; A carriage return can erase a meter before printing a
             ;; finished line.  Its start must still be the frontier.
             (meter (and (consp eligible) (car eligible)))
             (rows (and collect eligible (emacsvox-eat--meter-rows display end)))
             (generation emacsvox-eat--generation))
        (when (and meter collect)
          (emacsvox-eat--track-progress-tail
           eligible (emacsvox-eat--paste-cursor-position (eat-term-display-cursor terminal))))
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
                                   (emacsvox-eat--paste-cursor-position
                                    (eat-term-display-cursor terminal))))
                      (setq emacsvox-eat--paste-ended-at nil))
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
                                      ;; The cursor can move up into a blank row
                                      ;; one chunk before writing the first line.
                                      (or (and (= anchor cursor)
                                               (or (not rows)
                                                   (= (car rows) emacsvox-eat--output-frontier)))
                                          (and meter (= meter anchor emacsvox-eat--output-frontier))
                                          (emacsvox-eat--padded-paste-p cursor anchor)
                                          (and (emacsvox-eat--resume-meter-row terminal rows)
                                               (setq emacsvox-eat--needs-meter-p t))))))
                        (emacsvox-eat--collect-completed-rows terminal (car size) eligible collect)
                      (emacsvox-eat--discard-rendered-output
                       (if eligible 'continuity-unproven 'collection-ineligible))
                      ;; A full-window paste can relocate its own prompt.
                      ;; Keep only the fingerprint for the next Return.
                      (let ((paste emacsvox-eat--paste-echo))
                        (setq emacsvox-eat--paste-echo
                              (and paste eligible
                                   (not (eat-term-in-alternative-display-p terminal))
                                   (list :size (plist-get paste :size)
                                         :digest (plist-get paste :digest)))))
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
          (when emacsvox-eat--prompt-overflow-p
            (setq emacsvox-eat--prompt-overflow-p nil)
            (emacsvox-eat--prune-prompt-ranges)))))))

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
              ((not (plist-get screen :pager)))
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

(defun emacsvox-eat--less-filename (screen)
  "Return the final filename from a visible simple less command in SCREEN."
  (when-let* ((input (emacsvox-eat--alternate-shell-input screen))
              ((string-prefix-p "less " input))
              ((not (string-match-p "[;&<>]" input)))
              ((string-match (rx (or blank "/") (group (+ (not (any "/ "))))
                                 (* blank) string-end)
                             input)))
    (match-string 1 input)))

(defun emacsvox-eat--document-rows (area rows)
  "Return ROWS within AREA above its navigation prompt."
  (emacsvox-eat--list-slice rows (plist-get area :top) (1- (plist-get area :bottom))))

(defun emacsvox-eat--pager-prompt (screen)
  "Return the unpadded text on the cursor row of SCREEN."
  (string-trim-right (nth (plist-get screen :cursor-row) (plist-get screen :rows))))

(defun emacsvox-eat--pager-document (screen area)
  "Return the document when the cursor is on the prompt row of AREA in SCREEN."
  (when-let* (((plist-get screen :alternate-screen))
              ((not (eq (plist-get screen :cursor-type) :invisible)))
              (rows (plist-get screen :rows))
              (row (plist-get screen :cursor-row))
              ((and (= (length rows) (cdr (plist-get screen :size)))
                    (= row (1- (plist-get area :bottom)))
                    (>= (- row (plist-get area :top)) 2)))
              (body (emacsvox-eat--document-rows area rows))
              ((or (plist-get area :direct)
                   (not (emacsvox-eat--divided-area-p screen area body)))))
    body))

(defun emacsvox-eat--less-name-p (name filename)
  "Whether NAME ends with the complete path component FILENAME."
  (or (equal name filename) (string-suffix-p (concat "/" filename) name)))

(defun emacsvox-eat--less-margin-p (screen area prompt filename)
  "Check an opening FILENAME at the right margin of AREA in SCREEN.
When less fills its highlighted PROMPT, the cursor can stay on the
final cell.  GNU Screen can also omit that one cell."
  (when-let* ((width (car (plist-get screen :size)))
              ((= (1- width) (plist-get screen :cursor-column)))
              (start (emacsvox-eat--snapshot-row-start screen (plist-get screen :cursor-row)))
              ((emacsvox-eat--inverse-range-p screen start (+ start (length prompt)))))
    (if (= (string-width prompt) width)
        (emacsvox-eat--less-name-p (string-remove-suffix " (END)" prompt) filename)
      (and (= (string-width prompt) (1- width))
           (or (eq (car (plist-get area :window)) 'screen)
               (assq 'screen (plist-get area :layout)))
           (or (and (string-suffix-p " (END" prompt)
                    (emacsvox-eat--less-name-p (string-remove-suffix " (END" prompt) filename))
               (and (> (length filename) 1) (= (string-width (substring filename -1)) 1)
                    (string-suffix-p (concat "/" (substring filename 0 -1)) prompt)))))))

(defun emacsvox-eat--less-end-p (prompt)
  "Whether a confirmed less PROMPT shows the end of the document."
  (or (equal prompt "(END)") (string-suffix-p " (END)" prompt)
      (string-suffix-p " (END" prompt)))

(defun emacsvox-eat--less-opening-offset (before area body)
  "Count rows above a short document in the opening BODY of AREA.
GNU Screen can leave shell history visible.  Require an exact match
through the submitted command in BEFORE.  Other displays can pad
the opening page with empty rows."
  (let ((overlap
         (and (plist-get before :alternate-screen)
              (emacsvox-eat--suffix-prefix-row-overlap
               (emacsvox-eat--list-slice (plist-get before :rows) (plist-get area :top)
                            (1+ (plist-get before :cursor-row)))
               body))))
    (if (and overlap (> overlap 0)) overlap
      (cl-loop for row in body while (string-blank-p row) count t))))

(defun emacsvox-eat--less-page-rows (area body prompt)
  "Return the same document rows for speech and review of BODY in AREA.
Remove tilde padding only at a confirmed end PROMPT."
  (let ((rows (nthcdr (or (plist-get area :document-offset) 0) body)))
    (if (emacsvox-eat--less-end-p prompt)
        (reverse (seq-drop-while (lambda (row) (equal row "~")) (reverse rows)))
      rows)))

(defun emacsvox-eat--less-prompt-p (screen area &optional filename)
  "Check a navigation prompt in AREA of SCREEN or an opening FILENAME."
  (let ((status (emacsvox-eat--pager-prompt screen)))
    (or (and (= (string-width status) (plist-get screen :cursor-column))
             (or (member status '(":" "(END)"))
                 (and filename
                      (emacsvox-eat--less-name-p (string-remove-suffix " (END)" status) filename))))
        (and filename (emacsvox-eat--less-margin-p screen area status filename)))))

(defun emacsvox-eat--less-body (screen area &optional filename)
  "Return the document above a confirmed less prompt in AREA of SCREEN.
The opening prompt can show FILENAME."
  (when-let* ((body (emacsvox-eat--pager-document screen area))
              ((emacsvox-eat--less-prompt-p screen area filename)))
    body))

(defun emacsvox-eat--continuing-pager (old new)
  "Follow the same pager from OLD to NEW through a search or visual bell."
  (when-let* ((area (plist-get old :pager))
              ((equal (plist-get old :size) (plist-get new :size))))
    (if (and (or (plist-get area :notice)
                 (plist-get emacsvox-eat--alternate-submission :pager-action))
             (emacsvox-eat--bottom-notice-p old new area))
        ;; Keep the original bounds and window for checking the next key.
        (plist-put (copy-sequence area) :notice t)
      (emacsvox-eat--visible-pager old new area))))

(defun emacsvox-eat--same-document-start-p (old new top bottom)
  "Check OLD and NEW for two distinct matching lines from TOP before BOTTOM.
Stop at the first mismatch, including any leading blank lines."
  (let (first)
    (cl-loop for a in (nthcdr top (plist-get old :rows))
             for b in (nthcdr top (plist-get new :rows))
             for row from top below bottom
             while (equal a b)
             unless (string-blank-p a) do
             (cond ((not first) (setq first a))
                   ((not (equal first a)) (cl-return t))))))

(defun emacsvox-eat--resize-pager (old new)
  "Reidentify a pager in NEW after a resize from OLD.
EAT can report truncated rows before the application redraws its
prompt.  Carry only the original area and a short deadline through
those updates.  Never carry a pending key to the new size."
  (let* ((pending (plist-get old :pager-resize))
         (area (or (car pending) (plist-get old :pager))))
    (or (when-let* ((area)
                    ((or pending (not (equal (plist-get old :size) (plist-get new :size)))))
                    ((plist-get new :alternate-screen))
                    ((not (or (plist-get area :search) (plist-get area :notice))))
                    ((or (plist-get area :direct) (plist-get area :window)))
                    ((or (not pending) (< (float-time) (cdr pending))))
                    (current (emacsvox-eat--application-area new (plist-get area :direct)))
                    ((or (not (plist-get current :window))
                         (emacsvox-eat--same-window-p area current)))
                    ((emacsvox-eat--same-document-start-p
                      old new (plist-get area :top)
                      (1- (min (plist-get area :bottom) (plist-get current :bottom))))))
          (if (and (emacsvox-eat--same-window-p area current)
                   (emacsvox-eat--less-body new current))
              (plist-put new :pager current)
            (let ((hint (or pending (cons area (+ (float-time) emacsvox-eat--navigation-timeout)))))
              (plist-put new :pager-resize hint))))
        new)))

(defun emacsvox-eat--visible-pager (old new area)
  "Check the current pager prompt in NEW against AREA from OLD."
  (when-let* ((current (emacsvox-eat--application-area new (plist-get area :direct)))
              ((emacsvox-eat--same-area-p area current))
              (body (emacsvox-eat--pager-document new current))
              (prompt (emacsvox-eat--pager-prompt new)))
    (when (and (plist-get area :document-offset)
               (equal body (emacsvox-eat--document-rows area (plist-get old :rows))))
      (setq current (plist-put current :document-offset (plist-get area :document-offset))))
    (cond
     ((or (emacsvox-eat--less-prompt-p new current)
          (and (not (plist-get area :search))
               (equal prompt (emacsvox-eat--pager-prompt old))
               (= (plist-get old :cursor-column) (plist-get new :cursor-column))))
      current)
     ;; A query or its error can take several updates.  Keep only the
     ;; fact that search owns the keys, without copying the search text.
     ((and (or (string-match-p (rx string-start (any "/?")) prompt)
               (and (plist-get area :search) (string-suffix-p "(press RETURN)" prompt)))
           (or (plist-get area :search)
               (equal body (emacsvox-eat--document-rows area (plist-get old :rows)))))
      (plist-put current :search t)))))

(defun emacsvox-eat--exposed-row (old new direction)
  "Return the single row exposed from OLD to NEW in DIRECTION.
Both lists cover the same document area, excluding the prompt.
Require two distinct nonblank rows in common to rule out repeated
padding and reject shifts that could go either way."
  (when-let* ((earlier (if (eq direction 'down) old new))
              (later (if (eq direction 'down) new old))
              (shared (cdr earlier))
              ((equal shared (butlast later)))
              ((not (equal (cdr later) (butlast earlier))))
              (first (seq-find (lambda (row) (not (string-blank-p row))) shared))
              ((seq-some (lambda (row) (and (not (string-blank-p row))
                                            (not (equal first row))))
                         shared)))
    (if (eq direction 'down) (car (last later)) (car earlier))))

(defun emacsvox-eat--expire-pager-action (buffer action)
  "Release an unanswered ACTION only if BUFFER still owns it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq action (plist-get emacsvox-eat--alternate-submission :pager-action))
        (emacsvox-eat--cancel-submission)
        (emacsvox-eat--diagnose-output
         'retained (if (plist-get action :direction) 'scroll-unconfirmed 'page-incomplete))
        (emacsvox-eat--unconfirmed-entry action)))))

(defun emacsvox-eat--begin-pager-action (screen area timeout &optional filename direction)
  "Wait up to TIMEOUT seconds for a change to SCREEN in AREA.
FILENAME identifies an opening page, DIRECTION a single line scroll.
With neither, expect a page turn."
  (let* ((action (list :area area :filename filename :prompt-cleared nil
                       :direction direction :entry nil
                       :deadline (+ (float-time) timeout)))
         (timer (run-at-time timeout nil #'emacsvox-eat--expire-pager-action
                             (current-buffer) action)))
    (emacsvox-eat--diagnose-output 'waiting (if direction 'waiting-for-scroll 'waiting-for-pager))
    (setq emacsvox-eat--alternate-submission
          (append (list :pager-action action :timer timer) screen))))

(defun emacsvox-eat--page-complete-p (action before old body prompt)
  "Whether BODY and PROMPT complete ACTION after the OLD rows in BEFORE.
If the old prompt remains in place, a change at just one end of the
document can be half a redraw.  Ignore unchanged blank margins when
checking the extent of the change, but keep them in the spoken page."
  (or (plist-get action :filename)
      (plist-get action :prompt-cleared)
      (and (not (plist-get (plist-get action :area) :notice))
           (not (equal prompt (emacsvox-eat--pager-prompt before))))
      (when-let* ((span (emacsvox-eat--sequence-change old body))
                  (start (plist-get span :start))
                  (end (plist-get span :old-end)))
        (and (> (- end start) 1)
             (seq-every-p #'string-blank-p (seq-take old start))
             (seq-every-p #'string-blank-p (nthcdr end old))))))

(defun emacsvox-eat--pager-result (before screen)
  "Return the confirmed area and speech result for BEFORE in SCREEN.
Compare with the screen at the key press even across several redraws."
  (when-let* ((action (plist-get before :pager-action))
              ((< (float-time) (plist-get action :deadline)))
              (previous (plist-get action :area))
              (area (emacsvox-eat--application-area screen (plist-get previous :direct)))
              ((emacsvox-eat--same-area-p previous area))
              (body (emacsvox-eat--less-body screen area (plist-get action :filename)))
              (old (emacsvox-eat--document-rows previous (plist-get before :rows)))
              ((not (equal body old)))
              (prompt (emacsvox-eat--pager-prompt screen)))
    (if-let* ((direction (plist-get action :direction)))
        (when-let* ((row (emacsvox-eat--exposed-row old body direction)))
          (list area :pager-line row))
      (when (emacsvox-eat--page-complete-p action before old body prompt)
        (when (and (plist-get action :filename) (emacsvox-eat--less-end-p prompt))
          (let ((offset (emacsvox-eat--less-opening-offset before area body)))
            (when (> offset 0)
              (setq area (plist-put area :document-offset offset)))))
        (setq body (emacsvox-eat--less-page-rows area body prompt))
        (and body (list area :less-page body))))))

(defun emacsvox-eat--pager-at-prompt (screen)
  "Return a pager ready for navigation or recover one after a resize."
  (if-let* ((pager (plist-get screen :pager)))
      (unless (plist-get pager :search) pager)
    (when-let* ((area (emacsvox-eat--application-area screen))
                (window (plist-get area :window))
                ((and (eq (car window) 'tmux) (nth 2 window)))
                (status (emacsvox-eat--area-status-row screen area))
                ((string-match-p (rx blank (literal (nth 2 window)) ":less*"
                                     (or blank string-end))
                                 status))
                ((emacsvox-eat--less-body screen area)))
      area)))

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
         (action (plist-get before :pager-action))
         (area (plist-get action :area))
         (previous (plist-get old :size))
         (size (plist-get new :size)))
    (cond
     ((or (and (not (plist-get new :alternate-screen))
               (plist-get old :alternate-screen))
          (not (equal (car previous) (car size)))
          (and action (not (equal previous size))))
      (emacsvox-eat--cancel-submission))
     (action
      (cond
       ((not (emacsvox-eat--same-area-p
              area (emacsvox-eat--application-area new (plist-get area :direct))))
        (emacsvox-eat--cancel-submission))
       ((string-blank-p (or (nth (1- (plist-get area :bottom)) (plist-get new :rows)) ""))
        (setf (plist-get action :prompt-cleared) t))))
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
  (and (not (or (plist-get before :pager-action) (plist-get before :clear-prompt)
                (plist-get before :height-changed) (plist-get screen :activity)
                (plist-get screen :activity-exit) (plist-get screen :mux-control)
                (plist-get screen :pager) (eq (plist-get screen :cursor-type) :invisible)
                emacsvox-eat--interaction-interrupted emacsvox-eat--secure-input-active-p
                emacsvox-eat--submitted-paste emacsvox-eat--paste-echo))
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

(defun emacsvox-eat--alternate-reply (screen)
  "Return the optional prompt and newly completed rows in SCREEN once.
While a command runs, advance only across verified output in its pane."
  (when-let* ((before emacsvox-eat--alternate-submission)
              ;; A failed opening command can still produce a shell reply.
              ;; A page turn cannot.  Direct launch errors use main output.
              ((or (not (plist-get before :pager-action))
                   (and (plist-get before :alternate-screen)
                        (plist-get (plist-get before :pager-action) :filename)))))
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
        (unless (plist-get before :pager-action) (emacsvox-eat--cancel-submission)))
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
       (t (emacsvox-eat--running-reply before screen area row end))))))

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

(defun emacsvox-eat--sanitize-output-row (row)
  "Return ROW with untrusted C0 controls and DEL replaced by spaces."
  (apply
   #'string
   (mapcar
    (lambda (character)
      (if (or (< character 32) (= character 127)) ?\s character))
    (string-to-list (substring-no-properties row)))))

(unless (gethash 'eat-separator-content emacsvox-aural-module-fragment-registry)
  (emacsvox-aural-register-module-fragment
   'eat
   '(:schema-version 1
     :id eat-separator-content
     :summary "Keep terminal separator placeholders silent"
     :rules
     ((:id eat-separator-silent-content
       :match (:module eat :line-condition separator)
       :render (:content (:speak nil)))))
   :source "emacsvox-eat-output"))

(defun emacsvox-eat--separator-row-p (row)
  "Return non-nil for a horizontal Unicode rule or box edge in ROW.
Require at least three horizontal strokes.  Table junctions and vertical
borders retain their meaning and do not qualify."
  (string-match-p
   "\\`[ \t]*[┌┐└┘╭╮╰╯╔╗╚╝]?[─━═]\\{3,\\}[┌┐└┘╭╮╰╯╔╗╚╝]?[ \t]*\\'"
   row))

(defun emacsvox-eat--speech-row (row)
  "Prepare ROW for speech without changing its source text.
Horizontal rules carry one separator cue.  Omit runs of three or more
horizontal box strokes bounded by whitespace in other rows, retaining
progress figures, table junctions and individual characters."
  (if (emacsvox-eat--separator-row-p row)
      ;; A nonblank object keeps its cue when TTS skips leading whitespace.
      ;; The module rule suppresses content independently of Voice Lock.
      (propertize "separator"
                  'emacsvox-aural-facts '(:line-condition separator)
                  'emacsvox-aural-object (make-symbol "eat-separator"))
    (let ((start 0) pieces)
      (while (string-match
              "\\(?:\\`\\|[ \t]\\)\\([─━═]\\{3,\\}\\)\\(?:[ \t]\\|\\'\\)"
              row start)
        (push (substring row start (match-beginning 1)) pieces)
        (setq start (match-end 1)))
      (if pieces
          (apply #'concat (nreverse (cons (substring row start) pieces)))
        row))))

(defun emacsvox-eat--speech-text (text)
  "Prepare terminal TEXT for speech, preserving its row boundaries."
  (mapconcat #'emacsvox-eat--speech-row (split-string text "\n" nil) "\n"))

(defun emacsvox-eat--line-condition (original line)
  "Recognize Eat separators in LINE before calling ORIGINAL.
Explicit character inspection continues to name the original characters."
  (if (and (eq emacsvox-aural-source-transform-function
               #'emacsvox-eat--speech-text)
           (emacsvox-eat--separator-row-p line))
      'separator
    (funcall original line)))

(defun emacsvox-eat--command-output (rows &optional running)
  "Prepare ordinary output ROWS, sampling only while RUNNING.
Apply the same burst limits as the rendered main-screen collector."
  (let* ((lines (seq-remove #'emacsvox-eat--progress-bar-p rows))
         (latest (and running (eq emacsvox-eat-running-output 'latest)))
         (emacsvox-eat--maximum-output-lines
          (emacsvox-eat--burst-limit emacsvox-eat--maximum-output-lines))
         (emacsvox-eat--maximum-output-characters
          (emacsvox-eat--burst-limit emacsvox-eat--maximum-output-characters)))
    (emacsvox-eat--bounded-output
     (if latest (last (seq-remove #'string-blank-p lines)) lines))))

(defun emacsvox-eat--bounded-output (rows)
  "Return a bounded spoken representation of terminal output ROWS."
  (let* ((total-lines (length rows))
         (shown-count (min total-lines emacsvox-eat--maximum-output-lines))
         (shown-rows
          (mapcar
           (lambda (row)
             (emacsvox-eat--speech-row
              (emacsvox-eat--sanitize-output-row row)))
           (emacsvox-eat--list-slice rows 0 shown-count)))
         (text (string-join shown-rows "\n"))
         (characters-truncated
          (> (length text) emacsvox-eat--maximum-output-characters)))
    (when characters-truncated
      (setq text (substring text 0 emacsvox-eat--maximum-output-characters)))
    (setq text (emacsvox-eat--with-output-notices
                text characters-truncated (- total-lines shown-count)))
    (unless (string-empty-p (string-trim text)) text)))

(defun emacsvox-eat--question-wrap-p (row width)
  "Whether ROW reaches WIDTH cells within a question or its explanation.
Keep a word break in the last cell.  Longer runs can be pane padding."
  (and (= (string-width row) width) (not (string-suffix-p "  " row))))

(defun emacsvox-eat--question-at-cursor (screen)
  "Return the end of an unanswered question on the cursor row of SCREEN.
Require a space for the answer after a question, field label or choice.
Ignore padding beyond the cursor, but never read an answer there."
  (when-let* (((not (eq (plist-get screen :cursor-type) :invisible)))
              (width (car (plist-get screen :size)))
              (row (plist-get screen :cursor-row))
              (rows (plist-get screen :rows))
              (line (nth row rows))
              (column (if (plist-get screen :cursor-past-margin) width (plist-get screen :cursor-column)))
              (end (emacsvox-eat--column-index line column))
              ((string-blank-p (substring line end)))
              (text (substring line 0 end))
              ;; Only the answer space or part of a choice may have wrapped.
              (field (if (and (> row 0) (emacsvox-eat--question-wrap-p (nth (1- row) rows) width))
                         (concat (nth (1- row) rows) text)
                       text))
              ((emacsvox-eat--question-ending-p field))
              ((string-match-p "[[:alnum:]]" field))
              (start (emacsvox-eat--snapshot-row-start screen row))
              ((not (emacsvox-eat--snapshot-range-concealed-p screen start (+ start (length line))))))
    (length (string-trim-right text))))

(defun emacsvox-eat--continue-question (old new)
  "Keep the calling prompt and answer boundary while the same field remains.
Only compare the fixed part of the question in OLD and NEW.  A redraw
in a different pane or a change of application ends the exchange."
  (when-let* ((question (plist-get old :reply-question))
              ((plist-get new :alternate-screen))
              ((not (or (plist-get new :activity) (plist-get new :mux-control)
                        (plist-get new :pager))))
              ((equal (plist-get old :size) (plist-get new :size)))
              (row (plist-get question :row))
              (cursor (plist-get new :cursor-row))
              ;; A long answer can wrap while it is being typed. Once
              ;; submitted, a new row belongs to the program again.
              ((or (= row cursor)
                   (and (< row cursor) (not emacsvox-eat--alternate-submission)
                        (seq-every-p
                         (lambda (line) (= (string-width line) (car (plist-get new :size))))
                         (emacsvox-eat--list-slice (plist-get new :rows) row cursor)))))
              (before (nth row (plist-get old :rows)))
              (after (nth row (plist-get new :rows)))
              ((string-prefix-p (substring before 0 (plist-get question :end)) after))
              ((equal (emacsvox-eat--list-slice (plist-get old :rows) (plist-get question :start) row)
                      (emacsvox-eat--list-slice (plist-get new :rows) (plist-get question :start) row)))
              ((emacsvox-eat--same-area-p (emacsvox-eat--application-area old)
                                          (emacsvox-eat--application-area new))))
    question))

(defun emacsvox-eat--question-text (screen question &optional review)
  "Describe QUESTION in SCREEN, keeping progress bars for explicit REVIEW.
REVIEW is the function that prepares rows for manual reading.
Join wrapped rows. Give the question its own budget so a long explanation
cannot displace it. Exclude everything typed in the answer field."
  (let* ((width (car (plist-get screen :size)))
         (rows (plist-get screen :rows))
         (row (plist-get question :row))
         (last (substring (nth row rows) 0 (plist-get question :end)))
         (render (or review #'emacsvox-eat--bounded-output))
         (body (emacsvox-eat--list-slice rows (plist-get question :start) row))
         lines prefix)
    (dolist (row (if review body (seq-remove #'emacsvox-eat--progress-bar-p body)))
      (if (emacsvox-eat--question-wrap-p row width)
          (setq prefix (concat prefix row))
        (push (concat prefix (string-trim-right row)) lines)
        (setq prefix nil)))
    (string-join
     (delq nil (list (funcall render (nreverse lines))
                     (funcall render (list (concat prefix last)))))
     "\n")))

(defun emacsvox-eat--alternate-question (screen)
  "Read a pending shell reply in SCREEN that stops to ask for input.
The ordinary output collector already handles main-screen questions.
Use the same submitted row as a completed reply.  Keep the question
audible even if the preceding explanation exceeds the output limit."
  (when-let* ((before emacsvox-eat--alternate-submission)
              ((plist-get screen :alternate-screen))
              ((not (or (plist-get before :pager-action) (plist-get before :height-changed)
                        (plist-get screen :mux-control) emacsvox-eat--interaction-interrupted
                        emacsvox-eat--secure-input-active-p emacsvox-eat--submitted-paste)))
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
    ;; A timeout can return to the shell without another key.  Start
    ;; the next reply below this field so a clock refresh stays silent.
    (setq emacsvox-eat--screen-snapshot
          (plist-put emacsvox-eat--screen-snapshot :reply-question question)
          emacsvox-eat--alternate-submission emacsvox-eat--screen-snapshot)
    (emacsvox-eat--question-text screen question)))

(provide 'emacsvox-eat-output)
;;; emacsvox-eat-output.el ends here
