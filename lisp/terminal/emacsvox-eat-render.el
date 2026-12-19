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
(require 'emacsvox-preamble)
(require 'emacsvox-eat-capture)
(require 'emacsvox-eat-action)
(require 'emacsvox-eat-shell)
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

(defvar-local emacsvox-eat--progress-tail nil
  "Marker pair around cells left by a progress bar or a percentage.")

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

(defun emacsvox-eat--expect-menu-echo (menu)
  "Remember the expected answer to MENU at its rendered question marker."
  (emacsvox-eat--forget-submitted-menu)
  (save-excursion
    (goto-char (eat-term-display-beginning eat-terminal))
    (forward-line (plist-get menu :question-row))
    (setq emacsvox-eat--submitted-menu
          (list (point-marker)
                (concat "✔ " (plist-get menu :question) " › "
                        (nth (plist-get menu :index) (plist-get menu :choices)))
                (+ (float-time) emacsvox-eat--navigation-timeout)))))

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

(defun emacsvox-eat--discard-prompt (&optional ineligible)
  "Drop a pending announcement, also ignoring unfinished prompts if INELIGIBLE."
  (setq emacsvox-eat--pending-prompt nil)
  (when ineligible (setq emacsvox-eat--prompt-eligible-p nil)))

(defun emacsvox-eat--forget-input-echo (&optional protected)
  "Drop paste evidence and exclude any delayed PROTECTED input through wraps."
  (setq emacsvox-eat--paste-echo nil
        emacsvox-eat--paste-ended-at nil
        emacsvox-eat--output-skip-row-p (and protected 'protected)))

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
       (emacsvox-eat--cancel-tracked-action)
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
        (emacsvox-eat--forget-progress-tail)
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
    (setq emacsvox-eat--pending-prompt nil)
    (emacsvox-eat--clear-collected-output)
    (cons prompt
          (append (when marked '(:prompt-output t))
                  (when (and observed (zerop completed)) '(:unfinished-output-only t))
                  (when observed '(:output-observed t))
                  (when text (list :collected-output text))
                  (when latest '(:running-output t))))))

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
  "Track multiline TEXT in TERMINAL or return `alternate' for input tracking."
  (when (and (stringp text) (string-match-p "[\r\n]" text)
             (not emacsvox-eat--secure-input-active-p)
             (not (eq emacsvox-eat--output-skip-row-p 'protected)))
    (cond
     ((eat-term-in-alternative-display-p terminal) 'alternate)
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

(defun emacsvox-eat--percentage-bounds (end)
  "Locate a settled percentage at the output frontier ending at END.
The first percentage can be appended along with the command's newline.
A carriage return can precede the next write or follow the status.
Only the same visible row can authorise a replacement.  Never treat
a percentage as evidence of a graphical bar elsewhere on screen."
  (when-let* ((emacsvox-eat--output-frontier)
              ((eql end (plist-get emacsvox-eat--last-changed-screen :display-end)))
              ((not (or emacsvox-eat--output-skip-row-p emacsvox-eat--paste-echo emacsvox-eat--submitted-paste
                        emacsvox-eat--interrupted-row emacsvox-eat--prompt-ranges)))
              ((string-empty-p emacsvox-eat--output-partial))
              (status (emacsvox-eat--changed-cursor-row emacsvox-eat--last-screen-diff emacsvox-eat--last-changed-screen))
              ((emacsvox-eat--percentage-status-p status)))
    (save-excursion
      (goto-char end)
      (let ((begin (pos-bol)))
        (and (or (= begin emacsvox-eat--output-frontier) (= end emacsvox-eat--output-frontier))
             (= (- end begin) (length status))
             (equal status (car (emacsvox-eat--display-content begin end nil)))
             (cons begin end))))))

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

(defun emacsvox-eat--progress-start (terminal end tail)
  "Track progress in TERMINAL at the cursor row ending at END.
TAIL is either a visible bar or permission to check the current
status.  Keep the original markers across partial replacements."
  (when-let* ((bounds (if (consp tail) tail (emacsvox-eat--percentage-bounds end))))
    (emacsvox-eat--track-progress-tail
     bounds (emacsvox-eat--paste-cursor-position (eat-term-display-cursor terminal))))
  (when (and emacsvox-eat--progress-tail (= end (cdr emacsvox-eat--progress-tail)))
    (save-excursion
      (goto-char end)
      (let ((begin (pos-bol)))
        (and (or (= begin emacsvox-eat--output-frontier) (= end emacsvox-eat--output-frontier))
             (<= begin (car emacsvox-eat--progress-tail) end)
             begin)))))

(defun emacsvox-eat--resume-progress-row (begin anchor)
  "Follow a write at BEGIN even when it extended the right edge ANCHOR.
A write at the first cell advances the left marker.  A plain append
leaves it in place and starts at the ordinary output boundary."
  (when (and begin emacsvox-eat--progress-tail
             (<= begin anchor)
             (= anchor (cdr emacsvox-eat--progress-tail))
             (or (= begin anchor) (< begin (car emacsvox-eat--progress-tail)))
             (or (= begin emacsvox-eat--output-frontier) (= anchor emacsvox-eat--output-frontier))
             (save-excursion (goto-char begin) (bolp)))
    (set-marker emacsvox-eat--output-frontier begin)))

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
                        ;; An unchanged first percentage is ordinary
                        ;; output until a newline completes it.  Only
                        ;; drop a bar or an already recognised status.
                        (or (< begin (car tail)) emacsvox-eat--collected-meter-width
                            (emacsvox-eat--status-row emacsvox-eat--last-screen-diff emacsvox-eat--last-changed-screen))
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
             ;; finished line.  A plain status can protect its own row
             ;; without validating a redraw above it.
             (rows (and collect eligible (emacsvox-eat--meter-rows display end)))
             (progress (and collect eligible (emacsvox-eat--progress-start terminal cursor eligible)))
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
                                      (or (emacsvox-eat--resume-progress-row progress anchor)
                                          (and (= anchor cursor)
                                               (or (not rows)
                                                   (= (car rows) emacsvox-eat--output-frontier)))
                                          (and (consp eligible)
                                               (= (car eligible) anchor emacsvox-eat--output-frontier))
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

(provide 'emacsvox-eat-render)
;;; emacsvox-eat-render.el ends here
