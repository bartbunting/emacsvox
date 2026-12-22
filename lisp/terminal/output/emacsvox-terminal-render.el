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

;; Compare incremental writes before scrollback is trimmed. Share the
;; same completed lines, unfinished preview and settlement with adapters
;; that supply a replacement grid.

;;; Code:

(require 'emacsvox-terminal-capture)
(require 'emacsvox-terminal-redraw)
(require 'emacsvox-terminal-frontier)

(defvar emacsvox-eat-running-output)

(defun emacsvox-terminal--running-eligible-p ()
  "Whether a shell can speak completed rows before its final prompt."
  (not (or emacsvox-terminal--interaction-interrupted emacsvox-terminal--secure-input-active-p
           emacsvox-terminal--submitted-paste emacsvox-terminal--paste-echo)))

(defun emacsvox-terminal--ordinary-evidence (diff snapshot eligible)
  "Return (OUTPUT STATUS METER) for DIFF at SNAPSHOT.
Only look for progress when ELIGIBLE.  Remove a confirmed meter
from the end of the reply without losing earlier completed rows."
  (let* ((fresh (not (or emacsvox-terminal--interrupted-row (plist-get diff :prompt-output))))
         (status (and fresh (emacsvox-terminal--status-row diff snapshot)))
         (meter (and eligible fresh (emacsvox-terminal--running-eligible-p)
                     (not (emacsvox-terminal--protected-row-p))
                     (emacsvox-terminal--shell-progress diff (emacsvox-terminal--uncovered-view snapshot) status)))
         (output (plist-get diff :collected-output)))
    (when (and meter output (not (plist-get snapshot :alternate-screen))
               (eql (plist-get meter :row) (plist-get snapshot :cursor-row)))
      (let ((tail (nth (plist-get meter :row) (plist-get snapshot :rows))))
        (cond ((equal output tail) (setq output nil))
              ((string-suffix-p (concat "\n" tail) output)
               (setq output (string-remove-suffix (concat "\n" tail) output))))))
    (list output status meter)))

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
                     (emacsvox-terminal--partial-output-p)))
        (emacsvox-terminal--preview-through end)))))

(defun emacsvox-terminal--collect-unfinished-output (question joined)
  "Finish the cached row once, separating a QUESTION or JOINED prompt."
  (when-let* ((end (emacsvox-terminal--unfinished-end)))
    (let* ((screen emacsvox-terminal--screen-snapshot)
           (prompt (emacsvox-terminal--redrawn-prompt emacsvox-terminal--alternate-submission screen)))
      (emacsvox-terminal--finish-preview (or prompt question) joined)
      ;; A prompt drawn in pieces can look like new output.
      ;; Leave its prefix unconsumed until we can tell the two apart.
      (when (and emacsvox-terminal--output-frontier
                 (or (not prompt) (equal prompt (emacsvox-terminal--alternate-prompt screen))))
        (emacsvox-terminal--forget-progress-tail)
        (emacsvox-terminal--anchor end)
        (emacsvox-terminal--remember-boundary))))
  (emacsvox-terminal--prune-prompt-ranges emacsvox-terminal--output-frontier))

(defun emacsvox-terminal--check-rendered-output ()
  "Confirm a provisional redraw before speech, after all its chunks arrive."
  (when (emacsvox-terminal--unconfirmed-meter-p)
    ;; The next newline must not turn this redraw into fresh output.
    (when-let* ((emacsvox-terminal--output-frontier) (end (emacsvox-terminal--unfinished-end)))
      (emacsvox-terminal--anchor end))
    (emacsvox-terminal--discard-rendered-output 'continuity-unproven)))

(defun emacsvox-terminal--take-rendered-output (screen)
  "Finish one burst in SCREEN and return its prompt and output facts.
An unfinished row or a marked prompt keeps its explanation in Latest mode."
  (emacsvox-terminal--check-rendered-output)
  (let* ((observed emacsvox-terminal--output-observed-p)
         (completed (emacsvox-terminal--completed-count))
         (preview (emacsvox-terminal--unfinished-text))
         (latest (and (eq emacsvox-eat-running-output 'latest)
                      (not (or preview emacsvox-terminal--pending-prompt))
                      (emacsvox-terminal--latest-completed-row)))
         (marked (and emacsvox-terminal--prompt-ranges t))
         (suffix (and preview (not (or marked emacsvox-terminal--pending-prompt emacsvox-terminal--interrupted-row
                                       (plist-get screen :reader-field)))
                      (emacsvox-terminal--preview-prompt (plist-get screen :joined-prompt))))
         (question (and preview (not suffix) (not emacsvox-terminal--interrupted-row)
                        (emacsvox-terminal--question-at-cursor screen)
                        preview))
         (field (plist-get screen :reader-field))
         (answered (and (plist-get field :answer) preview
                        (equal (string-trim-right (plist-get field :prefix))
                               (string-trim-right preview))))
         (_ (emacsvox-terminal--collect-unfinished-output (or question answered) suffix))
         (prompt (or emacsvox-terminal--pending-prompt suffix))
         (text (or latest (emacsvox-terminal--collected-output-text question))))
    (emacsvox-terminal--discard-prompt)
    (emacsvox-terminal--clear-collected-output)
    (cons prompt
          (append (when (or marked suffix) '(:prompt-output t))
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
              (emacsvox-terminal--forget-wrap)
              (emacsvox-terminal--resume-redraw (point))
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
                      (not (emacsvox-terminal--partial-output-p))
                      (eql row-end (plist-get emacsvox-terminal--last-changed-screen :display-end))
                      (emacsvox-terminal--changed-cursor-row
                       emacsvox-terminal--last-screen-diff emacsvox-terminal--last-changed-screen)))
         (position (and (or status (consp tail)) (emacsvox-terminal--rendered-cursor-end cursor)))
         (progress (emacsvox-terminal--progress-start position row-end tail frontier status)))
    (when-let* ((above (plist-get progress :above)) ((not emacsvox-terminal--output-skip-row-p)))
      (emacsvox-terminal--anchor above))
    (when (or rows progress) (list :rows rows :start (plist-get progress :start)))))

(defun emacsvox-terminal--resume-output (begin cursor anchor tail progress)
  "Check continuity from BEGIN after CURSOR moved with ANCHOR.
Check the previous TAIL and PROGRESS evidence before moving the
output boundary.  A tentative meter must be confirmed before speech."
  (let ((frontier emacsvox-terminal--output-frontier)
        (rows (plist-get progress :rows)))
    (or (when-let* ((start (emacsvox-terminal--resume-progress-row
                            (plist-get progress :start) anchor frontier)))
          (emacsvox-terminal--anchor start))
        (and (= anchor cursor) (or (not rows) (= (car rows) frontier)))
        (and (consp tail) (= (car tail) anchor frontier))
        (emacsvox-terminal--padded-paste-p cursor anchor frontier)
        ;; The cursor can move into a blank row one chunk before writing.
        (when-let* ((rows) (start (emacsvox-terminal--resume-meter-row
                                   begin rows frontier)))
          (emacsvox-terminal--anchor start)))))

(defun emacsvox-terminal--begin-append (display display-cursor end size alternate)
  "Capture the output boundary just before an incremental write.
DISPLAY marks the top of the grid, DISPLAY-CURSOR its cursor and END
the last buffer position.  Keep SIZE and the ALTERNATE grid flag for
comparison after the write.  Release the returned anchor on every exit."
  (let* (;; A shell can move up to remove paste highlighting in pieces.
         (cursor (if (emacsvox-terminal--submitted-paste-at-p end emacsvox-terminal--output-frontier)
                     end
                   ;; A carriage return can back up into a prompt or a
                   ;; row padded by cursor motion.  Keep only written cells.
                   (save-excursion
                     (goto-char display-cursor)
                     (emacsvox-terminal--rendered-row-end (point) (min end (pos-eol))))))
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
    (emacsvox-terminal--start-append display cursor end (and collect (not alternate)))
    (list :display display :cursor cursor :size size :alternate alternate
          :anchor (copy-marker cursor) :tail tail :collect collect :progress progress)))

(defun emacsvox-terminal--trim-append (before count)
  "Adjust positions in BEFORE after removing COUNT leading characters.
Require the saved row boundary to have moved by exactly that amount.
Markers already follow a scrollback trim.  Only integer positions from
the start of this write need translating."
  (when (and (> count 0)
             (= (plist-get before :cursor) (+ count (plist-get before :anchor))))
    (cl-decf (plist-get before :cursor) count)
    (let* ((progress (plist-get before :progress))
           (rows (plist-get progress :rows))
           (tail (plist-get before :tail)))
      (when-let* ((start (plist-get progress :start)))
        (setf (plist-get progress :start)
              (and (>= (- start count) (point-min)) (- start count))))
      (when rows
        (cl-decf (car rows) count)
        (when (cdr rows) (cl-decf (cdr rows) count)))
      (when (consp tail)
        (cl-decf (car tail) count)
        (cl-decf (cdr tail) count)))))

(defun emacsvox-terminal--observe-append (before begin display cursor end size alternate)
  "Compare BEFORE with the new grid and collect completed rows.
BEGIN and END bound the buffer.  DISPLAY, CURSOR, SIZE and ALTERNATE
describe the grid after the emulator has finished writing."
  (let ((tail (plist-get before :tail))
        (anchor (plist-get before :anchor))
        (collect (plist-get before :collect))
        (width (car (plist-get before :size))))
    (emacsvox-terminal--advance-append display cursor alternate)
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
      (emacsvox-terminal--end-echo-at-break anchor cursor width
                                      (xor (plist-get before :alternate) alternate))
      (emacsvox-terminal--anchor cursor))
    (if collect
        (emacsvox-terminal--capture-unfinished-output begin cursor end alternate)
      (emacsvox-terminal--anchor cursor))))

(provide 'emacsvox-terminal-render)
;;; emacsvox-terminal-render.el ends here
